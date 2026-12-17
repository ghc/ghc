{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE GADTs #-}

module Rules.Compile (compilePackage) where

import Data.Time.Clock (getCurrentTime)
import Development.Shake.Classes
import GHC.ResponseFile (escapeArgs)
import qualified System.Directory as IO

import Hadrian.BuildPath
import Hadrian.Builder (BuildInfo (..))
import Hadrian.Oracles.ArgsHash (trackArgsHash)
import Hadrian.Oracles.TextFile
import Hadrian.Semaphore (jobServerIdentifier, withJobServerToken)

import Base
import CommandLine (CompileMode (..))
import Context as C
import Expression
import Oracles.Flag (targetSupportsSharedLibs)
import Oracles.Flavour (askCompileMode)
import Oracles.ModuleFiles (hsSources)
import Packages
import Rules.Generate
import Settings
import Settings.Program (programContext)
import Target
import Utilities

import qualified Data.Set    as Set
import qualified Text.Parsec as Parsec

-- * Rules for building objects and Haskell interface files

compilePackage :: [(Resource, Int)] -> Rules ()
compilePackage rs = do
    root <- buildRootRules

    -- See Note [GHC make mode]
    root -/- ("**/build/" ++ makeStampPrefix ++ "*") %> buildWithGhcMake rs

    -- See Note [Multiple home unit sessions]
    root -/- ("*/" ++ multiStampPrefix ++ "*") %> buildWithGhcMulti rs
    root -/- ("**/build/" ++ multiUnitPrefix ++ "*") %> buildMultiUnitFile
    void $ addOracle $ \(MultiUnits key) -> uncurry computeMultiUnits key

    -- We match all file paths that look like:
    --   <root>/...stuffs.../build/...stuffs.../<something>.<suffix>
    --
    -- where:
    --   - the '...stuffs...' bits can be one or more path components,
    --   - the '<suffix>' part is a way prefix (e.g thr_p_, or nothing if
    --     vanilla) followed by an object file extension, without the dot
    --     (o, o-boot, hi, hi-boot),
    --
    -- and parse the information we need (stage, package path, ...) from
    -- the path and figure out the suitable way to produce that object file.
    alternatives $ do
      -- Language is identified by subdirectory under /build.
      -- These are non-haskell files so only have a .o or .<way>_o suffix.
      [ root -/- "**/build/c/**/*." ++ wayPat ++ "o"
        | wayPat <- wayPats] |%> compileNonHsObject rs C

      [ root -/- "**/build/cmm/**/*." ++ wayPat ++ "o"
        | wayPat <- wayPats] |%> compileNonHsObject rs Cmm

      [ root -/- "**/build/cpp/**/*." ++ wayPat ++ "o"
        | wayPat <- wayPats] |%> compileNonHsObject rs Cxx

      [ root -/- "**/build/s/**/*." ++ wayPat ++ "o"
        | wayPat <- wayPats] |%> compileNonHsObject rs Asm

      [ root -/- "**/build/S/**/*." ++ wayPat ++ "o"
        | wayPat <- wayPats] |%> compileNonHsObject rs Asm

      [ root -/- "**/build/js/**/*." ++ wayPat ++ "o"
        | wayPat <- wayPats] |%> compileNonHsObject rs JS

      -- All else is haskell.
      -- These come last as they overlap with the above rules' file patterns.

      -- When building dynamically we depend on the static rule if shared libs
      -- are supported, because it will add the -dynamic-too flag when
      -- compiling to build the dynamic files alongside the static files
      forM_ wayPats $ \wayPat -> ( root -/- ("**/build/**/*." ++ wayPat ++ "dyn_o") :& root -/- ("**/build/**/*." ++ wayPat ++ "dyn_hi") :& Nil )
        &%> \ ( dyn_o :& _dyn_hi :& _ ) -> do

          b@(BuildPath _root stage _path _o)
            <- parsePath (parseBuildObject root) "<object file path parser>" dyn_o
          p <- targetSupportsSharedLibs stage
          if p
            then do
               let ctx = objectContext b
                   way = removeWayUnit Dynamic $ C.way ctx
               -- We `need` ".o/.hi" because GHC is called with `-dynamic-too`
               -- and builds ".dyn_o/.dyn_hi" too.
               changed <- needHasChanged [dyn_o -<.> osuf way, dyn_o -<.> hisuf way]

               -- If for some reason a previous Hadrian execution has been
               -- interrupted after the rule for .o/.hi generation has completed
               -- but before the current rule for .dyn_o/.dyn_hi has completed,
               -- or if some of the dynamic artifacts have been removed by the
               -- user, "needing" the non dynamic artifacts is not enough as
               -- Shake won't execute the associated action. Hence we detect
               -- this case and we explicitly build the dynamic artifacts here:
               case changed of
                  [] -> compileHsObjectAndHi rs dyn_o
                  _  -> pure ()

            else compileHsObjectAndHi rs dyn_o

      forM_ ((,) <$> hsExts <*> wayPats) $ \ ((oExt, hiExt), wayPat) ->
        (  (root -/- "**/build/**/*." ++ wayPat ++ oExt)
        :& (root -/- "**/build/**/*." ++ wayPat ++ hiExt)
        :& Nil ) &%>
          \ ( o :& _hi :& _ ) ->
            compileHsObjectAndHi rs o
  where
    hsExts = [ ("o", "hi")
             , ("o-boot", "hi-boot")
             ]
    wayPats = [ "", "*_" ]

-- * Object file paths types and parsers

{- We are using a non uniform representation that separates
   object files produced from Haskell code and from other
   languages, because the two "groups" have to be parsed
   differently enough that this would complicated the parser
   significantly.

   Indeed, non-Haskell files can only produce .o (or .thr_o, ...)
   files while Haskell modules can produce those as well as
   interface files, both in -boot or non-boot variants.

   Moreover, non-Haskell object files live under:
     <root>/stage<N>/<path/to/pkg>/build/{c,cmm,s}/

   while Haskell object/interface files live under:
     <root>/stage<N>/<path/to/pkg>/build/

   So the kind of object is partially determined by
   whether we're in c/, cmm/ or s/ but also by the
   object file's extension, in the case of a Haskell file.
   This could have been addressed with some knot-tying but
   Parsec's monad doesn't give us a MonadFix instance.

   We therefore stick to treating those two type of object
   files non uniformly.
-}

-- | Non Haskell source languages that we compile to get object files.
data SourceLang = Asm | C | Cmm | Cxx | JS deriving (Eq, Show)

parseSourceLang :: Parsec.Parsec String () SourceLang
parseSourceLang = Parsec.choice
  [ Parsec.string "js" *>  pure JS
  , Parsec.char 'c' *> Parsec.choice
      [ Parsec.string "mm" *> pure Cmm
      , Parsec.string "pp" *> pure Cxx
      , pure C
      ]
  , Parsec.char 's' *> pure Asm
  ]

type Basename = String

parseBasename :: Parsec.Parsec String () Basename
parseBasename = Parsec.manyTill Parsec.anyChar (Parsec.try $ Parsec.char '.')

-- | > <c|cmm|s>/<file>.<way prefix>_o
data NonHsObject = NonHsObject SourceLang Basename Way
  deriving (Eq, Show)

parseNonHsObject :: Parsec.Parsec String () NonHsObject
parseNonHsObject = do
    lang <- parseSourceLang
    _ <- Parsec.char '/'
    file <- parseBasename
    way <- parseWayPrefix vanilla
    _ <- Parsec.char 'o'
    return (NonHsObject lang file way)

-- | > <o|hi|o-boot|hi-boot>
data SuffixType = O | Hi | OBoot | HiBoot deriving (Eq, Show)

parseSuffixType :: Parsec.Parsec String () SuffixType
parseSuffixType = Parsec.choice
  [ Parsec.char 'o' *> Parsec.choice
      [ Parsec.string "-boot" *> pure OBoot
      , pure O
      ]
  , Parsec.string "hi" *> Parsec.choice
      [ Parsec.string "-boot" *> pure HiBoot
      , pure Hi
      ]
  ]

-- | > <way prefix>_<o|hi|o-boot|hi-boot>
data Extension = Extension Way SuffixType deriving (Eq, Show)

parseExtension :: Parsec.Parsec String () Extension
parseExtension = Extension <$> parseWayPrefix vanilla <*> parseSuffixType

-- | > <file>.<way prefix>_<o|hi|o-boot|hi-boot>
data HsObject = HsObject Basename Extension deriving (Eq, Show)

parseHsObject :: Parsec.Parsec String () HsObject
parseHsObject = do
    file <- parseBasename
    ext <- parseExtension
    return (HsObject file ext)

data Object = Hs HsObject | NonHs NonHsObject deriving (Eq, Show)

parseObject :: Parsec.Parsec String () Object
parseObject = Parsec.choice
    [ NonHs <$> parseNonHsObject
    , Hs    <$> parseHsObject ]

-- * Toplevel parsers

parseBuildObject :: FilePath -> Parsec.Parsec String () (BuildPath Object)
parseBuildObject root = parseBuildPath root parseObject

-- * Getting contexts from objects

objectContext :: BuildPath Object -> Context
objectContext (BuildPath _ stage pkgPath obj) =
    Context stage (unsafeFindPackageByPath pkgPath) way Inplace
  where
    way = case obj of
        NonHs (NonHsObject _lang _file w)         -> w
        Hs    (HsObject _file (Extension w _suf)) -> w

-- * Building an object

compileHsObjectAndHi
    :: [(Resource, Int)] -> FilePath -> Action ()
compileHsObjectAndHi rs objpath = do
  root <- buildRoot
  b@(BuildPath _root stage _path _o)
    <- parsePath (parseBuildObject root) "<object file path parser>" objpath
  let ctx = objectContext b
  askCompileMode stage >>= \case
    CompileOneShot -> compileOneShot ctx
    CompileMake    -> compileWithGhcMake ctx
    CompileMulti   -> do
      mway      <- makeModeWay ctx
      inSession <- isMultiUnit ctx { C.way = mway }
      if inSession
        then needMakeStamp =<< multiStampFile stage mway
        else compileWithGhcMake ctx
  where
   -- See Note [GHC make mode]
   compileWithGhcMake ctx = do
    mway  <- makeModeWay ctx
    needMakeStamp =<< pkgMakeStampFile ctx { C.way = mway }

   needMakeStamp stamp = do
    need [stamp]
    -- Shake doesn't know that the stamp rule produces this file. It will
    -- only be missing if the user deleted build products by hand.
    exists <- liftIO $ IO.doesFileExist objpath
    unless exists $ error $ unlines
      [ "Make mode: " ++ quote objpath ++ " was not produced by ghc --make."
      , "Delete " ++ quote stamp ++ " to recompile." ]

   compileOneShot ctx = do
    let way   = C.way ctx
        stage = C.stage ctx
    ctxPath <- contextPath ctx
    (src, deps) <- lookupDependencies (ctxPath -/- ".dependencies") objpath
    need (src:deps)
    -- The .conf file is needed when template-haskell is implicitly added as a dependency
    -- when a module in the template-haskell package is compiled. (See #24737)
    when  (isLibrary (C.package ctx)) (need . (:[]) =<< pkgConfFile ctx)

    -- The .dependencies file lists indicating inputs. ghc will
    -- generally read more *.hi and *.hi-boot files (direct inputs).
    -- Allow such reads (see https://gitlab.haskell.org/ghc/ghc/wikis/Developing-Hadrian#haskell-object-files-and-hi-inputs)
    -- Note that this may allow too many *.hi and *.hi-boot files, but
    -- calculating the exact set of direct inputs is not feasible.
    trackAllow [ "**/*." ++ hisuf     way
               , "**/*." ++ hibootsuf way
               ]

    buildWithResources rs $ target ctx (Ghc CompileHs stage) [src] [objpath]

-- * GHC make mode

{-
Note [GHC make mode]
~~~~~~~~~~~~~~~~~~~~
By default Hadrian compiles every Haskell module with its own one-shot
`ghc -c` invocation, using the `.dependencies` file (computed by `ghc -M`) to
order the compilations. With `--compile-mode=make` Hadrian instead compiles all
modules of a package, in a given way, with a single `ghc --make` invocation.
This avoids reloading interface files for every module, and lets GHC schedule
the modules of a package itself.

This is a command line flag rather than a part of the flavour because it is only
about how to build: the build products are supposed to be the same.

Rules:

* The `ghc --make` invocation of a context is the rule for its *make stamp*
  file, `<build path>/.ghc-make<way suffix>` (see 'pkgMakeStampFile'). This is
  separate from the `stamp-*` files of Note [Stamp Files], which record that
  all *library targets* of a context are built and thus depend on the objects.

* The object/interface rule ('compileHsObjectAndHi') of a module merely needs
  the make stamp. When GHC is called with `-dynamic-too`, a single invocation
  produces both the static and the dynamic objects, so dynamic objects need the
  make stamp of the corresponding static way (see 'makeModeWay').

* The make stamp rule ('buildWithGhcMake') needs all Haskell sources of the
  package, and everything that the `.dependencies` file lists for the objects
  of its way: this covers CPP includes, `.hs-boot` files, and the interface
  files of other packages (whose rules lead to the make stamps of those
  packages). The interfaces of the package itself are outputs, not inputs.

* When the stamp rule reruns, GHC's recompilation checker decides which
  modules to recompile. Object files that are not rewritten keep their
  modification time and contents, so Shake does not rebuild their dependents.

* Per-module command line options cannot be expressed in make mode: arguments
  guarded by the `input`/`inputs` predicates apply to the whole package, since
  all its modules are inputs. Prefer `OPTIONS_GHC` pragmas in the source files.

Parallelism (-jsem):

`ghc --make` would compile the modules of a package sequentially by default.
Instead, Hadrian acts as a jobserver (see "Hadrian.Semaphore"): it owns a
semaphore with as many tokens as Shake has threads, and passes it to GHC with
`-jsem`. Hadrian takes one token for the duration of each `ghc --make`
invocation (the implicit token of the jobserver protocol), and GHC acquires
more tokens to compile modules in parallel. The number of modules compiled at
the same time by all `ghc --make` invocations is thus bounded by `-j`. Other
Shake jobs (C compilation, linking, `ghc -M`, ...) do not take tokens, so in
the worst case about twice as many jobs as `-j` can be running.

The jobserver protocol is versioned. Compilers built in-tree use the same
`semaphore-compat` library as Hadrian, but the boot compiler might speak an
older protocol (e.g. `semaphore-compat-1.0`, which uses POSIX semaphores rather
than Unix domain sockets). For such stages make mode is not used, see
'askCompileMode': compiling a large package like `ghc` sequentially would be
much slower than one-shot mode.

Determinism:

The modules of a `ghc --make` session share state, and the order in which they
are compiled depends on timing. This must not affect the build products, or we
would recompile needlessly in incremental builds. In particular see
Note [Interface pragmas in make mode] in "Settings".
-}

{-
Note [Multiple home unit sessions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With `--compile-mode=make` (see Note [GHC make mode]) a package can only be
compiled once all modules of all its dependencies have been. With
`--compile-mode=multi` we instead compile (almost) all packages of a stage in a
single `ghc --make` session with multiple home units, so that GHC can schedule
modules across package boundaries:

    ghc --make -no-link -jsem SEM -unit @<unit args 1> -unit @<unit args 2> ...

* There is one session per stage and way, whose stamp file is 'multiStampFile'.
  Objects and interfaces of the packages in the session need that stamp.

* The arguments of a unit are those which we would use to compile the package on
  its own, minus the ones which concern the whole session. They are put into a
  response file, see 'multiUnitFile'.

* The packages in a session are determined by 'computeMultiUnits'. They are fixed,
  rather than e.g. being those which are needed and ready at some point, since GHC
  requires that no package outside of the session depends on one inside of it.
  `base` and its dependencies are not part of the session: they are (almost) a
  chain, so there is not much parallelism to gain, and GHC treats them specially.
  They are compiled as in `--compile-mode=make`, as are packages which aren't part
  of the stage proper (e.g. the programs for the testsuite).

* The session needs the sources and generated files of all its packages, but not
  the interface files of any of them. It relies on the inplace package database:
  packages can be registered there before they are built.

The downside is that everything in the session is compiled even if only a single
package was asked for, and that a failure affects all packages.
-}

-- | The packages in the multiple home unit session of the given stage and way.
-- See Note [Multiple home unit sessions].
newtype MultiUnits = MultiUnits (Stage, Way)
    deriving (Binary, Eq, Hashable, NFData, Show)
type instance RuleResult MultiUnits = [Package]

-- | Packages which are never part of a multiple home unit session: @base@ and its
-- dependencies.
notMultiUnits :: [Package]
notMultiUnits = [rts, ghcPrim, ghcInternal, base]

-- | Is this context compiled by the multiple home unit session of its way?
--
-- N.B. We must not query 'multiUnits' for 'notMultiUnits': it needs to configure
-- all packages, and configuring @base@ needs the objects of @ghc-internal@ (see
-- 'Hadrian.Haskell.Cabal.Parse.configurePackage' and #24436).
isMultiUnit :: Context -> Action Bool
isMultiUnit ctx
    | C.package ctx `elem` notMultiUnits = return False
    | otherwise = (C.package ctx `elem`) <$> multiUnits (C.stage ctx) (C.way ctx)

multiUnits :: Stage -> Way -> Action [Package]
multiUnits stage way = askOracle $ MultiUnits (stage, way)

computeMultiUnits :: Stage -> Way -> Action [Package]
computeMultiUnits stage way = do
    -- N.B. 'stagePackages' may contain duplicates, which GHC rejects.
    pkgs <- filter (`notElem` notMultiUnits) . nubOrd <$> stagePackages stage
    filterM inSession pkgs
  where
    inSession pkg = do
        let ctx = Context stage pkg vanilla Inplace
        ways <- if isLibrary pkg
            then Set.toList <$> interpretInContext ctx getLibraryWays
            else (:[]) . C.way <$> programContext stage pkg
        makeWays <- mapM (\w -> makeModeWay ctx { C.way = w }) ways
        if way `notElem` makeWays then return False else
            not . null <$> hsSources ctx

-- | Compile the Haskell modules of all packages in a multiple home unit session,
-- and write its stamp. See Note [Multiple home unit sessions].
buildWithGhcMulti :: [(Resource, Int)] -> FilePath -> Action ()
buildWithGhcMulti rs stamp = do
    root <- buildRoot
    (stage, way) <- parsePath (parseMultiStamp root) "<ghc multi stamp path parser>" stamp
    pkgs <- multiUnits stage way
    let ctxs = [ Context stage pkg way Inplace | pkg <- pkgs ]
        ghc  = Ghc CompileHs stage
    bPaths <- mapM buildPath ctxs

    unitFiles <- mapM multiUnitFile ctxs
    need unitFiles
    sources <- forP ctxs makeModeSources
    need $ concat sources
    dependencies <- forP ctxs $ makeModeDependencies bPaths
    need $ nubOrd $ concat dependencies
    needBuilders [ghc]
    allowInterfaces way

    hasStamp   <- liftIO $ IO.doesFileExist stamp
    newGhc     <- anyHasChanged . (:[]) =<< builderPath ghc
    newUnits   <- mapM anyHasChanged $ zipWith3 (\u ss ds -> u : ss ++ ds)
                                                unitFiles sources dependencies
    let changed = [ pkg | (pkg, True) <- zip pkgs newUnits ]
    outdated <- filterM (\ctx -> any (`elem` changed) . (C.package ctx :) . map C.package
                                    <$> contextDependencies ctx) ctxs
    let units | hasStamp && not newGhc && not (null changed) = outdated
              | otherwise                                    = ctxs

    unitArgs <- forM units $ \ctx -> do
        (tgt, rtsArgs, args) <- multiUnitArgs ctx
        return $ rtsArgs ++ filter (not . trackArgument tgt) args
    sem <- jobServerIdentifier
    files <- mapM multiUnitFile units
    let sessionArgs = concat
            [ [ "--make", "-no-link" ]
            , maybe [] (\s -> ["-jsem", s]) sem
            , concat $ nubOrd unitArgs
            , concat [ ["-unit", '@' : f] | f <- files ] ]
    putProgressInfo $ "| Run Ghc --make with " ++ show (length units) ++ " of "
                   ++ show (length ctxs) ++ " home units => " ++ stamp
    withJobServerToken $ quietly $ runBuilderWith ghc $ BuildInfo
        { buildArgs      = sessionArgs
        , buildInputs    = []
        , buildOutputs   = [stamp]
        , buildOptions   = []
        , buildResources = rs }
    writeMakeStamp stamp
  where
    anyHasChanged = fmap (not . null) . needHasChanged

-- | Write the response file of a home unit, see 'multiUnitFile'.
buildMultiUnitFile :: FilePath -> Action ()
buildMultiUnitFile unitFile = do
    root <- buildRoot
    BuildPath _ stage pkgpath way
        <- parsePath (parseBuildPath root parseMultiUnitFile)
                     "<ghc multi unit file path parser>" unitFile
    let ctx = Context stage (unsafeFindPackageByPath pkgpath) way Inplace
    (tgt, _, args) <- multiUnitArgs ctx
    -- Rerun this rule if the arguments change.
    trackArgsHash tgt
    -- Arguments which aren't tracked concern the whole session.
    writeFileChanged unitFile $ escapeArgs $ filter (trackArgument tgt) args ++ Target.inputs tgt

-- | The target which stands for a home unit in a multiple home unit session, its
-- RTS options, and all other arguments except for the source files.
--
-- N.B. GHC ignores RTS options in response files of home units.
multiUnitArgs :: Context -> Action (Target, [String], [String])
multiUnitArgs ctx = do
    srcs     <- hsSources ctx
    unitFile <- multiUnitFile ctx
    let tgt = target ctx (Ghc CompileHs (C.stage ctx)) srcs [unitFile]
    (rtsArgs, args) <- splitRtsArgs <$> interpret tgt getArgs
    return (tgt, rtsArgs, args)

-- | Separate the RTS options (including @+RTS@ and @-RTS@) from other arguments.
splitRtsArgs :: [String] -> ([String], [String])
splitRtsArgs args = case break (== "+RTS") args of
    (_, [])     -> ([], args)
    (xs, ys)    -> (rts1 ++ take 1 rest ++ rts2, xs ++ zs)
      where
        (rts1, rest) = break (== "-RTS") ys
        (rts2, zs)   = splitRtsArgs (drop 1 rest)

-- | Parse the path of a 'multiStampFile'.
parseMultiStamp :: FilePath -> Parsec.Parsec String () (Stage, Way)
parseMultiStamp root = do
    _     <- Parsec.string root *> Parsec.optional (Parsec.char '/')
    stage <- parseStage
    _     <- Parsec.char '/' *> Parsec.string multiStampPrefix
    way   <- parseWaySuffix vanilla
    return (stage, way)

-- | The way of the @ghc --make@ invocation which produces the objects of the
-- given context. See Note [GHC make mode].
--
-- This must agree with the conditions for passing @-dynamic-too@ in
-- "Settings.Builders.Ghc".
makeModeWay :: Context -> Action Way
makeModeWay ctx = do
    let w      = C.way ctx
        static = removeWayUnit Dynamic w
    ways   <- interpretInContext ctx getLibraryWays
    shared <- targetSupportsSharedLibs (C.stage ctx)
    return $ if Dynamic `wayUnit` w && shared
                && static `elem` [vanilla, profiling]
                && static `elem` ways && w `elem` ways
             then static
             else w

-- | Parse the file name of a make stamp, returning its way.
parseMakeStamp :: Parsec.Parsec String () Way
parseMakeStamp = Parsec.string makeStampPrefix *> parseWaySuffix vanilla

-- | Parse the file name of a 'multiUnitFile', returning its way.
parseMultiUnitFile :: Parsec.Parsec String () Way
parseMultiUnitFile = Parsec.string multiUnitPrefix *> parseWaySuffix vanilla

-- | Compile all Haskell modules of a context with @ghc --make@, and write
-- the make stamp of the context. See Note [GHC make mode].
buildWithGhcMake :: [(Resource, Int)] -> FilePath -> Action ()
buildWithGhcMake rs stamp = do
    root <- buildRoot
    BuildPath _ stage pkgpath way
        <- parsePath (parseBuildPath root parseMakeStamp)
                     "<ghc --make stamp path parser>" stamp
    let ctx = Context stage (unsafeFindPackageByPath pkgpath) way Inplace
    srcs <- hsSources ctx
    need =<< makeModeSources ctx

    unless (null srcs) $ do
        bPath <- buildPath ctx
        need =<< makeModeDependencies [bPath] ctx
        allowInterfaces way
        withJobServerToken $ buildWithResources rs $
            target ctx (Ghc CompileHs stage) srcs [stamp]
    writeMakeStamp stamp

-- | The Haskell sources and generated files needed to compile a context with
-- @ghc --make@.
makeModeSources :: Context -> Action [FilePath]
makeModeSources ctx = do
    srcs <- hsSources ctx
    gens <- interpretInContext ctx generatedDependencies
    -- See #24737 and 'compileHsObjectAndHi'.
    conf <- if isLibrary (C.package ctx) then (:[]) <$> pkgConfFile ctx else return []
    return $ srcs ++ gens ++ conf

-- | Everything else that is needed to compile a context with @ghc --make@
-- according to its @.dependencies@ file, except for the interface files in the
-- given build directories: these are produced by the same GHC invocation.
makeModeDependencies :: [FilePath] -> Context -> Action [FilePath]
makeModeDependencies ownBuildPaths ctx = do
    let way = C.way ctx
    ctxPath  <- contextPath ctx
    depLines <- map words . lines <$> readFile' (ctxPath -/- ".dependencies")
    let wayObject f  = takeExtension f `elem` [ '.' : osuf way, '.' : obootsuf way ]
        ownInterface f = any (`isSuffixOf` f) ["hi", "hi-boot"]
                      && any (\p -> (p ++ "/") `isPrefixOf` f) ownBuildPaths
        wayLines = [ l | l@(obj : _) <- depLines, wayObject obj ]
        -- Over-approximate if the way is not one of the library ways
        -- that the dependencies were computed for.
        relevant = if null wayLines then depLines else wayLines
    return $ nubOrd [ d | (_ : ds) <- relevant, d <- ds, not (ownInterface d) ]

-- | GHC reads more interface files than we know about, see 'compileHsObjectAndHi'.
allowInterfaces :: Way -> Action ()
allowInterfaces way = trackAllow [ "**/*." ++ hisuf     way
                                 , "**/*." ++ hibootsuf way ]

-- | Make sure dependents rerun (cheaply) whenever @ghc --make@ has run.
writeMakeStamp :: FilePath -> Action ()
writeMakeStamp stamp = do
    time <- liftIO getCurrentTime
    writeFileChanged stamp (show time)

compileNonHsObject :: [(Resource, Int)] -> SourceLang -> FilePath -> Action ()
compileNonHsObject rs lang path = do
  root <- buildRoot
  b@(BuildPath _root stage _path _o)
    <- parsePath (parseBuildObject root) "<object file path parser>" path
  let
    ctx = objectContext b
    builder = case lang of
      C -> Ghc CompileCWithGhc
      Cxx-> Ghc CompileCppWithGhc
      _ -> Ghc CompileHs
  src <- case lang of
      Asm -> obj2src "S"   (const False)      ctx path
      C   -> obj2src "c"   (const False)      ctx path
      Cmm -> obj2src "cmm" isGeneratedCmmFile ctx path
      Cxx -> obj2src "cpp" (const False) ctx path
      JS  -> obj2src "js" (const False) ctx path
  need [src]
  needDependencies lang ctx src (path <.> "d")
  buildWithResources rs $ target ctx (builder stage) [src] [path]

-- * Helpers

-- | Discover dependencies of a given source file by iteratively calling @gcc@
-- in the @-MM -MG@ mode and building generated dependencies if they are missing
-- until reaching a fixed point.
needDependencies :: SourceLang -> Context -> FilePath -> FilePath -> Action ()
needDependencies lang context@Context {..} src depFile = do
    gens <- interpretInContext context generatedDependencies
    need gens
    discover
  where
    discover = do
        build $ target context (Cc (FindCDependencies depType) stage) [src] [depFile]
        deps <- parseFile depFile
        -- Generated dependencies, if not yet built, will not be found and hence
        -- will be referred to simply by their file names.
        let notFound = filter (\file -> file == takeFileName file) deps
        -- We find the full paths to generated dependencies, so we can request
        -- to build them by calling 'need'.
        todo <- catMaybes <$> mapM (fullPathIfGenerated context) notFound

        if null todo
        then need deps -- The list of dependencies is final, need all
        else do
            need todo  -- Build newly discovered generated dependencies
            discover   -- Continue the discovery process

    -- We need to pass different flags to cc depending on whether the
    -- file to compile is a .c or a .cpp or a .S file
    depType = case lang of
                Cxx -> CxxDep
                Asm -> AsmDep
                _   -> CDep

    parseFile :: FilePath -> Action [String]
    parseFile file = do
        input <- liftIO $ readFile file
        case parseMakefile input of
            [(_file, deps)] -> return deps
            _               -> return []

-- | Find a given 'FilePath' in the list of generated files in the given
-- 'Context' and return its full path.
fullPathIfGenerated :: Context -> FilePath -> Action (Maybe FilePath)
fullPathIfGenerated context file = interpretInContext context $ do
    generated <- generatedDependencies
    return $ find ((== file) . takeFileName) generated

obj2src :: String -> (FilePath -> Bool) -> Context -> FilePath -> Action FilePath
obj2src extension isGenerated context@Context {..} obj
    | isGenerated src = return src
    | otherwise       = (pkgPath package ++) <$> suffix
  where
    src    = obj -<.> extension
    suffix = do
        path <- buildPath context
        return $ fromMaybe ("Cannot determine source for " ++ obj)
               $ stripPrefix (path -/- extension) src
