{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}

-- | ghc-worker-mini: a build server for one build. See Note [The minimal
-- build server].
module Main (main) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.IORef
import Data.List (isPrefixOf, isSuffixOf)
import qualified Data.Map.Strict as Map
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit
import System.IO
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Text.Read (readMaybe)

import GHC hiding (Failed)
import GHC.Driver.Env (HscEnv(..))
import GHC.Driver.Errors (printOrThrowDiagnostics)
import GHC.Driver.Errors.Types (GhcMessage(..))
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.Config.Logger (initLogFlags)
import GHC.Driver.Hooks (Hooks(..))
import GHC.Driver.Monad (modifySession)
import GHC.Driver.Phases (StopPhase(..))
import GHC.Driver.Pipeline (TPhase(..), oneShot, runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook(..))
import GHC.Driver.Session
import qualified GHC.LanguageExtensions as LangExt
import GHC.Utils.Encoding.UTF8 (utf8DecodeByteString)
import GHC.Utils.Logger (LogAction, setLogFlags)
-- See Note [Released ghc libraries].
#if MIN_VERSION_ghc(10,1,0)
import GHC.Driver.Main (hscWriteIfaceAfterCafAnalysis)
#else
import GHC.Driver.Backend (backendWritesFiles)
import GHC.Driver.Main (hscGenHardCode, hscMaybeWriteIface)
import GHC.Driver.Pipeline (compileForeign)
import GHC.Driver.Pipeline.Execute (compileStub, hscPostBackendPhase, phaseOutputFilenameNew)
import GHC.Iface.Make (mkFullIface)
import GHC.Unit.Home.ModInfo (emptyHomeModInfoLinkable)
import GHC.Unit.Module.Status (HscBackendAction(..))
#if MIN_VERSION_ghc(9,11,0)
import GHC.Types.ForeignStubs (ForeignStubs(..))
#endif
#endif
#if MIN_VERSION_ghc(9,14,0)
import GHC.Utils.Logger (defaultLogActionWithHandles)
#else
import GHC.Types.Error (MessageClass(..), getCaretDiagnostic, mkLocMessageWarningGroups)
import GHC.Utils.Logger (LogFlags(..), defaultLogActionHPrintDoc, defaultLogActionHPutStrDoc)
import GHC.Utils.Outputable (($$), ($+$), blankLine, empty, getPprStyle, setStyleColoured, withPprStyle)
#endif

{- Note [The minimal build server]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ghc-worker-mini is started by a build system (hadrian's +build_server) for one
build, with the libdir of the compiler whose ghc library it links:

    ghc-worker-mini -B<libdir> [+RTS ... -RTS]

It compiles the modules the build system sends it, each as `ghc -c` would,
but in two steps: it writes a module's interface as soon as it is known and
says so, and finishes the code generation when the build system asks for
it. So the build system can start compiling the importers of a module
while the module still waits for its code generation, and it decides when
each step runs: the worker has no scheduler of its own.

The protocol, one message per line on the worker's standard input and
output, written with 'show' and read with 'read' (the types 'Request' and
'Reply'):

* Compile n args: compile with ghc's arguments args, which must be -c and
  one Haskell source; n is the client's number for the request.
* The worker answers Interface n output once the module's interface is on
  disk (for -dynamic-too both interfaces), with ghc's output so far. Then the
  request waits for Generate n before its code output.
* At the end, one of:
  - Done n code output: ghc's exit code and the rest of its output;
  - Unsupported n reason: the worker cannot compile this module (see below);
    nothing was written, the client runs ghc itself;
  - Failed n message: the worker failed.

  An up-to-date module ends with Done, without Interface. Every request gets
  an end, whatever goes wrong in it.
* A line the worker cannot read ends the worker, so that the client sees the
  end of its output instead of waiting for a reply.
* The end of the input ends the worker: the running requests are cancelled.

Constraints, which keep the worker small:

* The client is the process that started the worker: requests have the
  worker's working directory and environment.
* Each request has a session of its own; nothing is shared between requests
  but the process-wide state of the ghc library:
  - The unique supply, which starts as the RTS has it (ghc's main sets it
    from -dinitial-unique and -dunique-increment). The requests draw from it
    concurrently, as the modules of `ghc --make -j` do, so the objects
    differ from run to run in their local names: a build through the worker
    is not bit-for-bit reproducible. The interfaces are.
  - The flags behind GHC.Utils.GlobalVars, which every flag parse of every
    request writes, also that of a module's OPTIONS_GHC pragmas:
    - -dppr-debug and -dno-debug-output only change what is logged;
    - -fno-state-hack changes the optimiser, so a module compiled with it is
      unsupported: from the command line before it is parsed, from an
      OPTIONS_GHC pragma before typechecking. Between the pragma's parse and
      that check, requests compiled beside it may run without the state
      hack, which changes their code but not its meaning;
    - -dinitial-unique and -dunique-increment are unsupported, since the
      requests share the supply.
* The sessions have no interpreter (running code in the worker's process
  would share the RTS linker between requests). Modules that need one are
  unsupported, which is checked before typechecking, so nothing is written
  then:
  - TemplateHaskell or QuasiQuotes;
  - plugins (loading one without an interpreter fails as a missing
    interpreter);
  - an ANN pragma: without an interpreter the typechecker would only warn and
    drop the annotation.

The interface is written by 'hscWriteIfaceAfterCafAnalysis', from a phase
hook on T_HscPostTc: the interface `ghc -c` writes, once the Cmm pipeline has
run (Note [Writing the interface after CAF analysis] in
GHC.Driver.Main.Compile). The module's raw Cmm is kept until its code output,
also while the request waits for Generate. With a released ghc library (the
bootstrap compiler's) the worker writes the interface itself, without the
code generator's information: Note [Released ghc libraries].
-}

-- | A message to the worker.
data Request
    = Compile Int [String]  -- ^ the request's number, ghc's arguments
    | Generate Int          -- ^ the request may generate its code now
    deriving (Show, Read)

-- | A message from the worker.
data Reply
    = Interface Int String    -- ^ the interface is written; ghc's output so far
    | Done Int Int String     -- ^ ghc's exit code; the rest of its output
    | Unsupported Int String  -- ^ why the worker cannot compile the module
    | Failed Int String       -- ^ an error of the worker
    deriving (Show, Read)

data Worker = Worker
    { wLibdir :: FilePath
    , wSend   :: Reply -> IO ()
    }

newtype NotSupported = NotSupported String
    deriving Show

instance Exception NotSupported

unsupported :: String -> IO a
unsupported = throwIO . NotSupported

main :: IO ()
main = do
    args <- getArgs
    libdir <- case args of
        [a] | "-B" `isPrefixOf` a -> return (drop 2 a)
        _                         -> die "usage: ghc-worker-mini -B<libdir>"
    -- The protocol gets its own handles; stdout becomes the log (stderr), so
    -- that output of the ghc library that bypasses a session's logger cannot
    -- garble a message.
    input <- hDuplicate stdin
    output <- hDuplicate stdout
    hDuplicateTo stderr stdout
    forM_ [input, output] $ \h -> hSetEncoding h utf8 >> hSetBuffering h LineBuffering
    lock <- newMVar ()
    let send r = withMVar lock $ \_ -> hPutStrLn output (show r)
    serveInput (Worker libdir send) input

-- | Read the requests until the end of the input, then cancel the running
-- ones and exit.
serveInput :: Worker -> Handle -> IO ()
serveInput worker input = loop Map.empty
  where
    loop running = do
        eof <- hIsEOF input
        if eof then stop running else do
            line <- hGetLine input
            case readMaybe line of
                Just (Compile n args) -> do
                    go <- newEmptyMVar
                    done <- newEmptyMVar
                    -- Also done when cancelled before it runs.
                    t <- forkFinally (request worker n go args) (\_ -> putMVar done ())
                    loop (Map.insert n (go, t, done) running)
                Just (Generate n) -> do
                    forM_ (Map.lookup n running) $ \(go, _, _) -> void (tryPutMVar go ())
                    loop running
                Nothing -> die ("ghc-worker-mini: not a request: " ++ line)
    stop running = do
        -- The ghc library may swallow the exception: such a request goes on and
        -- would wait for its 'Generate' forever.
        forM_ running $ \(go, t, _) -> killThread t >> tryPutMVar go ()
        forM_ running $ \(_, _, done) -> readMVar done
        exitSuccess

-- | Compile one request and send its replies. Whatever goes wrong, the
-- request gets an end.
request :: Worker -> Int -> MVar () -> [String] -> IO ()
request worker n go args = handle sendFailed $ do
    tmp <- getTemporaryDirectory
    -- The request's output goes to a temporary file, read back through the
    -- same handle (a second handle on the file would be refused).
    bracket (openTempFile tmp "ghc-worker-mini.out") (\(path, h) -> hClose h >> removeFile path) $
      \(_, h) -> do
        hSetEncoding h utf8
        sent <- newIORef 0
        let -- The output since the last call.
            newOutput = do
                hFlush h
                end <- hFileSize h
                k <- readIORef sent
                hSeek h AbsoluteSeek k
                bytes <- BS.hGet h (fromIntegral (end - k))
                hSeek h SeekFromEnd 0
                writeIORef sent end
                return (utf8DecodeByteString bytes)
            atInterface = do
                newOutput >>= wSend worker . Interface n
                takeMVar go
        r <- try (compile worker h atInterface args)
        text <- newOutput
        case r of
            Right code -> wSend worker (Done n code text)
            Left (NotSupported why) -> do
                -- The log records what the client compiles elsewhere.
                hPutStrLn stderr ("ghc-worker-mini: unsupported (" ++ why ++ "): "
                                  ++ unwords (filter isSource args))
                wSend worker (Unsupported n why)
  where
    sendFailed :: SomeException -> IO ()
    sendFailed e = wSend worker (Failed n (show e))

-- | ghc -c with the arguments: the exit code, as ghc's main would have it;
-- 'NotSupported' when the worker cannot compile the module.
compile :: Worker -> Handle -> IO () -> [String] -> IO Int
compile worker h atInterface args0 = do
    args <- case break (== "-c") (removeRTS args0) of
        (before, _ : after) -> return (before ++ after)
        _                   -> unsupported "not a -c compile"
    -- See Note [The minimal build server]: before the flags are parsed.
    when ("-fno-state-hack" `elem` args) $ unsupported "-fno-state-hack"
    -- 'defaultErrorHandler' takes every exception as ghc's main does, so a
    -- 'NotSupported' is taken out inside it and thrown again outside.
    r <- try $ defaultErrorHandler (hPutStrLn h) (FlushOut (hFlush h)) $
        try $ asUnsupported $ runGhc (Just (wLibdir worker)) (compileGhc h atInterface args)
    case r of
        Right (Right ())                -> return 0
        Right (Left (NotSupported why)) -> unsupported why
        Left ExitSuccess                -> return 0
        Left (ExitFailure k)            -> return k

-- | The session of a request: ghc's command-line handling for one-shot mode
-- (as in ghc's main, for -c and one source), then 'oneShot' with the
-- request's phase hook. The output goes to the handle; 'atInterface' runs
-- once the interface is written.
compileGhc :: Handle -> IO () -> [String] -> Ghc ()
compileGhc h atInterface args = do
    modifyLogger (pushLogHook (const (logActionTo h)))
    logger0 <- getLogger
    dflags0 <- getSessionDynFlags
    let dflags1 = dflags0 { ghcMode = OneShot, ghcLink = NoLink, verbosity = 1 }
        logger1 = setLogFlags logger0 (initLogFlags dflags1)
        exitOnError e = printException e >> liftIO (exitWith (ExitFailure 1))
    prettyPrintGhcErrors logger1 $ handleSourceError exitOnError $ do
        (dflags2, fileish, warns) <-
            parseDynamicFlags logger1 dflags1 (map (mkGeneralLocated "on the commandline") args)
        liftIO $ printOrThrowDiagnostics logger1 (initPrintConfig dflags2) (initDiagOpts dflags2)
            (GhcDriverMessage <$> warns)
        let (dflags3, srcs, objs) = parseTargetFiles dflags2 (map unLoc fileish)
        src <- case (srcs, objs) of
            ([s], []) -> return s
            _         -> liftIO (unsupported "not one source file")
        when (initialUnique dflags3 /= 0 || uniqueIncrement dflags3 /= 1) $
            liftIO (unsupported "-dinitial-unique or -dunique-increment")
        when (not (null (pluginModNames dflags3)) || not (null (externalPluginSpecs dflags3))) $
            liftIO (unsupported "needs the interpreter: plugins")
        _ <- setSessionDynFlags dflags3
        modifySession $ \hsc_env -> hsc_env
            { hsc_interp = Nothing
            , hsc_hooks  = (hsc_hooks hsc_env) { runPhaseHook = Just (phaseHook atInterface) } }
        hsc_env <- getSession
        liftIO (oneShot hsc_env NoStop [src])

-- | The phase hook of a request: the checks before typechecking, the
-- interface before the code output.
phaseHook :: IO () -> PhaseHook
phaseHook atInterface = PhaseHook $ \phase -> case phase of
    T_Hsc _ mod_sum -> do
        let dflags = ms_hspp_opts mod_sum
            needs  = [ "TemplateHaskell" | xopt LangExt.TemplateHaskell dflags ]
                  ++ [ "QuasiQuotes" | xopt LangExt.QuasiQuotes dflags ]
        unless (null needs) $ unsupported ("needs the interpreter: " ++ unwords needs)
        when (hasNoStateHack dflags) $ unsupported "-fno-state-hack"
        source <- BS.readFile (ms_hspp_file mod_sum)
        when (hasAnnPragma source) $ unsupported "needs the interpreter: ANN pragma"
        runPhase phase
    _ -> interfaceFirst atInterface phase

-- | A missing interpreter that the checks did not foresee is unsupported
-- too.
asUnsupported :: IO a -> IO a
asUnsupported = handle $ \e -> case e of
    InstallationError msg
        | "Couldn't find a target code interpreter" `isPrefixOf` msg
        -> unsupported "needs the interpreter"
    _ -> throwIO e

-- | Whether an argument names a Haskell source file.
isSource :: String -> Bool
isSource a = any (`isSuffixOf` a) [".hs", ".lhs", ".hs-boot", ".lhs-boot", ".hsig"]

-- | Drop @+RTS ... -RTS@: they are for a ghc process.
removeRTS :: [String] -> [String]
removeRTS ("+RTS" : rest) = removeRTS (drop 1 (dropWhile (/= "-RTS") rest))
removeRTS (a : rest)      = a : removeRTS rest
removeRTS []              = []

-- | Whether the source has an ANN pragma; conservatively, also one in a
-- comment or a string.
hasAnnPragma :: BS.ByteString -> Bool
hasAnnPragma s
    | BS.null rest = False
    | otherwise    = BS8.map toLower name == BS8.pack "ann" || hasAnnPragma after
  where
    rest  = snd (BS.breakSubstring (BS8.pack "{-#") s)
    after = BS.drop 3 rest
    name  = BS8.takeWhile isAlphaNum (BS8.dropWhile isSpace after)

{- Note [Released ghc libraries]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The worker is built against the tree's ghc library, for the stage-1 and
stage-2 compilers, and against the bootstrap compiler's installed ghc
library, for the build of the stage-1 compiler. What the interfaces hold:

* The worker of the stage-1 and of the stage-2 compiler writes the interface
  of `ghc -c`, with 'hscWriteIfaceAfterCafAnalysis'.

* The bootstrap compiler's worker writes it without the code generator's
  information (no CAF information, LFInfo and tag signatures), as
  'hscWriteIfaceBeforeCodeGen' would: the importers built with it make
  conservative assumptions. A released library has neither function, so
  there the phase hook replaces the backend phase of a module compiled to
  object code ('runHscBackendPhase' of the release).

The replacement:

* It makes the interface without the code generator's information, writes
  it as a simple interface (with -dynamic-too both), runs 'atInterface', then
  generates the code and compiles the stub and the foreign files. The
  interface is not written again.

* With -dynamic-too the backend phase runs a second time, for the dynamic
  way: that run only generates the code.

* What the replacement does not do is unsupported: the bytecode backend,
  -fbyte-code-and-object-code and -fwrite-if-simplified-core. These are
  found in the backend phase, after typechecking.

* A boot or signature file gets no 'Interface' reply, only its end.

The definitions for a released library go once the oldest supported boot
compiler has 'hscWriteIfaceAfterCafAnalysis'.
-}

-- | Run a phase after typechecking: a module compiled to code gets its
-- interface before its code output, and 'atInterface' runs once the
-- interface is written. See Note [Released ghc libraries].
interfaceFirst :: IO () -> TPhase a -> IO a
#if MIN_VERSION_ghc(10,1,0)
interfaceFirst atInterface phase = case phase of
    T_HscPostTc hsc_env _ _ _ _ -> do
        action <- runPhase phase >>= hscWriteIfaceAfterCafAnalysis hsc_env
        atInterface
        return action
    _ -> runPhase phase
#else
interfaceFirst atInterface phase = case phase of
    T_HscBackend pipe_env hsc_env _ src_flavour location action@HscRecomp{} -> do
        let dflags = hsc_dflags hsc_env
            bcknd = backend dflags
            mod_location = hscs_mod_location action
        unless (backendWritesFiles bcknd) $ unsupported "the bytecode backend"
        when (gopt Opt_ByteCodeAndObjectCode dflags) $ unsupported "-fbyte-code-and-object-code"
        when (gopt Opt_WriteIfSimplifiedCore dflags) $ unsupported "-fwrite-if-simplified-core"
        iface <- mkFullIface hsc_env (hscs_partial_iface action) Nothing Nothing
#if MIN_VERSION_ghc(9,11,0)
                     NoStubs []
#endif
        when (dynamicTooState dflags /= DT_Dyn) $ do
            hscMaybeWriteIface (hsc_logger hsc_env) dflags True iface
                               (hscs_old_iface_hash action) mod_location
            atInterface
        out <- phaseOutputFilenameNew (hscPostBackendPhase src_flavour bcknd) pipe_env hsc_env (Just location)
        (o, stub, foreign_files, _, _) <- hscGenHardCode hsc_env (hscs_guts action) mod_location out
        stub_o <- mapM (compileStub hsc_env) stub
        foreign_os <- mapM (uncurry (compileForeign hsc_env)) foreign_files
        return (maybe [] pure stub_o ++ foreign_os, iface, emptyHomeModInfoLinkable, o)
    _ -> runPhase phase
#endif

-- | The log action of a request: ghc's, with the handle for its output and
-- its errors.
logActionTo :: Handle -> LogAction
#if MIN_VERSION_ghc(9,14,0)
logActionTo h = defaultLogActionWithHandles h h
#else
-- defaultLogAction of the release, with the handle; without -ddump-json.
logActionTo h logflags msg_class srcSpan msg = case msg_class of
    MCDiagnostic SevIgnore _ _ -> return ()
    MCDiagnostic {} -> do
        caret <- if log_show_caret logflags then getCaretDiagnostic msg_class srcSpan else return empty
        put $ getPprStyle $ \style -> withPprStyle (setStyleColoured True style)
            (mkLocMessageWarningGroups (log_show_warn_groups logflags) msg_class srcSpan msg
             $+$ caret $+$ blankLine)
    MCDump -> put (msg $$ blankLine)
    MCInteractive -> defaultLogActionHPutStrDoc logflags False h msg
    _ -> put msg
  where
    put = defaultLogActionHPrintDoc logflags False h
#endif
