-- | hadrian as the client of the build server ghc-worker-mini. See Note [The
-- build server in hadrian].
module BuildServer (
    BuildServer, newBuildServer, useBuildServer, compileServed, bootWorkerRules
    ) where

import Control.Concurrent
import Control.Exception (IOException, catch, try)
import qualified Data.Map.Strict as Map
import Development.Shake.Command (cmd_)
import qualified Development.Shake.FilePath as Shake
import GHC.Conc (getNumProcessors)
import qualified System.Directory as IO
import System.IO
import System.Process (CreateProcess(..), StdStream(..), createProcess, proc, readProcess)
import Text.Read (readMaybe)

import Base
import Builder
import Hadrian.Builder (BuildInfo (..))
import Flavour.Type
import Oracles.Flag (Flag(CrossCompiling), flag)
import Oracles.Setting (isJsTarget)
import Packages
import Settings (flavour)
import Settings.Program (programContext)

{- Note [The build server in hadrian]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With the flavour transformer build_server (the flavour's 'ghcBuildServer'),
hadrian compiles the Haskell modules of the Stage0,
Stage1 and Stage2 contexts through ghc-worker-mini (utils/ghc-worker-mini,
Note [The minimal build server] there), one worker per compiler, so that a
module's importers can start once its interface is written, before its code
is output. Not served:

* JavaScript targets;
* Stage2 when cross-compiling: a Stage1 program runs on the target.

* The worker of the stage-N compiler is the program ghc-worker-mini of stage
  N-1, as the compiler itself is ghc-bin of stage N-1. It is in no stage's
  package list: it is built (Rules.Program) and started by the first compile
  that needs it, so it is in no binary distribution.

* The worker of the bootstrap compiler (the Stage0 contexts) links the
  bootstrap compiler's own ghc library, as the Stage0 programs link the
  tree's: one command of the bootstrap ghc builds it into
  <build root>/build-server/stage0 ('bootWorkerRules'). If that ghc library
  is not installed, the command fails. With a released ghc library the worker
  writes the interface itself, without the code generator's information (Note
  [Released ghc libraries] in utils/ghc-worker-mini/Main.hs). The other
  workers write the interfaces of a build without the server.

* A worker runs as a child of hadrian with its stdin and stdout as the
  channel and its stderr appended to <build root>/build-server/<stage>.log,
  with +RTS -N<-j> and -A64M (with -j above 2; with the default allocation
  area the worker spent much of its time in collections that stop all its
  compiles). It ends when hadrian ends and closes the channel.

* A module has two rules (Note [The two rules of a Haskell module] in
  Rules.Compile): the interface's rule sends the request and returns when the
  interface is written ('Interface'); the object's rule sends 'Generate' and
  waits for the end of the request. 'compileServed' does the first and returns
  the second.

* Both rules wait in their -j slot: hadrian is the only scheduler, and the
  compiles never use more threads than -j. Shake resumes a rule whose
  dependencies are ready before it starts a new one, so a final rule runs
  soon after its interface is written, which bounds the number of modules
  waiting in the worker with their code.

* The objects differ from run to run in their local names (the worker's
  compiles share one unique supply): such a build is not bit-for-bit
  reproducible.

* The command line is the one 'Ghc CompileHs' gets without the server
  (Utilities.buildWithResourcesUsing), with the same argument hash.

* 'Unsupported' (the module needs the interpreter): hadrian runs ghc itself.
  A failed compile fails the rule as ghc would. A failing worker fails the
  rule and names the worker's log; there is no second attempt.
-}

-- | The messages of the protocol (Note [The minimal build server] in
-- utils/ghc-worker-mini/Main.hs); 'show' and 'read' must agree with it.
data Request = Compile Int [String] | Generate Int
    deriving (Show, Read)

data Reply
    = Interface Int String
    | Done Int Int String
    | Unsupported Int String
    | Failed Int String
    deriving (Show, Read)

replyNumber :: Reply -> Int
replyNumber r = case r of
    Interface n _   -> n
    Done n _ _      -> n
    Unsupported n _ -> n
    Failed n _      -> n

data Worker = Worker
    { workerInput   :: MVar Handle
    , workerReplies :: MVar (Maybe (Map.Map Int (Chan Reply)))
      -- ^ The requests waiting for replies; Nothing once the worker ended
    , workerNext    :: MVar Int
    , workerLog     :: FilePath
    }

-- | The workers started so far.
newtype BuildServer = BuildServer (MVar (Map.Map Stage Worker))

newBuildServer :: IO BuildServer
newBuildServer = BuildServer <$> newMVar Map.empty

-- | Whether the build server compiles the Haskell modules of a stage.
useBuildServer :: Stage -> Action Bool
useBuildServer st = do
    wanted <- ghcBuildServer <$> flavour
    if not (wanted st) then return False else do
        js <- isJsTarget st
        cross <- flag CrossCompiling
        return $ case st of
            Stage0 {} -> True
            Stage1    -> not js
            Stage2    -> not js && not cross
            Stage3    -> False

-- | The worker of the compiler of a stage, started if it is not yet.
worker :: BuildServer -> Stage -> Action Worker
worker (BuildServer workers) st0 = do
    -- Both Stage0 stages have the bootstrap compiler.
    let st = if isStage0 st0 then stage0InTree else st0
    root <- buildRoot
    path <- if isStage0 st then return (root -/- bootWorkerPath)
            else programPath =<< programContext (predStage st) ghcWorkerMini
    -- Built first, but no dependency: a new worker changes no object.
    orderOnly [path]
    -- The compiler's top directory, where ghc finds its settings, asked
    -- when the worker starts: the bootstrap compiler's own, else beside the
    -- bin directory of the stage the compiler and the worker are built in.
    libdir <- if isStage0 st
        then do
            ghc <- builderPath (Ghc CompileHs st)
            return (takeWhile (`notElem` "\r\n") <$> readProcess ghc ["--print-libdir"] "")
        else return <$> stageLibPath (predStage st)
    threads <- shakeThreads <$> getShakeOptions
    jobs <- if threads > 0 then return threads else liftIO getNumProcessors
    let logFile = root -/- "build-server" -/- stageString st <.> "log"
        rts = [ "-N" ++ show jobs ] ++ [ "-A64M" | jobs > 2 ]
    liftIO $ modifyMVar workers $ \ws -> case Map.lookup st ws of
        Just w -> return (ws, w)
        Nothing -> do
            w <- libdir >>= \dir -> startWorker path dir rts logFile
            return (Map.insert st w ws, w)

-- | The worker of the bootstrap compiler, relative to the build root.
bootWorkerPath :: FilePath
bootWorkerPath = "build-server" -/- "stage0" -/- "ghc-worker-mini" <.> Shake.exe

-- | One command of the bootstrap ghc builds its worker, against its own ghc
-- library.
bootWorkerRules :: Rules ()
bootWorkerRules = do
    root <- buildRootRules
    root -/- bootWorkerPath %> \out -> do
        let src = "utils/ghc-worker-mini/Main.hs"
        need [src]
        ghc <- builderPath (Ghc CompileHs stage0InTree)
        cmd_ ghc [ "--make", "-package-env", "-", "-package", "ghc"
                 , "-threaded", "-rtsopts", "-O", "-Wall"
                 , "-outputdir", takeDirectory out -/- "build", "-o", out, src ]

startWorker :: FilePath -> FilePath -> [String] -> FilePath -> IO Worker
startWorker path libdir rts logFile = do
    IO.createDirectoryIfMissing True (takeDirectory logFile)
    logH <- openFile logFile AppendMode
    (Just input, Just output, _, _) <- createProcess (proc path (("-B" ++ libdir) : "+RTS" : rts ++ ["-RTS"]))
        { std_in = CreatePipe, std_out = CreatePipe, std_err = UseHandle logH }
    forM_ [input, output] $ \h -> hSetEncoding h utf8 >> hSetBuffering h LineBuffering
    w <- Worker <$> newMVar input <*> newMVar (Just Map.empty) <*> newMVar 0 <*> pure logFile
    _ <- forkIO (readReplies w output)
    return w

-- | Hand each reply to its request; at the worker's end, fail the waiting
-- requests.
readReplies :: Worker -> Handle -> IO ()
readReplies w output = loop
  where
    loop = do
        line <- try (hGetLine output) :: IO (Either IOException String)
        case line of
            Left _ -> ended "the worker ended"
            Right l -> case readMaybe l of
                Nothing -> ended ("not a reply from the worker: " ++ l)
                Just r -> do
                    let n = replyNumber r
                        final = case r of Interface {} -> False; _ -> True
                    ch <- modifyMVar (workerReplies w) $ \m ->
                        return ( if final then Map.delete n <$> m else m
                               , Map.lookup n =<< m )
                    forM_ ch $ \c -> writeChan c r
                    loop
    ended why = do
        waiting <- swapMVar (workerReplies w) Nothing
        forM_ (maybe [] Map.toList waiting) $ \(n, ch) -> writeChan ch (Failed n why)

-- | Send a message. When the worker has ended, 'readReplies' fails the
-- waiting requests, which names the worker's log; the write error itself is
-- dropped.
send :: Worker -> Request -> IO ()
send w r = withMVar (workerInput w) (\h -> hPutStrLn h (show r))
    `catch` \(_ :: IOException) -> return ()

-- | Send a request: its number and replies.
start :: Worker -> [String] -> IO (Int, Chan Reply)
start w args = do
    n <- modifyMVar (workerNext w) (\k -> return (k + 1, k))
    ch <- newChan
    alive <- modifyMVar (workerReplies w) $ \m ->
        return (Map.insert n ch <$> m, isJust m)
    if alive then send w (Compile n args) else writeChan ch (Failed n "the worker ended")
    return (n, ch)

-- | Compile a Haskell module up to its interface, with the builder's
-- arguments. The result generates the code.
compileServed :: BuildServer -> Builder -> BuildInfo -> Action (Action ())
compileServed server builder info = do
    w <- worker server (builderStage builder)
    -- The resources (the package database) only while the worker reads it.
    (n, ch, r) <- withResources (buildResources info) $ liftIO $ do
        (n, ch) <- start w (buildArgs info ++ buildInputs info)
        (,,) n ch <$> readChan ch
    case r of
        Interface _ out -> do
            liftIO (hPutStr stderr out)
            return $ liftIO (send w (Generate n) >> readChan ch) >>= finish w builder info
        _ -> return () <$ finish w builder info r
  where
    builderStage (Ghc _ st) = st
    builderStage b = error ("BuildServer: not a ghc builder: " ++ show b)

-- | The end of a request.
finish :: Worker -> Builder -> BuildInfo -> Reply -> Action ()
finish w builder info r = case r of
    Done _ 0 out -> liftIO (hPutStr stderr out)
    Done _ code out -> do
        liftIO (hPutStr stderr out)
        fail $ unlines [ "Build server: ghc failed with exit code " ++ show code
                       , "Command line: ghc " ++ unwords args ]
    Unsupported _ _ -> runBuilderWith builder info
    Failed _ why -> failWorker w args why
    Interface _ _ -> failWorker w args "a second interface reply"
  where
    args = buildArgs info ++ buildInputs info

failWorker :: Worker -> [String] -> String -> Action a
failWorker w args why = fail $ unlines
    [ "Build server: the worker failed: " ++ why
    , "Command line: ghc " ++ unwords args
    , "Worker log: " ++ workerLog w ]
