{-# LANGUAGE LambdaCase, CPP, RankNTypes, RecordWildCards, GADTs, ScopedTypeVariables, LinearTypes, TypeApplications #-}
module GHCi.Server
  ( MessageHook
  , CustomMessageHandler
  , serv
  , servWithCustom
  , defaultServer
  , defaultServerWithCustom
  )
where

import Prelude
import GHCi.RemoteTypes (localRef)
import GHCi.Run
import GHCi.Run.Breakpoints
import GHCi.Signals
import GHCi.TH
import GHCi.Message
import Data.ByteString (ByteString)
import Data.IORef
#if defined(wasm32_HOST_ARCH)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Internal as B
import qualified Data.ByteString.Unsafe as B
import qualified Data.ByteString.Lazy as LB
import Foreign
import Foreign.ForeignPtr.Unsafe
import GHC.Wasm.Prim
#else
import GHCi.Utils
#endif

import Control.DeepSeq
import Control.Exception
import Control.Monad
import Data.Binary

import Text.Printf
import System.Environment (getProgName, getArgs)
import System.Exit
import System.IO

import Control.Concurrent
#if !MIN_VERSION_base(4,23,0)
import GHC.Conc (labelThread)
#endif
import GHCi.Message.Async (runWriteReply, (%>>=), WriteReply, ReplyResult(..), closingPipe)
import GHCi.Server.Threads

type MessageHook = Msg -> IO Msg

-- | How to interpret the 'CustomCommand'.
type CustomMessageHandler = Word8 -> ByteString -> IO (Maybe ByteString)

noCustomHandler :: CustomMessageHandler
noCustomHandler _ _ = return Nothing

trace :: String -> IO ()
trace s = getProgName >>= \name -> hPrintf stderr "[%20s] %s\n" name s

serv :: Bool -> MessageHook -> Pipe -> IO ()
serv verbose hook pipe =
  servWithCustom verbose hook pipe noCustomHandler

servWithCustom
  :: Bool
  -> MessageHook
  -> Pipe
  -> CustomMessageHandler
  -> IO ()
servWithCustom verbose hook pipe customHandler = do
  ref <- newIORef False
  withThreadManager $ \mngr -> handle @PipeClosedException (const $ pure ()) $ do
    loop ref mngr `finally` closePipe pipe
 where
  loop doneRef mngr = do
    when verbose $ trace "reading pipe..."

    handleRemoteCall pipe hook $ \wr setCancel (msg :: Message a) ->

      when verbose (trace ("msg: " ++ (show msg))) %>>= \_ ->

      case msg of
        CustomMessage tag payload _ -> handleCustom tag payload %>>= writeReply wr
        Shutdown                  -> writeIORef doneRef True >> closingPipe pipe >>
                                     reply ()                %>>= \r ->
                                     runWriteReply wr (Right r) ignorePipeClosedException
        -- Run splices concurrently without blocking the server thread
        RunTH ii rst rq ty loc      -> localRef rst %>>= \ st -> localRef rq %>>= \ q ->
                                     handleAsync wr
                                     (wrapRunTH ii (runTH pipe ii st q ty loc))
                                     (setCancel . killThreadAsync)
        RunModFinalizers ii rst rqs -> localRef rst %>>= \ st -> mapM localRef rqs %>>= \ qs ->
                                     handleAsync wr
                                     (wrapRunTH ii (runModFinalizerRefs pipe ii st qs))
                                     (setCancel . killThreadAsync)

        -- Wait off the main thread and reply asynchronously once ready. This
        -- wait thread is killed if the wait request is cancelled, but a result
        -- of the target thread can still be read e.g. with a follow-up wait.
        -- If the target thread should be killed, see 'ThrowToThread'.
        -- See Note [interpreter redirectInterrupts and signal handling] for both.
        WaitThreadResult{}        -> handleAsync wr
                                     (run msg >>= reply)
                                     (setCancel . void . forkIO . killThread)
        -- Run throwTo off the main thread in case the user program behaves
        -- "badly" wrt async exceptions.
        ThrowToThread{}           -> handleAsync wr
                                     (run msg >>= reply)
                                     (setCancel . void . forkIO . killThread)

        _other                    -> run msg >>= reply        %>>= writeReply wr

    isDone <- readIORef doneRef
    if isDone then pure ()
              else loop doneRef mngr
    where
      handleAsync :: WriteReply a %1 -> IO a -> (ThreadId -> IO ()) -> IO ()
      handleAsync wr h cancel = spawnFinally mngr (\ r -> runWriteReply wr r ignorePipeClosedException) h cancel

      -- ignores PipeClosedException when writing reply, to avoid uncaught
      -- exception messages on Shutdown. If there's an actual error it's
      -- reported as a different exception type.
      ignorePipeClosedException = \case
        ReplyWritingError e
          | Just e' <- fromException @PipeClosedException e
          , Nothing <- inner e'
          -> pure ()
          | otherwise
          -> throwIO e
        _ -> pure ()

      killThreadAsync tid = do
        k <- forkIO (killThread tid)
        labelThread k "GHCi server canceller"

  handleCustom tag payload = do
    mresp <- customHandler tag payload
    case mresp of
      Just resp -> reply resp
      Nothing ->
        error $ "GHCi.Server: unhandled CustomMessage with tag " ++ show tag

  reply :: forall a. Show a => a -> IO a
  reply r = do
    when verbose $ trace ("writing pipe: " ++ show r)
    return r -- the result of the handler is passed to writeReply

  -- Run some TH code, which may interact with GHC by sending
  -- THMessage requests, and then finally send RunTHDone followed by a
  -- QResult.  For an overview of how TH works with Remote GHCi, see
  -- Note [Remote Template Haskell] in libraries/ghci/GHCi/TH.hs.
  wrapRunTH :: forall a. (Binary a, Show a) => InboxId -> IO a -> IO (QResult a)
  wrapRunTH ii io = do
    -- See Note [Disable breakpoints in certain threads]
    disableThreadBreakpoints =<< myThreadId
    when verbose $ trace "wrapRunTH..."
    r <- try io
    when verbose $ trace "wrapRunTH done."
    when verbose $ trace "writing RunTHDone."
    remoteTHCall pipe ii RunTHDone
    case r of
      Left e
        | Just (GHCiQException _ err) <- fromException e  -> do
           when verbose $ trace ("QFail " ++ show err)
           reply (QFail err :: QResult a)
        | otherwise -> do
           str <- showException e
           when verbose $ trace ("QException " ++ str)
           reply (QException str :: QResult a)
      Right a -> do
        when verbose $ trace "QDone"
        reply (QDone a)

  -- carefully when showing an exception, there might be other exceptions
  -- lurking inside it.  If so, we return the inner exception instead.
  showException :: SomeException -> IO String
  showException e0 = do
     when verbose $ trace "showException"
     r <- try $ evaluate (force (show (e0::SomeException)))
     case r of
       Left e -> showException e
       Right str -> return str

-- | Default server
#if defined(wasm32_HOST_ARCH)
defaultServer :: Callback (JSVal -> IO ()) -> Callback (IO JSUint8Array) -> Callback (JSUint8Array -> IO ()) -> IO ()
defaultServer cb_sig cb_recv cb_send =
  defaultServerWithCustom cb_sig cb_recv cb_send noCustomHandler

defaultServerWithCustom
  :: Callback (JSVal -> IO ())
  -> Callback (IO JSUint8Array)
  -> Callback (JSUint8Array -> IO ())
  -> CustomMessageHandler
  -> IO ()
defaultServerWithCustom cb_sig cb_recv cb_send customHandler = do
  args <- getArgs
  let rest = args
#else
defaultServer :: IO ()
defaultServer = defaultServerWithCustom noCustomHandler

defaultServerWithCustom :: CustomMessageHandler -> IO ()
defaultServerWithCustom customHandler = do
  args <- getArgs
  (outh, inh, rest) <-
      case args of
        arg0:arg1:rest -> do
            inh  <- readGhcHandle ReadMode arg1
            outh <- readGhcHandle WriteMode arg0
            return (outh, inh, rest)
        _ -> dieWithUsage
#endif

  (verbose, rest') <- case rest of
    "-v":rest' -> return (True, rest')
    _ -> return (False, rest)

  (wait, rest'') <- case rest' of
    "-wait":rest'' -> return (True, rest'')
    _ -> return (False, rest')

  unless (null rest'') $
    dieWithUsage

#if defined(wasm32_HOST_ARCH)
  -- See Note [wasm ghci signal handlers] for details
  ignoreInterrupts $ js_register_signal_handler cb_sig
  pipe <- mkPipeFromContinuations (recv_buf cb_recv) (send_buf cb_send) (pure ()) (pure ())
#else
  when verbose $
    printf "GHC iserv starting (in: %s; out: %s)\n" (show inh) (show outh)
  ignoreInterrupts
  pipe <- mkPipeFromHandles inh outh
#endif

  when wait $ do
    when verbose $
      putStrLn "Waiting 3s"
    threadDelay 3000000

  servWithCustom verbose hook pipe customHandler

  where hook = return -- empty hook

dieWithUsage :: IO a
dieWithUsage = do
    prog <- getProgName
    die $ prog ++ ": " ++ msg
  where
#if defined(WINDOWS)
    msg = "usage: iserv <write-handle> <read-handle> [-v]"
#else
    msg = "usage: iserv <write-fd> <read-fd> [-v]"
#endif

#if defined(wasm32_HOST_ARCH)

newtype Callback a = Callback JSVal

newtype JSUint8Array = JSUint8Array { unJSUint8Array :: JSVal }

recv_buf :: Callback (IO JSUint8Array) -> IO ByteString
recv_buf cb = do
  buf <- js_recv_buf cb
  len <- js_buf_len buf
  fp <- mallocForeignPtrBytes len
  js_download_buf buf $ unsafeForeignPtrToPtr fp
  freeJSVal $ unJSUint8Array buf
  evaluate $ B.fromForeignPtr0 fp len

send_buf :: Callback (JSUint8Array -> IO ()) -> B.Builder -> IO ()
send_buf cb b = do
  buf <- evaluate $ LB.toStrict $ B.toLazyByteString b
  B.unsafeUseAsCStringLen buf $ \(ptr, len) -> js_send_buf cb ptr len

foreign import javascript unsafe "dynamic"
  js_register_signal_handler :: Callback (JSVal -> IO ()) -> JSVal -> IO ()

foreign import javascript "dynamic"
  js_recv_buf :: Callback (IO JSUint8Array) -> IO JSUint8Array

foreign import javascript unsafe "$1.byteLength"
  js_buf_len :: JSUint8Array -> IO Int

foreign import javascript unsafe "(new Uint8Array(__exports.memory.buffer, $2, $1.byteLength)).set($1)"
  js_download_buf :: JSUint8Array -> Ptr a -> IO ()

foreign import javascript unsafe "$1(new Uint8Array(__exports.memory.buffer, $2, $3))"
  js_send_buf :: Callback (JSUint8Array -> IO ()) -> Ptr a -> Int -> IO ()

foreign export javascript "defaultServer"
  defaultServer :: Callback (JSVal -> IO ()) -> Callback (IO JSUint8Array) -> Callback (JSUint8Array -> IO ()) -> IO ()

#endif
