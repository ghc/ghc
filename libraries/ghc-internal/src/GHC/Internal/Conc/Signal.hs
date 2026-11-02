{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE MagicHash #-}

module GHC.Internal.Conc.Signal
        ( Signal
        , HandlerFun
        , setHandler
        , runHandler
        , runHandlerPtr
        , runHandlers
        , runHandlersPtr
        ) where

import GHC.Internal.Base
import GHC.Internal.Prim (RealWorld, seq,
                          MutableByteArray#, mutableByteArrayContents#)
import GHC.Internal.Control.Concurrent.MVar (MVar, newMVar, withMVar)
import GHC.Internal.Data.Dynamic (Dynamic)
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Foreign.C.Types (CInt)
import GHC.Internal.ForeignPtr (ForeignPtr(..), ForeignPtrContents(..))
import GHC.Internal.Foreign.ForeignPtr (newForeignPtr)
import GHC.Internal.Foreign.StablePtr (castPtrToStablePtr, castStablePtrToPtr,
                          deRefStablePtr, freeStablePtr, newStablePtr)
import GHC.Internal.Foreign.Ptr (Ptr, castPtr)
import GHC.Internal.Foreign.Marshal.Alloc (finalizerFree)
import GHC.Internal.Arr (inRange)
import GHC.Internal.Conc.Sync (myThreadId, labelThread, forkIO, childHandler)
import GHC.Internal.IO (catch, mask_, unsafePerformIO)
import GHC.Internal.IOArray (IOArray, boundsIOArray, newIOArray,
                    unsafeReadIOArray, unsafeWriteIOArray)
import GHC.Internal.Maybe (Maybe(..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Word (Word8)
import GHC.Internal.Num as Rebindable( fromInteger )  -- For known-key names

------------------------------------------------------------------------
-- Signal handling

type Signal = CInt

maxSig :: Int
maxSig = 64

type HandlerFun = ForeignPtr Word8 -> IO ()

-- Lock used to protect concurrent access to signal_handlers.  Symptom
-- of this race condition is GHC bug #1922, although that bug was on
-- Windows a similar bug also exists on Unix.
signal_handlers :: MVar (IOArray Int (Maybe (HandlerFun,Dynamic)))
signal_handlers = unsafePerformIO $ do
  arr <- newIOArray (0, maxSig) Nothing
  m <- newMVar arr
  sharedCAF m getOrSetGHCConcSignalSignalHandlerStore
{-# NOINLINE signal_handlers #-}

foreign import ccall unsafe "getOrSetGHCConcSignalSignalHandlerStore"
  getOrSetGHCConcSignalSignalHandlerStore :: Ptr a -> IO (Ptr a)

setHandler :: Signal -> Maybe (HandlerFun, Dynamic)
           -> IO (Maybe (HandlerFun, Dynamic))
setHandler sig handler = do
  let int = fromIntegral sig
  withMVar signal_handlers $ \arr ->
    if not (inRange (boundsIOArray arr) int)
      then errorWithoutStackTrace "GHC.Internal.Conc.setHandler: signal out of range"
      else do old <- unsafeReadIOArray arr int
              unsafeWriteIOArray arr int handler
              return old

-- TODO: {-# DEPRECATED runHandlers "Internal (unused) GHC machinery. Do not use." #-}
runHandlers :: ForeignPtr Word8 -> Signal -> IO ()
runHandlers p_info sig = do
  _ <- forkIO $ do
          tid <- myThreadId
          labelThread tid "signal handler"
          runHandler p_info sig
  return ()

-- TODO: {-# DEPRECATED runHandlersPtr "Internal (unused) GHC machinery. Do not use." #-}
runHandlersPtr :: Ptr Word8 -> Signal -> IO ()
runHandlersPtr p s = do
  fp <- newForeignPtr finalizerFree p
  runHandlers fp s

runHandler :: ForeignPtr Word8 -> Signal -> IO ()
runHandler p_info sig = do
  let int = fromIntegral sig
  handler <- withMVar signal_handlers $ \arr ->
    if not (inRange (boundsIOArray arr) int)
      then return Nothing
      else unsafeReadIOArray arr int
  case handler of
    Nothing    -> return ()
    Just (f,_) -> f p_info

-- | Used by in-RTS I\/O managers to execute signal handlers.
--
-- The RTS runs this in a new thread, so we report uncaught exceptions the
-- same way as 'forkIO' does.
runHandlerPtr :: MutableByteArray# RealWorld -> Signal -> IO ()
runHandlerPtr mbarr# s =
  let fp = ForeignPtr (mutableByteArrayContents# mbarr#)
                      (PlainPtr mbarr#)
   in fp `seq` (runHandler fp s `catch` childHandler)

-- Machinery needed to ensure that we only have one copy of certain
-- CAFs in this module even when the base package is present twice, as
-- it is when base is dynamically loaded into GHCi.  The RTS keeps
-- track of the single true value of the CAF, so even when the CAFs in
-- the dynamically-loaded base package are reverted, nothing bad
-- happens.
--
sharedCAF :: a -> (Ptr a -> IO (Ptr a)) -> IO a
sharedCAF a get_or_set =
  mask_ $ do
    stable_ref <- newStablePtr a
    let ref = castPtr (castStablePtrToPtr stable_ref)
    ref2 <- get_or_set ref
    if ref == ref2
      then return a
      else do freeStablePtr stable_ref
              deRefStablePtr (castPtrToStablePtr (castPtr ref2))

