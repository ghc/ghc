{-# LANGUAGE Trustworthy #-}
{-# LANGUAGE CPP
           , NoImplicitPrelude
           , MagicHash
           , UnboxedTuples
  #-}
{-# OPTIONS_HADDOCK not-home #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  GHC.Internal.Conc.IO
-- Copyright   :  (c) The University of Glasgow, 1994-2002
-- License     :  see libraries/base/LICENSE
--
-- Maintainer  :  ghc-devs@haskell.org
-- Stability   :  internal
-- Portability :  non-portable (GHC extensions)
--
-- Basic concurrency stuff.
--
-- /The API of this module is unstable and not meant to be consumed by the general public./
-- If you absolutely must depend on it, make sure to use a tight upper
-- bound, e.g., @base < 4.X@ rather than @base < 5@, because the interface can
-- change rapidly without much warning.
--
-----------------------------------------------------------------------------

-- No: #hide, because bits of this module are exposed by the stm package.
-- However, we don't want this module to be the home location for the
-- bits it exports, we'd rather have Control.Concurrent and the other
-- higher level modules be the home.  Hence: #not-home

module GHC.Internal.Conc.IO
        ( ensureIOManagerIsRunning
        , ioManagerCapabilitiesChanged
        , interruptIOManager

        -- * Waiting
        , threadDelay
        , registerDelay
        , threadWaitRead
        , threadWaitWrite
        , threadWaitReadSTM
        , threadWaitWriteSTM
        , closeFdWith

#if defined(mingw32_HOST_OS)
        , asyncRead
        , asyncWrite
        , asyncDoProc

        , asyncReadBA
        , asyncWriteBA

        , ConsoleEvent(..)
        , win32ConsoleHandler
        , toWin32ConsoleEvent
#endif
        , raisePrimIOException -- exported for use within RTS
        ) where

import GHC.Internal.Base
#if !defined(mingw32_HOST_OS)
import GHC.Internal.Conc.Sync as Sync
#endif
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Exception (SomeException, Exception(toException))
import qualified GHC.Internal.Foreign.C.Error as C
import GHC.Internal.Foreign.C.Types (CInt)
import GHC.Internal.Maybe (Maybe(Nothing))
import GHC.Internal.STM as STM
import GHC.Internal.Prim (Int#, State#, RealWorld, delay#, raiseIO#)
import GHC.Internal.Real ( fromIntegral )
import GHC.Internal.System.Posix.Types

#if defined(mingw32_HOST_OS)
import GHC.Internal.Conc.Windows (asyncRead, asyncWrite, asyncDoProc, asyncReadBA,
                         asyncWriteBA, ConsoleEvent(..), win32ConsoleHandler,
                         toWin32ConsoleEvent)
#else
import GHC.Internal.Prim (waitRead#, waitWrite#)
#endif

-- A switch to control support for calling in-library I/O managers.
-- Plausible future directions: hoist this to .cabal file feature flag.
#if defined(javascript_HOST_ARCH)
-- Turned off for JS (which only has a single in-RTS I/O manager).
#elif defined(wasm32_HOST_ARCH)
-- Turned off for wasm (which only has in-RTS I/O managers).
#else
-- all other platforms
#define HAVE_IOMGR_IN_LIB
#endif

#if defined(HAVE_IOMGR_IN_LIB)
import GHC.Internal.IO.SubSystem
#if defined(mingw32_HOST_OS)
import qualified GHC.Internal.Conc.Windows as IOMgr
#else
import qualified GHC.Internal.Event.Thread as IOMgr
#endif
#endif

#if defined(wasm32_HOST_ARCH)
import qualified GHC.Internal.Wasm.Prim.Conc as Wasm (threadDelay)
import qualified GHC.Internal.Wasm.Prim.Flag as Wasm (isJSFFIUsed)
#endif

ensureIOManagerIsRunning :: IO ()
ensureIOManagerIsRunning
#if defined(HAVE_IOMGR_IN_LIB)
  | iomgrInLib = IOMgr.ensureIOManagerIsRunning
#endif
  | otherwise  = return ()

-- | Interrupts the current wait of the I/O manager if it is currently blocked.
-- This instructs it to re-read how much it should wait and to process any
-- pending events.
--
-- @since base-4.15
interruptIOManager :: IO ()
interruptIOManager
#if defined(HAVE_IOMGR_IN_LIB)
  | iomgrInLib = IOMgr.interruptIOManager
#endif
  | otherwise  = return ()

ioManagerCapabilitiesChanged :: IO ()
ioManagerCapabilitiesChanged
#if defined(HAVE_IOMGR_IN_LIB)
  | iomgrInLib = IOMgr.ioManagerCapabilitiesChanged
#endif
  | otherwise  = return ()

-- | Block the current thread until data is available to read on the
-- given file descriptor (GHC only).
--
-- This will throw an 'Prelude.IOError' if the file descriptor was closed
-- while this thread was blocked.  To safely close a file descriptor
-- that has been used with 'threadWaitRead', use 'closeFdWith'.
threadWaitRead :: Fd -> IO ()
#if !defined(mingw32_HOST_OS)
threadWaitRead fd
#if defined(HAVE_IOMGR_IN_LIB)
  | iomgrInLib = IOMgr.threadWaitRead fd
#endif
  | otherwise  = IO $ \s ->
        case fromIntegral fd of { I# fd# ->
        case waitRead# fd# s of { s' -> (# s', () #)
        }}
#else
threadWaitRead _fd
  = errorWithoutStackTrace "threadWaitRead: not available on Windows"
#endif


-- | Block the current thread until data can be written to the
-- given file descriptor (GHC only).
--
-- This will throw an 'Prelude.IOError' if the file descriptor was closed
-- while this thread was blocked.  To safely close a file descriptor
-- that has been used with 'threadWaitWrite', use 'closeFdWith'.
threadWaitWrite :: Fd -> IO ()
#if !defined(mingw32_HOST_OS)
threadWaitWrite fd
#if defined(HAVE_IOMGR_IN_LIB)
  | iomgrInLib = IOMgr.threadWaitWrite fd
#endif
  | otherwise  = IO $ \s ->
        case fromIntegral fd of { I# fd# ->
        case waitWrite# fd# s of { s' -> (# s', () #)
        }}
#else
threadWaitWrite _fd
  = errorWithoutStackTrace "threadWaitWrite: not available on Windows"
#endif

-- | Returns an STM action that can be used to wait for data
-- to read from a file descriptor. The second returned value
-- is an IO action that can be used to deregister interest
-- in the file descriptor.
--
-- The deregistration is safe to race against the read completing: a caller
-- that deregisters is racing the I\/O it is cancelling, and deregistering
-- after the read completed does nothing.  It is idempotent for the same
-- reason, so it may be run more than once and from more than one thread.
threadWaitReadSTM :: Fd -> IO (STM.STM (), IO ())
#if !defined(mingw32_HOST_OS)
threadWaitReadSTM fd
#if defined(HAVE_IOMGR_IN_LIB)
  | iomgrInLib = IOMgr.threadWaitReadSTM fd
#endif
  | otherwise  = do
      m <- STM.newTVarIO False
      t <- Sync.forkIO $ do
        threadWaitRead fd
        STM.atomically $ STM.writeTVar m True
      let waitAction = do b <- STM.readTVar m
                          if b then return () else retry
      let killAction = Sync.killThread t
      return (waitAction, killAction)
#else
threadWaitReadSTM _fd
  = errorWithoutStackTrace "threadWaitReadSTM: not available on Windows"
#endif

-- | Returns an STM action that can be used to wait until data
-- can be written to a file descriptor. The second returned value
-- is an IO action that can be used to deregister interest
-- in the file descriptor.
--
-- The deregistration is safe to race against the write becoming possible: a caller
-- that deregisters is racing the I\/O it is cancelling, and deregistering
-- after that happened does nothing.  It is idempotent for the same
-- reason, so it may be run more than once and from more than one thread.
threadWaitWriteSTM :: Fd -> IO (STM.STM (), IO ())
#if !defined(mingw32_HOST_OS)
threadWaitWriteSTM fd
#if defined(HAVE_IOMGR_IN_LIB)
  | iomgrInLib = IOMgr.threadWaitWriteSTM fd
#endif
  | otherwise  = do
      m <- STM.newTVarIO False
      t <- Sync.forkIO $ do
        threadWaitWrite fd
        STM.atomically $ STM.writeTVar m True
      let waitAction = do b <- STM.readTVar m
                          if b then return () else retry
      let killAction = Sync.killThread t
      return (waitAction, killAction)
#else
threadWaitWriteSTM _fd
  = errorWithoutStackTrace "threadWaitWriteSTM: not available on Windows"
#endif

-- | Close a file descriptor in a concurrency-safe way as far as the runtime
-- system is concerned (GHC only).  If you are using 'threadWaitRead' or
-- 'threadWaitWrite' to perform blocking I\/O, you /must/ use this function
-- to close file descriptors, or blocked threads may not be woken.
--
-- Any threads that are blocked on the file descriptor via
-- 'threadWaitRead' or 'threadWaitWrite' will be unblocked by having
-- IO exceptions thrown.
--
-- Note that on systems that reuse file descriptors (such as Linux),
-- using this function on a file descriptor while other threads can still
-- potentially use it is always prone to race conditions without further
-- synchronization.
--
-- It is recommended to only call @'closeFdWith'@ once no other threads can
-- use the given file descriptor anymore.
closeFdWith :: (Fd -> IO ()) -- ^ Low-level action that performs the real close.
            -> Fd            -- ^ File descriptor to close.
            -> IO ()
closeFdWith close fd
#if defined(HAVE_IOMGR_IN_LIB) && !defined(mingw32_HOST_OS)
  | iomgrInLib = IOMgr.closeFdWith close fd
#endif
  | otherwise  = close fd

-- | Suspends the current thread for a given number of microseconds
-- (GHC only).
--
-- There is no guarantee that the thread will be rescheduled promptly
-- when the delay has expired, but the thread will never continue to
-- run /earlier/ than specified.
--
-- Be careful not to exceed @maxBound :: Int@, which on 32-bit machines is only
-- 2147483647 μs, less than 36 minutes.
-- Consider using @Control.Concurrent.Thread.Delay.delay@ from @unbounded-delays@ package.
threadDelay :: Int -> IO ()
threadDelay time
#if defined(HAVE_IOMGR_IN_LIB)
  | iomgrInLib        = IOMgr.threadDelay time
#elif defined(wasm32_HOST_ARCH)
  | Wasm.isJSFFIUsed  = Wasm.threadDelay time
#endif
  | otherwise         = IO $ \s ->
        case time of { I# time# ->
        case delay# time# s of { s' -> (# s', () #)
        }}

-- | Switch the value of returned 'TVar' from initial value 'False' to 'True'
-- after a given number of microseconds. The caveats associated with
-- 'threadDelay' also apply.
--
-- Be careful not to exceed @maxBound :: Int@, which on 32-bit machines is only
-- 2147483647 μs, less than 36 minutes.
--
registerDelay :: Int -> IO (TVar Bool)
registerDelay _usecs
#if defined(HAVE_IOMGR_IN_LIB)
  | iomgrInLib = IOMgr.registerDelay _usecs
#endif
  | otherwise  = errorWithoutStackTrace "registerDelay: requires -threaded"


-- ---------------------------------------------------------------------------
-- PrimIOException

-- FIXME: raisePrimIOException throws an IOException, which is not ideal. It is
-- not in a position to fill in most of the information for an IOException.
-- Much better would be to have a new PrimIOException exception type, and for
-- I/O primops to catch that and rethrow with the proper context. In particular
-- we do not have a proper location, since that's fundamantally something from
-- a higher level library.
--
-- Unfortunately, catching and throwing converts async exceptions to sync ones.
-- This breaks any thunks that, via unsafePerformIO, use such operations. We
-- have tests that check for this, e.g. T26341a T26341b. Catching and rethrowing
-- here would break those tests.
--
-- See issue #2558, #24189 and #26368.

-- | Internal helper funtion used by the in-RTS I\/O managers for reporting
-- exceptions. Do not use directly.
--
-- Do not change the type signature \/ ABI without updating the Cmm callers!
-- There is no signature checking for Cmm to Hs calls.
--
raisePrimIOException :: Int# -> State# RealWorld -> (# State# RealWorld, a #)
raisePrimIOException errno# s =
    let exception :: SomeException
        exception = toException
                      (C.errnoToIOError "threadWaitRead/Write"
                                        (toCErrno errno#)
                                        Nothing Nothing)
     in raiseIO# exception s
  where
    toCErrno :: Int# -> C.Errno
    toCErrno e = C.Errno ((fromIntegral :: Int -> CInt) (I# e))
