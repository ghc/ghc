{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}

module GHC.Internal.Wasm.Prim.Imports (
  raiseJSException,
  stg_blockPromise,
  stg_messagePromiseUnit,
  stg_messagePromiseJSVal,
  stg_messagePromiseChar,
  stg_messagePromiseInt,
  stg_messagePromiseInt8,
  stg_messagePromiseInt16,
  stg_messagePromiseInt32,
  stg_messagePromiseInt64,
  stg_messagePromiseWord,
  stg_messagePromiseWord8,
  stg_messagePromiseWord16,
  stg_messagePromiseWord32,
  stg_messagePromiseWord64,
  stg_messagePromisePtr,
  stg_messagePromiseFunPtr,
  stg_messagePromiseFloat,
  stg_messagePromiseDouble,
  stg_messagePromiseStablePtr,
  stg_messagePromiseBool
) where

import GHC.Internal.Base
import GHC.Internal.Exception
import GHC.Internal.IO.Unsafe
import GHC.Internal.MVar
import GHC.Internal.Stable
import GHC.Internal.Prim (
    RealWorld, State#, makeStablePtr#, newMVar#, readMVar#,
  )
import GHC.Internal.Wasm.Prim.Types
import GHC.Internal.Unsafe.Coerce ( unsafeCoerce# )
import qualified GHC.Internal.Stack.Types as Rebindable

{-# OPAQUE raiseJSException #-}
raiseJSException :: JSVal -> a
raiseJSException v = throw $ JSException v

{-

Note [stg_blockPromise]
~~~~~~~~~~~~~~~~~~~~~~~

For an async JSFFI import returning IO r, the desugarer emits a
synchronous call that returns a JavaScript Promise as a JSVal.
stg_blockPromise attaches the Promise handlers and returns a thunk of
type r without waiting for the Promise to settle. For a pure import
returning r, the desugarer wraps the whole action in
unsafeDupablePerformIO, so even the JavaScript call is deferred until
the result is demanded.

stg_blockPromise allocates an empty MVar# and creates a stable pointer
to it. It passes the Promise and the stable pointer to msg_p, a
synchronous JSFFI import that calls promise.then(). We must register
the handlers before returning the thunk. Otherwise, if the thunk is
forced too late or never forced at all, the JavaScript host may report
an unhandled rejection (#27334).

The desugarer chooses msg_p based on the result type r. For example,
stg_messagePromiseInt calls rts_promiseResolveInt on fulfillment so
the RTS can box the result with rts_mkInt. All rejection handlers call
rts_promiseReject, which builds a thunk that raises a JSException when
evaluated. In either case the RTS puts the result in the MVar# and
frees the stable pointer.

unsafeDupableInterleaveIO defers the wait until the thunk is forced.
We defer stg_jsffi_check too, since the thread that forces the thunk
may differ from the one that started the import. If the forcing thread
is bound to an InCall frame (as in a C FFI export or a synchronous
JSFFI export), stg_jsffi_check raises WouldBlockException with err_msg
even if the MVar# is already full. Otherwise, readMVar# blocks only if
the MVar# is still empty. It leaves the result in place, so
duplicating the read is safe.

-}

stg_blockPromise :: String -> JSVal -> (JSVal -> StablePtr Any -> IO ()) -> IO r
stg_blockPromise err_msg p msg_p = do
  (MVar mv#) <- IO $ \s0 ->
    case newMVar# s0 of
      (# s1, mv# #) -> case makeStablePtr# mv# s1 of
        (# s2, sp #) -> case unIO (msg_p p $ StablePtr $ unsafeCoerce# sp) s2 of
            -- Both handlers capture the stable pointer to the MVar#.
            -- The result thunk only needs the MVar# and err_msg, so
            -- we can release the Promise's JSVal now.
            (# s3, _ #) -> case unIO (freeJSVal p) s3 of
              (# s4, _ #) -> (# s4, MVar mv# #)
  unsafeDupableInterleaveIO $ IO $ \s0 ->
    case stg_jsffi_check (unsafeCoerce# $ toException $ WouldBlockException err_msg) s0 of
      (# s1 #) -> readMVar# mv# s1

foreign import prim "stg_jsffi_check"
  stg_jsffi_check :: Any -> State# RealWorld -> (# State# RealWorld #)

foreign import javascript unsafe "$1.then(() => __exports.rts_promiseResolveUnit($2), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseUnit :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveJSVal($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseJSVal :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveChar($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseChar :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveInt($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseInt :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveInt8($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseInt8 :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveInt16($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseInt16 :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveInt32($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseInt32 :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveInt64($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseInt64 :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveWord($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseWord :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveWord8($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseWord8 :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveWord16($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseWord16 :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveWord32($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseWord32 :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveWord64($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseWord64 :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolvePtr($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromisePtr :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveFunPtr($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseFunPtr :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveFloat($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseFloat :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveDouble($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseDouble :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveStablePtr($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseStablePtr :: JSVal -> StablePtr Any -> IO ()

foreign import javascript unsafe "$1.then(res => __exports.rts_promiseResolveBool($2, res), err => __exports.rts_promiseReject($2, err))"
  stg_messagePromiseBool :: JSVal -> StablePtr Any -> IO ()
