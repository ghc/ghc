{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Interacting with the iserv interpreter, whether it is running on an
-- external process or in the current process.
--
module GHC.Runtime.Interpreter
  ( module GHC.Runtime.Interpreter.Types

  -- * High-level interface to the interpreter
  , evalStmt, EvalStatus(..), EvalResult(..), EvalExpr(..)
  , resumeStmt
  , waitThreadResult
  , redirectInterrupts
  , abandonStmt
  , evalIO
  , evalString
  , evalStringToIOString
  , mallocData
  , createBCOs
  , addSptEntry
  , removeSptEntry
  , addHpcModule
  , mkCostCentres
  , costCentreStackInfo
  , newBreakArray
  , storeBreakpoint
  , breakpointStatus
  , getBreakpointVar
  , getClosure
  , whereFrom
  , getModBreaks
  , readIModBreaks
  , readIModBreaksMaybe
  , readIModModBreaks
  , seqHValue
  , evalBreakpointToId

  -- * The object-code linker
  , initObjLinker
  , lookupSymbol
  , lookupSymbolInDLL
  , lookupClosure
  , loadDLLs
  , loadArchive
  , loadObj
  , unloadObj
  , purgeObj
  , addLibrarySearchPath
  , removeLibrarySearchPath
  , resolveObjs
  , findSystemLibrary

  , interpCmd
  , withInterpCmdMasked
  , interpUninterruptibleMask_
  , withExtInterp
  , withExtInterpStatus
  , withIServ
  , withJSInterp
  , stopInterp
  , purgeLookupSymbolCache
  , freeReallyRemoteRef
  , freeHValueRefs
  , mkFinalizedHValue
  , wormhole, wormholeRef
  , fromEvalResult

  -- * Reexport for convenience
  , Message (..)
  , module GHC.Runtime.Interpreter.Process

  -- * High-level interface to the interpreter
  , withInterp
  ) where

import GHC.Prelude

import GHC.Runtime.Interpreter.Types
import GHC.Runtime.Interpreter.JS
import GHC.Runtime.Interpreter.Wasm
import GHC.Runtime.Interpreter.Process
import GHC.Runtime.Utils
import GHCi.Message
import GHCi.RemoteTypes
import GHCi.ResolvedBCO
import GHCi.BreakArray (BreakArray)
import GHC.ByteCode.Breakpoints

import GHC.ByteCode.Types
import GHC.Linker.Types

import GHC.Data.Maybe
import GHC.Data.FastString

import GHC.Types.SrcLoc
import GHC.Types.Basic
import GHC.Types.Error

import GHC.Utils.Panic
import GHC.Utils.Exception as Ex
import GHC.Utils.Outputable
import GHC.Utils.Fingerprint
import GHC.Utils.Logger (Logger, logMsg)

import GHC.Unit.Module
import GHC.Unit.Home.ModInfo
import GHC.Unit.Env

#if defined(HAVE_INTERNAL_INTERPRETER)
import GHCi.Run hiding (redirectInterrupts)
import qualified GHCi.ObjLink as ObjLink
#endif

import Control.Concurrent
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Catch as MC (mask, handle, MonadThrow (..))
import Control.Monad.STM
import Data.Binary
import Data.ByteString (ByteString)
import qualified Data.ByteString.Short as SBS
import Data.IORef
import qualified GHC.Exts.Heap as Heap
import GHC.Stack.CCS (CostCentre,CostCentreStack)
import System.Directory
import System.Process
import System.Timeout (timeout)
import qualified GHC.InfoProv as InfoProv
import System.Exit

import GHC.Builtin.Modules( gHC_PRIM, gHC_PRIMOPWRAPPERS )
import GHC.Types.Name
import qualified GHC.Unit.Home.Graph as HUG

-- Standard libraries
import GHC.Exts

{- Note [Remote GHCi]
   ~~~~~~~~~~~~~~~~~~
When the flag -fexternal-interpreter is given to GHC, interpreted code
is run in a separate process called iserv, and we communicate with the
external process over a pipe using Binary-encoded messages.

Motivation
~~~~~~~~~~

When the interpreted code is running in a separate process, it can
use a different "way", e.g. profiled or dynamic.  This means

- compiling Template Haskell code with -prof does not require
  building the code without -prof first

- when GHC itself is profiled, it can interpret unprofiled code,
  and the same applies to dynamic linking.

- An unprofiled GHCi can load and run profiled code, which means it
  can use the stack-trace functionality provided by profiling without
  taking the performance hit on the compiler that profiling would
  entail.

For other reasons see remote-GHCi on the wiki.

Implementation Overview
~~~~~~~~~~~~~~~~~~~~~~~

The main pieces are:

- libraries/ghci, containing:
  - types for talking about remote values (GHCi.RemoteTypes)
  - the message protocol (GHCi.Message),
  - implementation of the messages (GHCi.Run)
  - implementation of Template Haskell (GHCi.TH)
  - a few other things needed to run interpreted code

- top-level iserv directory, containing the code for the external
  server. This is a fairly simple wrapper, most of the functionality
  is provided by modules in libraries/ghci.

- This module which provides the interface to the server used
  by the rest of GHC.

GHC works with and without -fexternal-interpreter. With the flag, all
interpreted code is run by the iserv binary. Without the flag,
interpreted code is run in the same process as GHC.

Things that do not work with -fexternal-interpreter
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

dynCompileExpr cannot work, because we have no way to run code of an
unknown type in the remote process. This API fails with an error
message if it is used with -fexternal-interpreter.

Other Notes on Remote GHCi
~~~~~~~~~~~~~~~~~~~~~~~~~~
  * This wiki page has an implementation overview:
    https://gitlab.haskell.org/ghc/ghc/wikis/commentary/compiler/external-interpreter
  * Note [External GHCi pointers] in "GHC.Runtime.Interpreter"
  * Note [Remote Template Haskell] in libraries/ghci/GHCi/TH.hs
-}


-- | Run a command in the interpreter's context.  With
-- @-fexternal-interpreter@, the command is serialized and sent to an
-- external iserv process, and the response is deserialized (hence the
-- @Binary@ constraint).  With @-fno-external-interpreter@ we execute
-- the command directly here.
interpCmd :: Binary a => Interp -> Message a -> IO a
interpCmd interp msg = case interpInstance interp of
#if defined(HAVE_INTERNAL_INTERPRETER)
  InternalInterp     -> run msg -- Just run it directly
#endif
  ExternalInterp ext -> withExtInterp ext $ \inst ->
    sendMessage inst msg

-- | Calls `interpCmd` and the continuation while masked.
--
-- It can still be interrupted before we receive a reply (`interpCmd` is
-- interruptible), but if we do receive one, then k runs.
--
-- Should be used whenever the message reply contains resources that need a
-- finalizer or other cleanup.
withInterpCmdMasked :: Binary a => Interp -> Message a -> (a -> IO b) -> IO b
withInterpCmdMasked interp msg own = mask_ $ interpCmd interp msg >>= own

interpUninterruptibleMask_ :: Interp -> IO a -> IO a
interpUninterruptibleMask_ interp act = do
  case interpInstance interp of
#if defined(HAVE_INTERNAL_INTERPRETER)
    InternalInterp     -> pure ()
#endif
    -- make sure the external interpreter process is running, so that the
    -- interpreter is spawned outside the uninterruptibleMask
    ExternalInterp ext -> withExtInterp ext $ \_ -> pure ()
  uninterruptibleMask_ act

-- | Passes the `Interp` to the continuation while setting up a
--  'PipeClosedException' handler that calls 'stopInterp'.
--
--  Will take the 'interpLoader' lock on a 'PipeClosedException'.
withInterp :: ExceptionMonad m => SafeInterp -> (Interp -> m a) -> m a
withInterp interp0@(SafeInterp interp) k = stopInterpOnPipeClosed $ k interp
  where
    stopInterpOnPipeClosed = MC.handle $ \ (e :: PipeClosedException) -> do
      mec <- liftIO $ stopInterpWhen (atomically . fmap not . isPipeOpen . interpPipe) interp0
      maybe (MC.throwM e) (liftIO . throwInterpreterTerminated . Just) mec

throwInterpreterTerminated :: Maybe ExitCode -> IO a
throwInterpreterTerminated ec = do
  throwIO $ InstallationError $ "External interpreter terminated"
          ++ case ec of Just (ExitFailure n) -> " (" ++ show n ++ ")"; _ -> ""

withExtInterp :: ExceptionMonad m => ExtInterp -> (forall d. ExtInterpInstance d -> m a) -> m a
withExtInterp ext action = case ext of
  ExtJS    i -> withJSInterp i action
  ExtWasm  i -> withWasmInterp i action
  ExtIServ i -> withIServ    i action

withExtInterpStatus :: ExtInterp -> (forall d. ExtInterpStatusVar d -> m a) -> m a
withExtInterpStatus ext action = case ext of
  ExtJS    i -> action (interpStatus i)
  ExtWasm  i -> action $ interpStatus i
  ExtIServ i -> action (interpStatus i)

-- | Grab a lock on the 'IServ' and do something with it.
-- Overloaded because this is used from TcM as well as IO.
withIServ
  :: (ExceptionMonad m)
  => IServ -> (ExtInterpInstance () -> m a) -> m a
withIServ (ExtInterpState cfg mstate) action = do
  inst <- spawnInterpMaybe cfg spawnIServ mstate
  action inst

-- | Spawn JS interpreter if it isn't already running and execute the given action
--
-- Update the interpreter state.
withJSInterp :: ExceptionMonad m => JSInterp -> (ExtInterpInstance JSInterpExtra -> m a) -> m a
withJSInterp (ExtInterpState cfg mstate) action = do
  inst <- spawnInterpMaybe cfg spawnJSInterp mstate
  action inst

withWasmInterp :: ExceptionMonad m => WasmInterp -> (ExtInterpInstance () -> m a) -> m a
withWasmInterp (ExtInterpState cfg mstate) action = do
  inst <- spawnInterpMaybe cfg spawnWasmInterp mstate
  action inst

-- | Spawn an interpreter if not already running according to the status in the
-- MVar. Update the status, free pending heap references, and return the
-- interpreter instance.
--
-- This function is generic to support both the native external interpreter and
-- the JS one.
spawnInterpMaybe :: ExceptionMonad m => cfg -> (cfg -> IO (ExtInterpInstance d)) -> ExtInterpStatusVar d -> m (ExtInterpInstance d)
spawnInterpMaybe cfg spawn mstatus = do
  inst <- liftIO $ do
    -- readMVar first, so when the interp is running we don't take lock.
    -- Removes an interruptible point for concurrent calls.
    readMVar mstatus >>= \case
      InterpStopped ec   -> throwInterpreterTerminated =<< liftIO (readIORef ec)
      InterpRunning inst -> pure inst
      InterpPending{}    -> modifyMVarMasked mstatus $ \case
        -- start the external iserv process if we haven't done so yet
        InterpPending -> do
          inst <- spawn cfg
          pure (InterpRunning inst, inst)

        InterpRunning inst -> do
          pure (InterpRunning inst, inst)
        InterpStopped ec -> throwInterpreterTerminated =<< liftIO (readIORef ec)

  -- free any ForeignRef that have been garbage collected.
  -- or any other pending RemoteResource.
  --
  -- done concurrently so we don't risk interruptions.
  void $ liftIO $ forkIO $ do
    pending_frees <- swapMVar (instPendingFrees inst) []
    -- assumes a failure means the ext. interp. is unrecoverable:
    -- sending the same refs again would risk a double free.
    unless (null pending_frees) $
       sendMessage inst (FreeRemoteResources pending_frees)

  -- run the inner action
  pure inst

withExtInterpMaybe
  :: (ExceptionMonad m)
  => ExtInterp -> (forall d. Maybe (ExtInterpInstance d) -> m a) -> m a
withExtInterpMaybe ext action = withExtInterpStatus ext $ \mstate -> do
  liftIO (readMVar mstate) >>= \case
    InterpPending {}   -> action Nothing
    InterpRunning inst -> action (Just inst)
    InterpStopped {}   -> action Nothing

-- -----------------------------------------------------------------------------
-- Wrappers around messages

-- | Execute an action of type @IO [a]@, returning 'ForeignHValue's for
-- each of the results.
evalStmt
  :: SafeInterp
  -> EvalOpts
  -> EvalExpr ForeignHValue
  -> IO (ForeignRef ThreadId)
evalStmt interp0 opts foreign_expr = withInterp interp0 $ \ interp -> do
  withExpr foreign_expr $ \expr ->
    withInterpCmdMasked interp (EvalStmt opts expr) (mkFinalizedHValue interp)
 where
  withExpr :: EvalExpr ForeignHValue -> (EvalExpr HValueRef -> IO a) -> IO a
  withExpr (EvalThis fhv) cont =
    withForeignRef fhv $ \hvref -> cont (EvalThis hvref)
  withExpr (EvalApp fl fr) cont =
    withExpr fl $ \fl' ->
    withExpr fr $ \fr' ->
    cont (EvalApp fl' fr')

resumeStmt
  :: SafeInterp
  -> EvalOpts
  -> ForeignRef ThreadId
  -- ^ The thread to resume
  -> IO ()
resumeStmt interp0 opts resume_tid = withInterp interp0 $ \interp -> do
  withForeignRef resume_tid $ \rhv -> do
    interpCmd interp (ResumeStmt opts rhv)

-- | Await the result of an action of type @IO [a]@, running on the given
-- interpreter thread, returning 'ForeignHValue's for each of the results.
waitThreadResult
  :: SafeInterp
  -> ForeignRef ThreadId
  -- ^ The thread on the interpreter on which asynchronous exceptions raised in
  -- this host thread are thrown to. Typically this should be the same as the
  -- thread whose result we're awaiting.
  -> EvalOpts
  -- ^ Use 'readAllBreaks' as: @True@ to read breakpoints on all non-isolated
  -- interpreter threads (such as those forked off by the debuggee evaluation
  -- statement); @False@ to only return the result or breakpoints in this
  -- thread specifically.
  -> ForeignRef ThreadId
  -- ^ The main isolated evaluation thread whose status is awaited
  -> IO (EvalStatus [ForeignHValue])
waitThreadResult interp0 redirect_ftid opts wait_ftid = withInterp interp0 $ \interp -> do
  status <- withForeignRef redirect_ftid $ \redirect_tid -> do
    redirectInterrupts interp redirect_tid $
      withForeignRef wait_ftid $ \wait_tid ->
        interpCmd interp (WaitThreadResult (readAllBreaks opts) wait_tid)
  handleEvalStatus interp status

-- | While we're waiting for the possibly remote interpreter thread to yield a
-- result, if the current host thread receives an asynchronous exception, we
-- re-throw it at the target thread on the possibly remote interpreter and
-- continue to wait. This allows e.g. a ^C on the host to interrupt an
-- 'evalStmt' on the external interpreter.
--
-- Akin 'GHCi.Run.redirectInterrupts', but on the ghc side.
redirectInterrupts :: Interp -> RemoteRef ThreadId -> IO a -> IO a
redirectInterrupts interp rtid wait =
  wait `catch` \(e::SomeAsyncException) -> do
    se <- toSerializableException (toException e)
    interpCmd interp (ThrowToThread rtid se)
    wait

abandonStmt :: SafeInterp -> ForeignRef ThreadId -> IO ()
abandonStmt interp0 resume_tid = withInterp interp0 $ \ interp ->
  withForeignRef resume_tid $ \rhv ->
    interpCmd interp (AbandonStmt rhv)

handleEvalStatus
  :: Interp
  -> EvalStatus [HValueRef]
  -> IO (EvalStatus [ForeignHValue])
handleEvalStatus interp status =
  case status of
    EvalBreak a b c d -> return (EvalBreak a b c d)
    EvalComplete alloc res ->
      EvalComplete alloc <$> addFinalizer res
 where
  addFinalizer (EvalException e) = return (EvalException e)
  addFinalizer (EvalSuccess rs)  =
    EvalSuccess <$> mapM (mkFinalizedHValue interp) rs

-- | Execute an action of type @IO ()@
evalIO :: SafeInterp -> ForeignHValue -> IO ()
evalIO interp0 fhv = withInterp interp0 $ \ interp ->
  liftIO $ withForeignRef fhv $ \fhv ->
    interpCmd interp (EvalIO fhv) >>= fromEvalResult

-- | Execute an action of type @IO String@
evalString :: SafeInterp -> ForeignHValue -> IO String
evalString interp0 fhv = withInterp interp0 $ \ interp ->
  liftIO $ withForeignRef fhv $ \fhv ->
    interpCmd interp (EvalString fhv) >>= fromEvalResult

-- | Execute an action of type @String -> IO String@
evalStringToIOString :: SafeInterp -> ForeignHValue -> String -> IO String
evalStringToIOString interp0 fhv str = withInterp interp0 $ \ interp ->
  liftIO $ withForeignRef fhv $ \fhv ->
    interpCmd interp (EvalStringToString fhv str) >>= fromEvalResult


-- | Allocate and store the given bytes in memory, returning a pointer
-- to the memory in the remote process.
mallocData :: Interp -> ByteString -> IO (RemotePtr ())
mallocData interp bs = interpCmd interp (MallocData bs)

mkCostCentres :: Interp -> FastString -> [(SBS.ShortByteString, SBS.ShortByteString)] -> IO [RemotePtr CostCentre]
mkCostCentres interp mod ccs = do
  rp <- modifyMVar (interpStringCache interp) $ \fs_env ->
    case lookupFsEnv fs_env mod of
      Just rp -> pure (fs_env, rp)
      Nothing -> do
        rp <- fmap head $ interpCmd interp $ MallocStrings [bytesFS mod]
        pure (extendFsEnv fs_env mod rp, rp)
  interpCmd interp $ MkCostCentres rp ccs

-- | Create a set of BCOs that may be mutually recursive.
createBCOs :: Interp -> [ResolvedBCO] -> IO [HValueRef]
createBCOs interp rbcos = do
  interpCmd interp (CreateBCOs rbcos)

addSptEntry :: Interp -> Fingerprint -> ForeignHValue -> IO ()
addSptEntry interp fpr ref =
  withForeignRef ref $ \val ->
    interpCmd interp (AddSptEntry fpr val)

removeSptEntry :: Interp -> Fingerprint -> IO ()
removeSptEntry interp fpr =
  interpCmd interp (RemoveSptEntry fpr)

addHpcModule :: Interp -> SBS.ShortByteString -> Int -> Int -> SBS.ShortByteString -> IO ()
addHpcModule interp modLabel tickNo hash tickboxes  =
  interpCmd interp (AddHpcModule modLabel tickNo hash tickboxes)

costCentreStackInfo :: SafeInterp -> RemotePtr CostCentreStack -> IO [String]
costCentreStackInfo interp0 ccs = withInterp interp0 $ \interp ->
  interpCmd interp (CostCentreStackInfo ccs)

newBreakArray :: Interp -> Int -> IO (ForeignRef BreakArray)
newBreakArray interp size =
  withInterpCmdMasked interp (NewBreakArray size) (mkFinalizedHValue interp)

storeBreakpoint :: SafeInterp -> ForeignRef BreakArray -> Int -> Int -> IO ()
storeBreakpoint interp0 ref ix cnt = withInterp interp0 $ \ interp -> do -- #19157
  withForeignRef ref $ \breakarray ->
    interpCmd interp (SetupBreakpoint breakarray ix cnt)

breakpointStatus :: SafeInterp -> ForeignRef BreakArray -> Int -> IO Bool
breakpointStatus interp0 ref ix = withInterp interp0 $ \ interp ->
  withForeignRef ref $ \breakarray ->
    interpCmd interp (BreakpointStatus breakarray ix)

getBreakpointVar :: SafeInterp -> ForeignHValue -> Int -> IO (Maybe ForeignHValue)
getBreakpointVar interp0 ref ix = withInterp interp0 $ \ interp ->
  withForeignRef ref $ \apStack ->
    withInterpCmdMasked interp (GetBreakpointVar apStack ix)
                    (mapM (mkFinalizedHValue interp))

getClosure :: SafeInterp -> ForeignHValue -> IO (Heap.GenClosure ForeignHValue)
getClosure interp0 ref = withInterp interp0 $ \ interp ->
  withForeignRef ref $ \hval ->
    withInterpCmdMasked interp (GetClosure hval) $
      mapM (mkFinalizedHValue interp)

whereFrom :: SafeInterp -> ForeignHValue -> IO (Maybe InfoProv.InfoProv)
whereFrom interp0 ref = withInterp interp0 $ \ interp ->
  withForeignRef ref $ \hval -> do
    interpCmd interp (WhereFrom hval)

-- | Send a Seq message to the iserv process to force a value      #2950
seqHValue :: SafeInterp -> UnitEnv -> Logger -> ForeignHValue -> IO (EvalResult ())
seqHValue interp0 unit_env logger ref = withInterp interp0 $ \ interp ->
  withForeignRef ref $ \hval -> do
    frtid <- withInterpCmdMasked interp (Seq hval) (mkFinalizedHValue interp)
    status <- withForeignRef frtid $ \rtid ->
      redirectInterrupts interp rtid $ do
        interpCmd interp (WaitThreadResult False rtid)
    handleSeqHValueStatus interp unit_env logger (clearEvalStatus status)

evalBreakpointToId :: EvalBreakpoint -> InternalBreakpointId
evalBreakpointToId eval_break =
  let
    mkUnitId u = fsToUnit $ mkFastStringShortByteString u
    toModule u n = mkModule (mkUnitId u) (mkModuleNameFS (mkFastStringShortByteString n))
  in
    InternalBreakpointId
      { ibi_info_mod   = toModule (eb_info_mod_unit eval_break) (eb_info_mod eval_break)
      , ibi_info_index = eb_info_index eval_break
      }

-- | Process the result of a Seq or ResumeSeq message.             #2950
handleSeqHValueStatus :: Interp -> UnitEnv -> Logger -> EvalStatus () -> IO (EvalResult ())
handleSeqHValueStatus interp unit_env logger eval_status =
  case eval_status of
    (EvalBreak _ maybe_break resume_tid _) -> do
      -- A breakpoint was hit; inform the user and tell them
      -- which breakpoint was hit.
      resume_tid_fhv <- liftIO $ mkFinalizedHValue interp resume_tid
      let put loc = logMsg logger MCOutput loc ("*** Ignoring breakpoint" <+> brackets (ppr loc))
      let nothing_case = put noSrcSpan
      case maybe_break of
        Nothing -> nothing_case
          -- Nothing case - should not occur!
          -- Reason: Setting of flags in libraries/ghci/GHCi/Run.hs:evalOptsSeq

        Just break -> do
          let ibi = evalBreakpointToId break
              hug = ue_home_unit_graph unit_env

          -- Just case: Stopped at a breakpoint, extract SrcSpan information
          -- from the breakpoint.
          mb_modbreaks <- readIModBreaksMaybe hug (ibi_info_mod ibi)
          case mb_modbreaks of
            -- Nothing case - should not occur! We should have the appropriate
            -- breakpoint information
            Nothing -> nothing_case
            Just modbreaks -> put =<< getBreakLoc (readIModModBreaks hug) ibi modbreaks

      -- resume the seq (:force) processing in the iserv process
      withForeignRef resume_tid_fhv $ \rtid -> do
        status <- redirectInterrupts interp rtid $ do
          interpCmd interp (ResumeSeq rtid)
          -- Resume the stopped thread. The stopped thread must be the main
          -- `:seq` thread, since readAllBreaks=False on @Seq@ cmd implies an
          -- EvalBreak on a :seq must be from from the seq main thread
          interpCmd interp (WaitThreadResult False rtid)
        handleSeqHValueStatus interp unit_env logger (clearEvalStatus status)
    (EvalComplete _ r) -> return r


-- -----------------------------------------------------------------------------
-- Interface to the object-code linker

initObjLinker :: Interp -> IO ()
initObjLinker interp = interpCmd interp InitLinker

lookupSymbol :: Interp -> InterpSymbol s -> IO (Maybe (RemotePtr ()))
lookupSymbol interp str = withSymbolCache interp str $
  case interpInstance interp of
#if defined(HAVE_INTERNAL_INTERPRETER)
    InternalInterp -> run (LookupSymbol (fastStringToShortByteString (interpSymbolToCLabel str)))
#endif
    ExternalInterp ext -> case ext of
      ExtIServ i -> withIServ i $ \inst -> do
          sendMessage inst (LookupSymbol (fastStringToShortByteString (interpSymbolToCLabel str)))
      ExtJS {} -> pprPanic "lookupSymbol not supported by the JS interpreter" (ppr str)
      ExtWasm i -> withWasmInterp i $ \inst -> do
          sendMessage inst (LookupSymbol (fastStringToShortByteString (interpSymbolToCLabel str)))

lookupSymbolInDLL :: Interp -> RemotePtr LoadedDLL -> InterpSymbol s -> IO (Maybe (RemotePtr ()))
lookupSymbolInDLL interp dll str = withSymbolCache interp str $
  case interpInstance interp of
#if defined(HAVE_INTERNAL_INTERPRETER)
    InternalInterp -> run (LookupSymbolInDLL dll (fastStringToShortByteString (interpSymbolToCLabel str)))
#endif
    ExternalInterp ext -> case ext of
      ExtIServ i -> withIServ i $ \inst -> do
          sendMessage inst (LookupSymbolInDLL dll (fastStringToShortByteString (interpSymbolToCLabel str)))
      ExtJS {} -> pprPanic "lookupSymbol not supported by the JS interpreter" (ppr str)
      -- wasm dyld doesn't track which symbol comes from which .so
      ExtWasm {} -> lookupSymbol interp str

interpSymbolToCLabel :: forall s . InterpSymbol s -> FastString
interpSymbolToCLabel s = eliminateInterpSymbol s interpretedInterpSymbol $ \is ->
  let
    n = interpSymbolName is
    suffix = interpSymbolSuffix is

    encodeZ = fastZStringToByteString . zEncodeFS
    (Module pkgKey modName) = assert (isExternalName n) $ case nameModule n of
        -- Primops are exported from GHC.Prim, their HValues live in GHC.PrimopWrappers
        -- See Note [Primop wrappers] in GHC.Builtin.PrimOps.
        mod | mod == gHC_PRIM -> gHC_PRIMOPWRAPPERS
        mod -> mod
    packagePart = encodeZ (unitFS pkgKey)
    modulePart  = encodeZ (moduleNameFS modName)
    occPart     = encodeZ $ occNameMangledFS (nameOccName n)

    label = mconcat $
        [ packagePart `mappend` "_" | pkgKey /= mainUnit ]
        ++
        [modulePart
        , "_"
        , occPart
        , "_"
        , fromString suffix
        ]
  in mkFastStringByteString label

lookupClosure :: Interp -> InterpSymbol s -> IO (Maybe ForeignHValue)
lookupClosure interp str =
  withInterpCmdMasked interp
    (LookupClosure (fastStringToShortByteString (interpSymbolToCLabel str)))
    (mapM (mkFinalizedHValue interp))

-- | 'withSymbolCache' tries to find a symbol in the 'interpLookupSymbolCache'
-- which maps symbols to the address where they are loaded.
-- When there's a cache hit we simply return the cached address, when there is
-- a miss we run the action which determines the symbol's address and populate
-- the cache with the answer.
withSymbolCache :: Interp
                -> InterpSymbol s
                -- ^ The symbol we are looking up in the cache
                -> IO (Maybe (RemotePtr ()))
                -- ^ An action which determines the address of the symbol we
                -- are looking up in the cache, which is run if there is a
                -- cache miss. The result will be cached.
                -> IO (Maybe (RemotePtr ()))
withSymbolCache interp str determine_addr = do

  -- Profiling of GHCi showed a lot of time and allocation spent
  -- making cross-process LookupSymbol calls, so I added a GHC-side
  -- cache which sped things up quite a lot. We have to be careful
  -- to purge this cache when unloading code though.
  --
  -- The analysis in #23415 further showed this cache should also benefit the
  -- internal interpreter's loading times, and needn't be used by the external
  -- interpreter only.
  cached_val <- lookupInterpSymbolCache str (interpSymbolCache interp)
  case cached_val of
    Just {} -> return cached_val
    Nothing -> do
      maddr <- determine_addr
      case maddr of
        Nothing -> return Nothing
        Just p -> do
          updateInterpSymbolCache str (interpSymbolCache interp) p
          return maddr

purgeLookupSymbolCache :: Interp -> IO ()
purgeLookupSymbolCache interp = purgeInterpSymbolCache (interpSymbolCache interp)

-- | 'loadDLLs' loads dynamic libraries using the OS's native linker
-- (i.e. dlopen() on Unix, LoadLibrary() on Windows).  It takes either
-- absolute pathnames to the files, or relative filenames
-- (e.g. "libfoo.so" or "foo.dll").  In the latter case, 'loadDLLs'
-- searches the standard locations for the appropriate libraries.
loadDLLs :: Interp -> [String] -> IO (Either String [RemotePtr LoadedDLL])
loadDLLs interp strs = interpCmd interp (LoadDLLs strs)

loadArchive :: Interp -> String -> IO ()
loadArchive interp path = do
  path' <- canonicalizePath path -- Note [loadObj and relative paths]
  interpCmd interp (LoadArchive path')

loadObj :: Interp -> String -> IO ()
loadObj interp path = do
  path' <- canonicalizePath path -- Note [loadObj and relative paths]
  interpCmd interp (LoadObj path')

unloadObj :: Interp -> String -> IO ()
unloadObj interp path = do
  path' <- canonicalizePath path -- Note [loadObj and relative paths]
  interpCmd interp (UnloadObj path')

{- Note [Unloading vs purging objects]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
There are two ways to drop objects:

- unloadObj removes the object's symbols and eventually the RTS may decide to free its memory.
- purgeObj removes the symbols and never frees the memory.

purgeObj is enough for correctness, but leaks memory. unloadObj can be finnicky on certain
platforms and/or may not be implemented correctly.

We use the unload strategy given by -funload-strategy.
The strategy we use by default depends on platform calculus, given the
bugs that apply to each platform. We try to unload where we don't know of
any bugs affecting correctness:

- Linux: mostly unload on the common platforms.
  - i386/x86_64: unload
  - AArch64: We unload, but perhaps we should purge instead because of #24170.
  - 32-bit ARM: purge. Unloading is broken (#21991).
  - Other architectures: unload
- FreeBSD: purge. Unloading is not implemented (#25491).
- Darwin: purge. The process crashes at exit if an unloaded object
  had C finalizers (#27616).
- Windows: purge. Unloading code that is still in use is fragile
  (#20852).
- Purge as a fallback for everything else

With a dynamic interpreter we never purge, or unload:
Dynamic objects are linked into temporary shared libraries, and if a library is
reloaded, then it shadows over the old one.
-}

-- | Purge an object's symbols.
-- See Note [Unloading vs purging objects]
purgeObj :: Interp -> String -> IO ()
purgeObj interp path = do
  path' <- canonicalizePath path -- Note [loadObj and relative paths]
  case interpInstance interp of
#if defined(HAVE_INTERNAL_INTERPRETER)
    InternalInterp -> ObjLink.purgeObj path'
#endif
    ExternalInterp {} -> interpCmd interp (PurgeObj path')

-- Note [loadObj and relative paths]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- the iserv process might have a different current directory from the
-- GHC process, so we must make paths absolute before sending them
-- over.

addLibrarySearchPath :: Interp -> String -> IO (RemotePtr ())
addLibrarySearchPath interp str =
  interpCmd interp (AddLibrarySearchPath str)

removeLibrarySearchPath :: Interp -> RemotePtr () -> IO Bool
removeLibrarySearchPath interp p =
  interpCmd interp (RemoveLibrarySearchPath p)

resolveObjs :: Interp -> IO SuccessFlag
resolveObjs interp = successIf <$> interpCmd interp ResolveObjs

findSystemLibrary :: Interp -> String -> IO (Maybe String)
findSystemLibrary interp str = interpCmd interp (FindSystemLibrary str)

-- -----------------------------------------------------------------------------
-- IServ specific calls and messages

-- | Spawn an external interpreter
spawnIServ :: IServConfig -> IO (ExtInterpInstance ())
spawnIServ conf = do
  iservConfTrace conf
  let createProc = fromMaybe (\cp -> do { (_,_,_,ph) <- createProcess cp
                                        ; return ph })
                             (iservConfHook conf)
  (ph, rh, wh) <- runWithPipes createProc (iservConfProgram conf)
                                          []
                                          (iservConfOpts    conf)
  interpPipe <- mkPipeFromHandles rh wh
  let process = InterpProcess
                  { interpHandle = ph
                  , interpPipe
                  }

  pending_frees <- newMVar []
  let inst = ExtInterpInstance
        { instProcess           = process
        , instPendingFrees      = pending_frees
        , instExtra             = ()
        }
  pure inst

-- | Stop the interpreter
stopInterp :: SafeInterp -> IO (Maybe ExitCode)
stopInterp = stopInterpWhen (const $ pure True)

-- | Stop the interpreter if predicate returns 'True'.
stopInterpWhen :: (InterpProcess -> IO Bool) -> SafeInterp -> IO (Maybe ExitCode)
stopInterpWhen shouldStop (SafeInterp interp) = case interpInstance interp of
#if defined(HAVE_INTERNAL_INTERPRETER)
    InternalInterp -> pure Nothing
#endif
    ExternalInterp ext -> (either throwIO pure =<<) $ withExtInterpStatus ext $ \mstate -> MC.mask $ \restore -> do
      -- takes interpLoader lock before ExternalInterp lock to avoid deadlocks.
      -- commits emptied values before 'gracefulShutdown' so we don't hold locks
      -- more than necessary.
      mi <- modifyMVar (loader_state (interpLoader interp)) $ \l_st -> do
       modifyMVar mstate $ \state -> do
        case state of
          InterpStopped{}  -> pure (state, (l_st, Nothing)) -- already stopped
          InterpPending    -> newIORef Nothing >>= \ec -> pure (InterpStopped ec, (l_st, Nothing))
          InterpRunning i  -> shouldStop (instProcess i) >>= \case
            False -> pure (state, (l_st, Nothing))
            True  -> do
              purgeInterpSymbolCache (interpSymbolCache interp)
              modifyMVar_ (interpStringCache interp) (const $ pure emptyFsEnv)
              ec <- newIORef Nothing
              pure (InterpStopped ec,(Nothing,Just (i,ec)))
      case mi of
        Nothing -> pure $ Right Nothing
        Just (i,ecRef) -> getProcessExitCode (interpHandle (instProcess i)) >>= \case
          Just exitCode -> do
            writeExitCode ecRef (Just exitCode)
            closePipe (interpPipe (instProcess i))
            pure (Right $ Just exitCode)
          Nothing       -> gracefulShutdown i ecRef restore

  where
    writeExitCode _ref Nothing = pure ()
    writeExitCode ref (Just ec) = atomicWriteIORef ref (Just ec)
    gracefulShutdown :: ExtInterpInstance c -> IORef (Maybe ExitCode) -> (forall a. IO a -> IO a) -> IO (Either SomeException (Maybe ExitCode))
    gracefulShutdown i ecRef restore = do
      x <- try (liftM2 (>>) (timeLimited restore (sendMessage i Shutdown)) (timeLimited restore (closePipe (interpPipe (instProcess i)))))
      let ph = interpHandle (instProcess i)
      e <- case x of
        -- happy path: ext. interp. should be shutting down of its own accord.
        Right (Just ()) -> pure Nothing
        -- timeout: ext. interp. couldn't handle Shutdown in time.
        Right Nothing   -> do
          terminateProcess ph
          pure Nothing
        -- something went wrong, probably Pipe already closed.
        Left e -> do
          terminateProcess ph
          returnUnexpectedException e
      mexitCode <- timeLimited restore $ waitForProcess ph
      writeExitCode ecRef mexitCode
      pure $ maybe (Right mexitCode) Left e
    timeLimited restore m = timeout 1_000_000 (restore m)
    returnUnexpectedException e
      | Just (_ :: PipeClosedException) <- fromException e = return Nothing
      | Just (_ :: IOException) <- fromException e = return Nothing
      | otherwise = pure (Just e)

-- -----------------------------------------------------------------------------
{- Note [External GHCi pointers]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We have the following ways to reference things in GHCi:

HValue
------

HValue is a direct reference to a value in the local heap.  Obviously
we cannot use this to refer to things in the external process.


RemoteRef
---------

RemoteRef is a StablePtr to a heap-resident value.  When -fexternal-interpreter
or the JS interpreter is used, this value resides in the external process's
heap. RemoteRefs are mostly used to send pointers in messages between GHC and
iserv.

A RemoteRef must be explicitly freed when no longer required, using
freeHValueRefs, or by attaching a finalizer with mkForeignHValue.

To get from a RemoteRef to an HValue you can use 'wormholeRef', which
fails with an error message if -fexternal-interpreter is in use.

ForeignRef
----------

A ForeignRef is a RemoteRef with a finalizer that will free the
'RemoteRef' when it is garbage collected.  We mostly use ForeignHValue
on the GHC side.

The finalizer adds the RemoteRef to the iservPendingFrees list in the
IServ record.  The next call to interpCmd will free any RemoteRefs in
the list.  It was done this way rather than calling interpCmd directly,
because I didn't want to have arbitrary threads calling interpCmd.  In
principle it would probably be ok, but it seems less hairy this way.
-}

-- | Creates a 'ForeignRef' that will automatically release the
-- 'RemoteRef' when it is no longer referenced.
mkFinalizedHValue :: HasInterpInstance i => i -> RemoteRef a -> IO (ForeignRef a)
mkFinalizedHValue interp rref = do
  case interpInstance interp of
#if defined(HAVE_INTERNAL_INTERPRETER)
    InternalInterp     -> mkForeignRef rref (freeRemoteRef rref)
#endif
    ExternalInterp ext -> withExtInterpMaybe ext $ \case
      Nothing   -> mkForeignRef rref (pure ()) -- nothing to do, interpreter already stopped
      Just inst -> mkForeignRef rref (freeReallyRemoteRef inst rref)

freeReallyRemoteRef :: ExtInterpInstance d -> RemoteRef a -> IO ()
freeReallyRemoteRef inst rref =
  -- add to the list of HValues to free
  modifyMVar_ (instPendingFrees inst) (\xs -> pure (RemoteHValueRef (castRemoteRef rref) : xs))


freeHValueRefs :: Interp -> [HValueRef] -> IO ()
freeHValueRefs _ [] = return ()
freeHValueRefs interp refs = interpCmd interp (FreeHValueRefs refs)

-- | Convert a 'ForeignRef' to the value it references directly.  This
-- only works when the interpreter is running in the same process as
-- the compiler, so it fails when @-fexternal-interpreter@ is on.
wormhole :: SafeInterp -> ForeignRef a -> IO a
wormhole interp r = wormholeRef interp (unsafeForeignRefToRemoteRef r)

-- | Convert an 'RemoteRef' to the value it references directly.  This
-- only works when the interpreter is running in the same process as
-- the compiler, so it fails when @-fexternal-interpreter@ is on.
wormholeRef :: SafeInterp -> RemoteRef a -> IO a
wormholeRef interp _r = case interpInstance interp of
#if defined(HAVE_INTERNAL_INTERPRETER)
  InternalInterp -> localRef _r
#endif
  ExternalInterp {}
    -> throwIO (InstallationError "this operation requires -fno-external-interpreter")

--------------------------------------------------------------------------------
-- * Finding breakpoint information
--------------------------------------------------------------------------------

-- | Get the breakpoint information from the ByteCode object associated to this
-- 'HomeModInfo'.
getModBreaks :: HomeModInfo -> Maybe InternalModBreaks
getModBreaks hmi
  | Just linkable <- homeModInfoByteCode hmi,
    -- The linkable may have 'DotO's as well; only consider BCOs. See #20570.
    [cbc] <- linkableBCOs linkable
  = bc_breaks cbc
  | otherwise
  = Nothing -- probably object code

-- | Read the 'InternalModBreaks' of the given home 'Module' (via
-- 'InternalBreakpointId') from the 'HomeUnitGraph'.
readIModBreaks :: HomeUnitGraph -> InternalBreakpointId -> IO InternalModBreaks
readIModBreaks hug ibi = expectJust <$> readIModBreaksMaybe hug (ibi_info_mod ibi)

-- | Read the 'InternalModBreaks' of the given home 'Module' from the 'HomeUnitGraph'.
readIModBreaksMaybe :: HomeUnitGraph -> Module -> IO (Maybe InternalModBreaks)
readIModBreaksMaybe hug mod = getModBreaks . expectJust <$> HUG.lookupHugByModule mod hug

-- | Read the 'ModBreaks' from the given module's 'InternalModBreaks'
readIModModBreaks :: HUG.HomeUnitGraph -> Module -> IO ModBreaks
readIModModBreaks hug mod = imodBreaks_modBreaks . expectJust <$> readIModBreaksMaybe hug mod

-- -----------------------------------------------------------------------------
-- Misc utils

fromEvalResult :: EvalResult a -> IO a
fromEvalResult (EvalException e) = throwIO (fromSerializableException e)
fromEvalResult (EvalSuccess a) = return a

clearEvalStatus :: EvalStatus a -> EvalStatus ()
clearEvalStatus = \case
  EvalComplete w (EvalException se) -> EvalComplete w (EvalException se)
  EvalComplete w (EvalSuccess _)    -> EvalComplete w (EvalSuccess ())
  EvalBreak ap mb rt rccs           -> EvalBreak ap mb rt rccs
