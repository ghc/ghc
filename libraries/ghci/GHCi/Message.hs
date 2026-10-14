{-# LANGUAGE RecursiveDo, GADTs, DeriveGeneric, StandaloneDeriving, ScopedTypeVariables,
    GeneralizedNewtypeDeriving, ExistentialQuantification, RecordWildCards, CPP,
    NamedFieldPuns, LambdaCase, TypeAbstractions, TypeApplications, PatternSynonyms,
    LinearTypes, RankNTypes, UnboxedTuples, BlockArguments, TupleSections, MagicHash #-}
{-# OPTIONS_GHC -fno-warn-name-shadowing -fno-warn-orphans #-}

-- |
-- Remote GHCi message types and serialization.
--
-- For details on Remote GHCi, see Note [Remote GHCi] in
-- compiler/GHC/Runtime/Interpreter.hs.
--
module GHCi.Message
  ( Message(..), Msg(..)
  , ConInfoTable(..)
  , THMessage(..), THMsg(..)
  , QResult(..)
  , EvalStatus(..,EvalBreak), EvalResult(..), EvalOpts(..), EvalExpr(..)
  , EvalBreak(..), EvalBreakpoint (..)
  , SerializableException(..)
  , toSerializableException, fromSerializableException
  , THResult(..), THResultType(..)
  , QState(..)
  , getMessage, putMessage, getTHMessage, putTHMessage

  , Pipe(..), mkPipeFromHandles, mkPipeFromContinuations, closePipe
  , remoteCall, remoteTHCall
  , handleRemoteCall, handleRemoteTHCall
  , RemoteProcessException(..), PipeClosedException(..)

  , InboxId(..)
  , newMailbox
  , closeMailbox

  , BreakModule
  , BreakUnitId
  , LoadedDLL

  -- * Low-level interface for async bidirectional RPC
  , remoteAsyncReq
  , handleAsyncReq
  -- ** Consume `reply` exactly once
  , WriteReply -- abstract
  , writeReply
  -- ** Async matching internals
  , AsyncManager(..), CorrelationId
  , IddMsg(..), newAsyncManager
  ) where

import Prelude -- See note [Why do we import Prelude here?]
import GHCi.RemoteTypes
import GHCi.FFI
import GHCi.TH.Binary () -- For Binary instances
import GHCi.BreakArray
import GHCi.ResolvedBCO

import GHC.LanguageExtensions
import GHC.InfoProv
#if MIN_VERSION_ghc_internal(9,1500,0)
import qualified GHC.Exts.Heap as Heap
#else
import qualified GHC.Exts.Heap as Heap
#endif
import GHC.ForeignSrcLang
import GHC.Fingerprint
import GHC.Conc (pseq, par)
import GHC.IO (IO(..))
import Control.Concurrent
import Control.DeepSeq
import Control.Exception
#if MIN_VERSION_base(4,20,0)
import Control.Exception.Context
#endif
import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.ByteString.Short as BS
import Data.Dynamic
import Data.Typeable (TypeRep)
import Data.IORef
import Data.Map (Map)
import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import Foreign
import GHC.Generics
import GHC.Stack.CCS
import qualified GHC.Boot.TH.Syntax        as TH
import qualified GHC.Boot.TH.Monad         as TH
import System.Exit
import System.IO
import Control.Monad
import Control.Concurrent.STM
import Data.Bifunctor
import GHC.Base (State#)
import GHC.Exts (RealWorld)

-- -----------------------------------------------------------------------------
-- The RPC protocol between GHC and the interactive server

-- | A @Message a@ is a message that returns a value of type @a@.
-- These are requests sent from GHC to the server.
data Message a where
  -- | Exit the iserv process
  Shutdown :: Message ()
  RtsRevertCAFs :: Message ()

  -- RTS Linker -------------------------------------------

  -- These all invoke the corresponding functions in the RTS Linker API.
  InitLinker :: Message ()
  LookupSymbol :: !BS.ShortByteString -> Message (Maybe (RemotePtr ()))
  LookupSymbolInDLL :: !(RemotePtr LoadedDLL) -> !BS.ShortByteString -> Message (Maybe (RemotePtr ()))
  LookupClosure :: !BS.ShortByteString -> Message (Maybe HValueRef)
  LoadDLLs :: [String] -> Message (Either String [RemotePtr LoadedDLL])
  LoadArchive :: String -> Message () -- error?
  LoadObj :: String -> Message () -- error?
  UnloadObj :: String -> Message () -- error?
  -- | See Note [Unloading vs purging objects] in GHC.Runtime.Interpreter
  PurgeObj :: String -> Message ()
  AddLibrarySearchPath :: String -> Message (RemotePtr ())
  RemoveLibrarySearchPath :: RemotePtr () -> Message Bool
  ResolveObjs :: Message Bool
  FindSystemLibrary :: String -> Message (Maybe String)

  -- Interpreter -------------------------------------------

  -- | Create a set of BCO objects, and return HValueRefs to them
  -- See @createBCOs@ in compiler/GHC/Runtime/Interpreter.hs.
  -- NB: this has a custom Binary behavior,
  -- see Note [Parallelize CreateBCOs serialization]
  CreateBCOs :: [ResolvedBCO] -> Message [HValueRef]

  -- | Release 'HValueRef's
  FreeHValueRefs :: [HValueRef] -> Message ()

  -- | Add entries to the Static Pointer Table
  AddSptEntry :: Fingerprint -> HValueRef -> Message ()
  RemoveSptEntry :: Fingerprint -> Message ()
  -- | Add module to hpc
  AddHpcModule :: BS.ShortByteString -> Int -> Int -> BS.ShortByteString -> Message ()

  -- | Malloc some data and return a 'RemotePtr' to it
  MallocData :: ByteString -> Message (RemotePtr ())
  MallocStrings :: [ByteString] -> Message [RemotePtr ()]

  -- | Calls 'GHCi.FFI.prepareForeignCall'
  PrepFFI :: [FFIType] -> FFIType -> Message (RemotePtr C_ffi_cif)

  -- | Free data previously created by 'PrepFFI'
  FreeFFI :: RemotePtr C_ffi_cif -> Message ()

  -- | Create an info table for a constructor
  MkConInfoTable
   :: !ConInfoTable
   -> Message (RemotePtr Heap.StgInfoTable)

  -- | Evaluate a statement
  EvalStmt
    :: EvalOpts
    -> EvalExpr HValueRef {- IO [a] -}
    -> Message (EvalStatus [HValueRef]) {- [a] -}

  -- | Resume evaluation of a statement after a breakpoint
  ResumeStmt
   :: EvalOpts
   -> RemoteRef ThreadId
   -> Message (EvalStatus [HValueRef])

  -- | Abandon evaluation of a statement after a breakpoint
  AbandonStmt
   :: RemoteRef ThreadId
   -> Message ()

  -- | Evaluate something of type @IO String@
  EvalString
    :: HValueRef {- IO String -}
    -> Message (EvalResult String)

  -- | Evaluate something of type @String -> IO String@
  EvalStringToString
    :: HValueRef {- String -> IO String -}
    -> String
    -> Message (EvalResult String)

  -- | Evaluate something of type @IO ()@
  EvalIO
   :: HValueRef {- IO a -}
   -> Message (EvalResult ())

  -- | Create a set of CostCentres with the same module name
  MkCostCentres
   :: !(RemotePtr ())                             -- ModuleName
   -> ![(BS.ShortByteString, BS.ShortByteString)] -- (name, SrcSpan)
   -> Message [RemotePtr CostCentre]

  -- | Show a 'CostCentreStack' as a @[String]@
  CostCentreStackInfo
   :: RemotePtr CostCentreStack
   -> Message [String]

  -- | Create a new array of breakpoint flags
  NewBreakArray
   :: Int                               -- size
   -> Message (RemoteRef BreakArray)

  -- | Set how many times a breakpoint should be ignored
  --   also used for enable/disable
  SetupBreakpoint
   :: RemoteRef BreakArray
   -> Int                           -- breakpoint index
   -> Int                           -- ignore count to be stored in the BreakArray
                                    -- -1 disable; 0 enable; >= 1 enable, ignore count.
   -> Message ()

  -- | Query the status of a breakpoint (True <=> enabled)
  BreakpointStatus
   :: RemoteRef BreakArray
   -> Int                               -- index
   -> Message Bool                      -- True <=> enabled

  -- | Get a reference to a free variable at a breakpoint
  GetBreakpointVar
   :: HValueRef                         -- the AP_STACK from EvalBreak
   -> Int
   -> Message (Maybe HValueRef)

  -- Template Haskell -------------------------------------------
  -- For more details on how TH works with Remote GHCi, see
  -- Note [Remote Template Haskell] in libraries/ghci/GHCi/TH.hs.

  -- | Start a new TH module, return a state token that should be
  StartTH :: Message (RemoteRef (IORef QState))

  -- | Evaluate a TH computation.
  --
  -- Returns a ByteString, because we have to force the result
  -- before returning it to ensure there are no errors lurking
  -- in it.  The TH types don't have NFData instances, and even if
  -- they did, we have to serialize the value anyway, so we might
  -- as well serialize it to force it.
  RunTH
   :: InboxId -- ^ announce mailbox for related 'remoteTHCall's
   -> RemoteRef (IORef QState)
   -> HValueRef {- e.g. TH.Q TH.Exp -}
   -> THResultType
   -> Maybe TH.Loc
   -> Message (QResult ByteString)

  -- | Run the given mod finalizers.
  RunModFinalizers :: InboxId -- ^ announce mailbox for related 'remoteTHCall's
                   -> RemoteRef (IORef QState)
                   -> [RemoteRef (TH.Q ())]
                   -> Message (QResult ())

  -- | Remote interface to GHC.Internal.Heap.getClosureData. This is used by
  -- the GHCi debugger to inspect values in the heap for :print and
  -- type reconstruction.
  GetClosure
    :: HValueRef
    -> Message (Heap.GenClosure HValueRef)

  -- | Remote interface to GHC.InfoProv.whereFrom. This is used by
  -- the GHCi debugger to inspect the provenance of thunks for :print.
  WhereFrom
    :: HValueRef
    -> Message (Maybe InfoProv)

  -- | Evaluate something. This is used to support :force in GHCi.
  Seq
    :: HValueRef
    -> Message (EvalStatus [HValueRef])

  -- | Resume forcing a free variable in a breakpoint (#2950)
  ResumeSeq
    :: RemoteRef ThreadId
    -> Message (EvalStatus [HValueRef])

  -- | User-defined request encoded as a tag/payload pair.  This is left
  -- uninterpreted by GHC and is meant for GHC API applications to be able to supply
  -- their own interpreter which understands additional commands.
  CustomMessage :: Word8 -> ByteString -> Message ByteString

deriving instance Show (Message a)

-- | Used to dynamically create a data constructor's info table at
-- run-time.
data ConInfoTable = ConInfoTable {
  conItblTablesNextToCode :: !Bool, -- ^ TABLES_NEXT_TO_CODE
  conItblPtrs :: !Int,              -- ^ ptr words
  conItblNPtrs :: !Int,             -- ^ non-ptr words
  conItblConTag :: !Int,            -- ^ constr tag
  conItblPtrTag :: !Int,            -- ^ pointer tag
  conItblDescr :: !ByteString       -- ^ constructor desccription
}
  deriving (Generic, Show)

instance Binary ConInfoTable

instance NFData ConInfoTable

-- | Template Haskell return values
data QResult a
  = QDone a
    -- ^ RunTH finished successfully; return value follows
  | QException String
    -- ^ RunTH threw an exception
  | QFail String
    -- ^ RunTH called 'fail'
  deriving (Generic, Show)

instance Binary a => Binary (QResult a)


-- | Messages sent back to GHC from GHCi.TH, to implement the methods
-- of 'Quasi'.  For an overview of how TH works with Remote GHCi, see
-- Note [Remote Template Haskell] in GHCi.TH.
data THMessage a where
  NewName :: String -> THMessage (THResult TH.Name)
  Report :: Bool -> String -> THMessage (THResult ())
  LookupName :: Bool -> String -> THMessage (THResult (Maybe TH.Name))
  Reify :: TH.Name -> THMessage (THResult TH.Info)
  ReifyFixity :: TH.Name -> THMessage (THResult (Maybe TH.Fixity))
  ReifyType :: TH.Name -> THMessage (THResult TH.Type)
  ReifyInstances :: TH.Name -> [TH.Type] -> THMessage (THResult [TH.Dec])
  ReifyRoles :: TH.Name -> THMessage (THResult [TH.Role])
  ReifyAnnotations :: TH.AnnLookup -> TypeRep
    -> THMessage (THResult [BS.ShortByteString])
  ReifyModule :: TH.Module -> THMessage (THResult TH.ModuleInfo)
  ReifyConStrictness :: TH.Name -> THMessage (THResult [TH.DecidedStrictness])

  GetPackageRoot :: THMessage (THResult FilePath)
  AddDependentFile :: FilePath -> THMessage (THResult ())
  AddDependentDirectory :: FilePath -> THMessage (THResult ())
  AddTempFile :: String -> THMessage (THResult FilePath)
  AddModFinalizer :: RemoteRef (TH.Q ()) -> THMessage (THResult ())
  AddCorePlugin :: String -> THMessage (THResult ())
  AddTopDecls :: [TH.Dec] -> THMessage (THResult ())
  AddForeignFilePath :: ForeignSrcLang -> FilePath -> THMessage (THResult ())
  IsExtEnabled :: Extension -> THMessage (THResult Bool)
  ExtsEnabled :: THMessage (THResult [Extension])
  PutDoc :: TH.DocLoc -> String -> THMessage (THResult ())
  GetDoc :: TH.DocLoc -> THMessage (THResult (Maybe String))

  StartRecover :: THMessage ()
  EndRecover :: Bool -> THMessage ()
  FailIfErrs :: THMessage (THResult ())

  -- | Indicates that this RunTH is finished, and the next message
  -- will be the result of RunTH (a QResult).
  RunTHDone :: THMessage ()

deriving instance Show (THMessage a)

data THMsg = forall a . (Binary a, Show a) => THMsg (THMessage a)

getTHMessage :: Get THMsg
getTHMessage = do
  b <- getWord8
  case b of
    0  -> THMsg <$> NewName <$> get
    1  -> THMsg <$> (Report <$> get <*> get)
    2  -> THMsg <$> (LookupName <$> get <*> get)
    3  -> THMsg <$> Reify <$> get
    4  -> THMsg <$> ReifyFixity <$> get
    5  -> THMsg <$> (ReifyInstances <$> get <*> get)
    6  -> THMsg <$> ReifyRoles <$> get
    7  -> THMsg <$> (ReifyAnnotations <$> get <*> get)
    8  -> THMsg <$> ReifyModule <$> get
    9  -> THMsg <$> ReifyConStrictness <$> get
    10 -> THMsg <$> AddDependentFile <$> get
    11 -> THMsg <$> AddTempFile <$> get
    12 -> THMsg <$> AddTopDecls <$> get
    13 -> THMsg <$> (IsExtEnabled <$> get)
    14 -> THMsg <$> return ExtsEnabled
    15 -> THMsg <$> return StartRecover
    16 -> THMsg <$> EndRecover <$> get
    17 -> THMsg <$> return FailIfErrs
    18 -> return (THMsg RunTHDone)
    19 -> THMsg <$> AddModFinalizer <$> get
    20 -> THMsg <$> (AddForeignFilePath <$> get <*> get)
    21 -> THMsg <$> AddCorePlugin <$> get
    22 -> THMsg <$> ReifyType <$> get
    23 -> THMsg <$> (PutDoc <$> get <*> get)
    24 -> THMsg <$> GetDoc <$> get
    25 -> THMsg <$> return GetPackageRoot
    26 -> THMsg <$> AddDependentDirectory <$> get
    n -> error ("getTHMessage: unknown message " ++ show n)

putTHMessage :: THMessage a -> Put
putTHMessage m = case m of
  NewName a                   -> putWord8 0  >> put a
  Report a b                  -> putWord8 1  >> put a >> put b
  LookupName a b              -> putWord8 2  >> put a >> put b
  Reify a                     -> putWord8 3  >> put a
  ReifyFixity a               -> putWord8 4  >> put a
  ReifyInstances a b          -> putWord8 5  >> put a >> put b
  ReifyRoles a                -> putWord8 6  >> put a
  ReifyAnnotations a b        -> putWord8 7  >> put a >> put b
  ReifyModule a               -> putWord8 8  >> put a
  ReifyConStrictness a        -> putWord8 9  >> put a
  AddDependentFile a          -> putWord8 10 >> put a
  AddTempFile a               -> putWord8 11 >> put a
  AddTopDecls a               -> putWord8 12 >> put a
  IsExtEnabled a              -> putWord8 13 >> put a
  ExtsEnabled                 -> putWord8 14
  StartRecover                -> putWord8 15
  EndRecover a                -> putWord8 16 >> put a
  FailIfErrs                  -> putWord8 17
  RunTHDone                   -> putWord8 18
  AddModFinalizer a           -> putWord8 19 >> put a
  AddForeignFilePath lang a   -> putWord8 20 >> put lang >> put a
  AddCorePlugin a             -> putWord8 21 >> put a
  ReifyType a                 -> putWord8 22 >> put a
  PutDoc l s                  -> putWord8 23 >> put l >> put s
  GetDoc l                    -> putWord8 24 >> put l
  GetPackageRoot              -> putWord8 25
  AddDependentDirectory a     -> putWord8 26 >> put a

data EvalOpts = EvalOpts
  { useSandboxThread :: Bool
  , singleStep :: Bool
  , stepOut :: Bool
  , breakOnException :: Bool
  , breakOnError :: Bool
  , readAllBreaks :: Bool
    -- ^ Whether we should return an EvalBreak result if a thread other than
    -- the main evaluation thread hits a breakpoint, or @False@ if we should
    -- only return from the evaluation if the main thread breaks or yields a
    -- result.
  }
  deriving (Generic, Show)

instance Binary EvalOpts

-- | We can pass simple expressions to EvalStmt, consisting of values
-- and application.  This allows us to wrap the statement to be
-- executed in another function, which is used by GHCi to implement
-- :set args and :set prog.  It might be worthwhile to extend this
-- little language in the future.
data EvalExpr a
  = EvalThis a
  | EvalApp (EvalExpr a) (EvalExpr a)
  deriving (Generic, Show)

instance Binary a => Binary (EvalExpr a)

data EvalStatus a
  = EvalComplete Word64 (EvalResult a)
  | EvalPaused EvalBreak
  deriving (Generic, Show)

pattern EvalBreak :: HValueRef -> (Maybe EvalBreakpoint) -> (RemoteRef ThreadId) -> (RemotePtr CostCentreStack) -> EvalStatus a
pattern EvalBreak a b c d = EvalPaused (EvalBreak_ a b c d)
{-# COMPLETE EvalComplete, EvalBreak #-}

data EvalBreak
  = EvalBreak_
       HValueRef{- AP_STACK -}
       (Maybe EvalBreakpoint)
       (RemoteRef ThreadId)
       (RemotePtr CostCentreStack) -- Cost centre stack
  deriving (Generic, Show)

instance Binary EvalBreak
instance Binary a => Binary (EvalStatus a)

data EvalBreakpoint = EvalBreakpoint
  { eb_info_mod      :: !BS.ShortByteString -- ^ Breakpoint info module
  , eb_info_mod_unit :: BS.ShortByteString -- ^ Breakpoint tick module unit id
  , eb_info_index    :: Int    -- ^ Breakpoint info index
  }
  deriving (Generic, Show)

instance Binary EvalBreakpoint

data EvalResult a
  = EvalException SerializableException
  | EvalSuccess a
  deriving (Generic, Show)

instance Binary a => Binary (EvalResult a)

-- | A dummy type that tags the pointer to a breakpoint's @ModuleName@, because
-- that type isn't available here.
data BreakModule

-- | A dummy type that tags the pointer to a breakpoint's @UnitId@, because
-- that type isn't available here.
data BreakUnitId

-- | A dummy type that tags pointers returned by 'LoadDLLs'.
data LoadedDLL

-- SomeException can't be serialized because it contains dynamic
-- types.  However, we do very limited things with the exceptions that
-- are thrown by interpreted computations:
--
-- * We print them, e.g. "*** Exception: <something>"
-- * UserInterrupt has a special meaning
-- * In ghc -e, exitWith should exit with the appropriate exit code
--
-- So all we need to do is distinguish UserInterrupt and ExitCode, and
-- all other exceptions can be represented by their 'show' string.
--
data SerializableException
  = EUserInterrupt
  | EExitCode ExitCode
  | EOtherException String
  deriving (Generic, Show)

toSerializableException :: SomeException -> SerializableException
toSerializableException ex
  | Just UserInterrupt <- fromException ex  = EUserInterrupt
  | Just (ec::ExitCode) <- fromException ex = (EExitCode ec)
  | otherwise = EOtherException $
#if MIN_VERSION_base(4,20,0)
      -- Exception plus backtrace as seen in `displayExceptionWithInfo`
      case displayExceptionContext (someExceptionContext ex) of
        "" -> displayException (ex :: SomeException)
        cx -> displayException (ex :: SomeException) ++ "\n\n" ++ cx
#else
      show (ex :: SomeException)
#endif

fromSerializableException :: SerializableException -> SomeException
fromSerializableException EUserInterrupt = toException UserInterrupt
fromSerializableException (EExitCode c) = toException c
fromSerializableException (EOtherException str) = toException (ErrorCall str)

instance Binary ExitCode
instance Binary SerializableException

data THResult a
  = THException String
  | THComplete a
  deriving (Generic, Show)

instance Binary a => Binary (THResult a)

data THResultType = THExp | THPat | THType | THDec | THAnnWrapper
  deriving (Enum, Show, Generic)

instance Binary THResultType

-- | The server-side Template Haskell state.  This is created by the
-- StartTH message.  A new one is created per module that GHC
-- typechecks.
data QState = QState
  { qsMap      :: Map TypeRep Dynamic
       -- ^ persistent data between splices in a module
  , qsLocation :: Maybe TH.Loc
       -- ^ location for current splice, if any
  , qsInboxId  :: InboxId
      -- ^ the mailbox expecting requests for each RunTH-like run
  , qsPipe     :: Pipe
       -- ^ pipe to communicate with GHC
  }
instance Show QState where show _ = "<QState>"

-- Orphan instances of Binary for Ptr / FunPtr by conversion to Word64.
-- This is to support Binary StgInfoTable which includes these.
instance Binary (Ptr a) where
  put p = put (fromIntegral (ptrToWordPtr p) :: Word64)
  get = (wordPtrToPtr . fromIntegral) <$> (get :: Get Word64)

instance Binary (FunPtr a) where
  put = put . castFunPtrToPtr
  get = castPtrToFunPtr <$> get

#if MIN_VERSION_GLASGOW_HASKELL(9,12,2,20250919)
instance Binary Heap.HalfWord where
  put x = put (fromIntegral x :: Word32)
  get = fromIntegral <$> (get :: Get Word32)
#endif

-- Binary instances to support the GetClosure message
instance Binary Heap.StgTSOProfInfo
instance Binary Heap.CostCentreStack
instance Binary Heap.CostCentre
instance Binary Heap.IndexTable
instance Binary Heap.WhatNext
instance Binary Heap.WhyBlocked
instance Binary Heap.TsoFlags

instance Binary Heap.StgInfoTable
instance Binary Heap.ClosureType
instance Binary Heap.PrimType
instance Binary a => Binary (Heap.GenClosure a)
instance Binary InfoProv where
#if MIN_VERSION_base(4,20,0)
  get = InfoProv <$> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get
  put (InfoProv x1 x2 x3 x4 x5 x6 x7 x8)
    = put x1 >> put x2 >> put x3 >> put x4 >> put x5 >> put x6 >> put x7 >> put x8
#else
  get = InfoProv <$> get <*> get <*> get <*> get <*> get <*> get <*> get
  put (InfoProv x1 x2 x3 x4 x5 x6 x7) = put x1 >> put x2 >> put x3 >> put x4 >> put x5 >> put x6 >> put x7
#endif

data Msg = forall a . (Binary a, Show a) => Msg (Message a)

getMessage :: Get Msg
getMessage = do
    b <- getWord8
    case b of
      0  -> Msg <$> return Shutdown
      1  -> Msg <$> return InitLinker
      2  -> Msg <$> LookupSymbol <$> get
      3  -> Msg <$> LookupClosure <$> get
      4  -> Msg <$> LoadDLLs <$> get
      5  -> Msg <$> LoadArchive <$> get
      6  -> Msg <$> LoadObj <$> get
      7  -> Msg <$> UnloadObj <$> get
      8  -> Msg <$> AddLibrarySearchPath <$> get
      9  -> Msg <$> RemoveLibrarySearchPath <$> get
      10 -> Msg <$> return ResolveObjs
      11 -> Msg <$> FindSystemLibrary <$> get
      12 -> Msg <$> (CreateBCOs . concatMap (runGet get)) <$> (get :: Get [LB.ByteString])
                    -- See Note [Parallelize CreateBCOs serialization]
      13 -> Msg <$> FreeHValueRefs <$> get
      14 -> Msg <$> MallocData <$> get
      15 -> Msg <$> MallocStrings <$> get
      16 -> Msg <$> (PrepFFI <$> get <*> get)
      17 -> Msg <$> FreeFFI <$> get
      18 -> Msg <$> MkConInfoTable <$> get
      19 -> Msg <$> (EvalStmt <$> get <*> get)
      20 -> Msg <$> (ResumeStmt <$> get <*> get)
      21 -> Msg <$> (AbandonStmt <$> get)
      22 -> Msg <$> (EvalString <$> get)
      23 -> Msg <$> (EvalStringToString <$> get <*> get)
      24 -> Msg <$> (EvalIO <$> get)
      25 -> Msg <$> (MkCostCentres <$> get <*> get)
      26 -> Msg <$> (CostCentreStackInfo <$> get)
      27 -> Msg <$> (NewBreakArray <$> get)
      28 -> Msg <$> (SetupBreakpoint <$> get <*> get <*> get)
      29 -> Msg <$> (BreakpointStatus <$> get <*> get)
      30 -> Msg <$> (GetBreakpointVar <$> get <*> get)
      31 -> Msg <$> return StartTH
      32 -> Msg <$> (RunModFinalizers <$> get <*> get <*> get)
      33 -> Msg <$> (AddSptEntry <$> get <*> get)
      34 -> Msg <$> (RunTH <$> get <*> get <*> get <*> get <*> get)
      35 -> Msg <$> (GetClosure <$> get)
      36 -> Msg <$> (Seq <$> get)
      37 -> Msg <$> return RtsRevertCAFs
      38 -> Msg <$> (ResumeSeq <$> get)
      39 -> Msg <$> (LookupSymbolInDLL <$> get <*> get)
      40 -> Msg <$> (WhereFrom <$> get)
      41 -> Msg <$> (AddHpcModule <$> get <*> get <*> get <*> get)
      42 -> Msg <$> (CustomMessage <$> get <*> get)
      43 -> Msg <$> PurgeObj <$> get
      44 -> Msg <$> RemoveSptEntry <$> get
      _  -> error $ "Unknown Message code " ++ (show b)

putMessage :: Message a -> Put
putMessage m = case m of
  Shutdown                    -> putWord8 0
  InitLinker                  -> putWord8 1
  LookupSymbol str            -> putWord8 2  >> put str
  LookupClosure str           -> putWord8 3  >> put str
  LoadDLLs strs               -> putWord8 4  >> put strs
  LoadArchive str             -> putWord8 5  >> put str
  LoadObj str                 -> putWord8 6  >> put str
  UnloadObj str               -> putWord8 7  >> put str
  AddLibrarySearchPath str    -> putWord8 8  >> put str
  RemoveLibrarySearchPath ptr -> putWord8 9  >> put ptr
  ResolveObjs                 -> putWord8 10
  FindSystemLibrary str       -> putWord8 11 >> put str
  CreateBCOs bco              -> putWord8 12 >> put (serializeBCOs bco)
                              -- See Note [Parallelize CreateBCOs serialization]
  FreeHValueRefs val          -> putWord8 13 >> put val
  MallocData bs               -> putWord8 14 >> put bs
  MallocStrings bss           -> putWord8 15 >> put bss
  PrepFFI args res            -> putWord8 16 >> put args >> put res
  FreeFFI p                   -> putWord8 17 >> put p
  MkConInfoTable itbl         -> putWord8 18 >> put itbl
  EvalStmt opts val           -> putWord8 19 >> put opts >> put val
  ResumeStmt opts val         -> putWord8 20 >> put opts >> put val
  AbandonStmt val             -> putWord8 21 >> put val
  EvalString val              -> putWord8 22 >> put val
  EvalStringToString str val  -> putWord8 23 >> put str >> put val
  EvalIO val                  -> putWord8 24 >> put val
  MkCostCentres mod ccs       -> putWord8 25 >> put mod >> put ccs
  CostCentreStackInfo ptr     -> putWord8 26 >> put ptr
  NewBreakArray sz            -> putWord8 27 >> put sz
  SetupBreakpoint arr ix cnt  -> putWord8 28 >> put arr >> put ix >> put cnt
  BreakpointStatus arr ix     -> putWord8 29 >> put arr >> put ix
  GetBreakpointVar a b        -> putWord8 30 >> put a >> put b
  StartTH                     -> putWord8 31
  RunModFinalizers a b c      -> putWord8 32 >> put a >> put b >> put c
  AddSptEntry a b             -> putWord8 33 >> put a >> put b
  RunTH ii st q loc ty        -> putWord8 34 >> put ii >> put st >> put q >> put loc >> put ty
  GetClosure a                -> putWord8 35 >> put a
  Seq a                       -> putWord8 36 >> put a
  RtsRevertCAFs               -> putWord8 37
  ResumeSeq a                 -> putWord8 38 >> put a
  LookupSymbolInDLL dll str   -> putWord8 39 >> put dll >> put str
  WhereFrom a                 -> putWord8 40 >> put a
  AddHpcModule m n h ticks    -> putWord8 41 >> put m >> put n >> put h >> put ticks
  CustomMessage tag payload   -> putWord8 42 >> put tag >> put payload
  PurgeObj str                -> putWord8 43 >> put str
  RemoveSptEntry fpr          -> putWord8 44 >> put fpr

{-
Note [Parallelize CreateBCOs serialization]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Serializing ResolvedBCO is expensive, so we do it in parallel.
We split the list [ResolvedBCO] into chunks of length <= 100,
and serialize every chunk in parallel, getting a [LB.ByteString]
where every bytestring corresponds to a single chunk (multiple ResolvedBCOs).

Previously, we stored [LB.ByteString] in the Message object, but that
incurs unneccessary serialization with the internal interpreter (#23919).
-}

serializeBCOs :: [ResolvedBCO] -> [LB.ByteString]
serializeBCOs rbcos = parMap doChunk (chunkList 100 rbcos)
 where
  -- make sure we force the whole lazy ByteString
  doChunk c = pseq (LB.length bs) bs
    where bs = runPut (put c)

  -- We don't have the parallel package, so roll our own simple parMap
  parMap _ [] = []
  parMap f (x:xs) = fx `par` (fxs `pseq` (fx : fxs))
    where fx = f x; fxs = parMap f xs

  chunkList :: Int -> [a] -> [[a]]
  chunkList _ [] = []
  chunkList n xs = as : chunkList n bs where (as,bs) = splitAt n xs

-- -----------------------------------------------------------------------------
-- Reading/writing messages

-- | An opaque pipe for bidirectional binary data transmission.
data Pipe = Pipe
  { getSome         :: !(IO ByteString)
  , putAll          :: !(B.Builder -> IO ())
  , pipeLeftovers   :: !(IORef (Maybe ByteString))
  , pipeLock        :: !(MVar ()) -- ^ Lock to prevent concurrent writes to the stream
  , pipeAsyncMngr   :: !AsyncManager
  , pipeIsClosed    :: !(TVar Bool)
    -- ^ After the pipe is closed, requests can no longer be received nor sent
  }

-- | Make a 'Pipe' from a 'Handle' to read and a 'Handle' to write.
-- Must call 'closePipe' at the end to clean up.
mkPipeFromHandles :: Handle -> Handle -> IO Pipe
mkPipeFromHandles pipeRead pipeWrite = do
  let getSome = B.hGetSome pipeRead (32*1024)
      putAll b = do
        B.hPutBuilder pipeWrite b
        hFlush pipeWrite
  mkPipeFromContinuations getSome putAll

-- | Make a 'Pipe' from a reader function and a writer function.
-- The pipe should be closed with 'closePipe'.
mkPipeFromContinuations :: IO ByteString -> (B.Builder -> IO ()) -> IO Pipe
mkPipeFromContinuations getSome putAll = mdo
  pipeLeftovers   <- newIORef Nothing
  pipeLock        <- newMVar ()
  pipeIsClosed    <- newTVarIO False
  mdo
    pipeAsyncMngr <- newAsyncManager p
    let p = Pipe { .. }
    pure p

-- | Cleanly close our end of the Pipe, terminating the async manager's
-- drain-read-end thread. Calling 'closePipe' on an already closed pipe is a no-op.
--
-- If the pipe was created using 'mkPipeFromHandles', the handles must only by
-- closed after calling 'closePipe'.
--
-- The requests we've sent that are pending are all canceled with
-- 'PipeClosedException' by ourselves.
--
-- The remote process does not necessarily detect that this end of the pipe was
-- closed, but it must handle cleanly and clean up after exceptions caused from
-- it such as a handle being closed.
closePipe :: Pipe -> IO ()
closePipe Pipe{..} = do

  isAlreadyClosed <- atomically $ swapTVar pipeIsClosed True

  unless isAlreadyClosed $ do

    -- releases handle lock taken by reading, and cleans up by replying to every
    -- pending request with 'PipeClosedException'.
    throwTo (asyncDrainTid pipeAsyncMngr) PipeClosedException

-- | Send a 'Message' request to and wait for a reply from the interpreter
-- (blocks on the calling side, doesn't necessarily block the interpreter)
remoteCall :: Binary a => Pipe -> Message a -> IO a
remoteCall pipe msg = either throwIO (pure . runGet get)
                  =<< remoteAsyncReq pipe (putMessage msg) Nothing

-- | Handle a single 'Message' request on the interpreter and reply to the host
handleRemoteCall :: Pipe
                 -> (Msg -> IO Msg) {-^ Msg hook -}
                 -> (forall a. (Show a, Binary a) => Message a -> IO a)
                 -> IO ()
handleRemoteCall pipe hook k =
  handleAsyncReq pipe getMessage Nothing \writer msg0 -> IO \s0 ->
    case hook msg0 |#> s0 of -- unIO for linearity checking
      (# s1, Msg msg #) -> case k msg |#> s1 of
        (# s2, a #) -> writeReply writer (put a) |#> s2

-- | Send a 'THMessage' request to the host and wait for a reply from the host
-- to the interpreter.
--
-- A 'THMessage' request from the interpreter is always associated with a
-- 'RunTH'-like run. Since the host may have many in-flight TH runs, we always
-- want a specific host 'InboxId' (which is announced in the 'RunTH' request)
remoteTHCall :: Binary a => Pipe -> InboxId -> THMessage a -> IO a
remoteTHCall pipe ii msg = either throwIO (pure . runGet get)
                       =<< remoteAsyncReq pipe (putTHMessage msg) (Just ii)

-- | Handle a 'THMessage' request on the host and reply to the interpreter.
-- Symmterically to 'remoteTHCall', we always want to specify the 'InboxId' for
-- RunTH "reverse requests"
handleRemoteTHCall
  :: Pipe -> InboxId -> (forall a. (Show a, Binary a) => THMessage a -> IO a) -> IO ()
handleRemoteTHCall pipe ii k =
  handleAsyncReq pipe getTHMessage (Just ii) \writer (THMsg msg) -> IO \s0 ->
    case k msg |#> s0 of -- unIO for linearity checking
      (# s1, a #) -> writeReply writer (put a) |#> s1

--------------------------------------------------------------------------------
-- * Matching requests with async replies
--------------------------------------------------------------------------------

-- | Send an asynchronous request and block waiting for a matching reply
remoteAsyncReq :: Pipe -> Put -> (Maybe InboxId) -> IO (Either SomeException LB.ByteString)
remoteAsyncReq pipe msg ii = do

  let pendingReplies = pendingReply (pipeAsyncMngr pipe)

  -- Mark pending request
  uq <- freshId (pipeAsyncMngr pipe)
  wv <- newEmptyTMVarIO

  isClosed <- atomically $ do
    isClosed <- readTVar (pipeIsClosed pipe)
    if isClosed
      then pure True
      else do
        modifyTVar pendingReplies (IntMap.insert uq wv)
        pure False

  when isClosed $ do
    throwIO PipeClosedException

  -- Write request
  writePipe pipe (Request uq ii (runPut msg))
    `onException`
      -- the req wasn't done, or no one will be reading the reply:
      -- in either case, drop it from the pending map.
      atomically (modifyTVar pendingReplies (IntMap.delete uq))

  -- Block waiting for reply
  atomically (takeTMVar wv)
    `onException`
      atomically (modifyTVar pendingReplies (IntMap.delete uq))

-- | Receive a single asynchronous request and send a matching reply
-- asynchronously (the handler may fork a computation that eventually replies
-- and can return before actually replying, as long as it eventually does).
--
-- The handler receives as an argument the function to use to reply to the request.
-- It must be used exactly once (all requests expect a reply, and you can't
-- reply more than once). Linear types enforce the handler replies in every
-- branch, and if the handler otherwise throws, it is handled by 'handleAsyncReq'.
handleAsyncReq :: Pipe -> Get a -> (Maybe InboxId) -> (WriteReply Put %1 -> a -> IO r) -> IO r
handleAsyncReq pipe getit mii k = mask $ \restore -> do
  let am = pipeAsyncMngr pipe
  ack <- newEmptyMVar

  -- Block waiting for request
  mbreq <- atomically $ do
    isClosed <- readTVar (pipeIsClosed pipe)
    if isClosed
      then return Nothing
      else Just <$> case mii of
        Nothing -> readTQueue  $  requestsQueue am
        Just ii -> readTQueue =<< getMailbox am ii

  case mbreq of
    Nothing -> throwIO PipeClosedException
    Just (uq, bs) -> do
      let reply p = do
            writePipe pipe (Reply uq (bimap toSerializableException runPut p))
            putMVar ack ()

      -- Run the continuation which must reply exactly once with 'writeReply'
      case runGetOrFail getit bs of
        Left (_, _, err) -> do
          let exc = DecodeAsyncReqException err
          reply (Left (toException exc))
          throwIO exc
        Right (_, _, it) ->
          restore (k (WriteReply reply) it)

            -- If there's an exception before the reply is sent, reply with an error instead.
            `catch` \(e :: SomeException) -> do

                tryTakeMVar ack >>= \case
                  Just () ->
                    -- Already replied
                    throwIO e
                  Nothing -> do
                    -- Reply with an error
                    reply (Left e)
                    throwIO e

-- | An exception that can be thrown on the host process representing an
-- expection that happened on the remote one.
newtype RemoteProcessException = RemoteProcessException SerializableException deriving Show
instance Exception RemoteProcessException

-- | 'handleSyncReq' failed to decode an incoming request payload using the given @'Get' a@
newtype DecodeAsyncReqException = DecodeAsyncReqException String deriving Show
instance Exception DecodeAsyncReqException

-- | We've closed the pipe on our end and we terminate all pending requests with this.
data PipeClosedException = PipeClosedException deriving Show
instance Exception PipeClosedException

-- ** Async matching "internals" -----------------------------------------------

data AsyncManager = AsyncManager
  { pendingReply :: !(TVar (IntMap (TMVar (Either SomeException LB.ByteString))))
    -- ^ When a request is sent, keep track that we're expecting a reply. The
    -- TMVar is signaled when the reply arrives. The exception can originate
    -- from the host process, or from the remote one (with 'RemoteProcessException').
  , requestsQueue :: !(TQueue (CorrelationId, LB.ByteString))
    -- ^ A queue of pending received requests. When a request is received
    -- /without/ a specific 'InboxId', queue it here. A request handler will
    -- pop the next request from it. (Nothing except the 'drainPipe' thread
    -- should read from the pipe). Read with @'handleAsyncReq' p get Nothing@.
  , mailboxQueues :: !(TVar (IntMap (TQueue (CorrelationId, LB.ByteString))))
    -- ^ Requests for a specific 'InboxId' that can be read using
    -- @'handleAsyncReq' p get (Just <mailboxid>)@.
  , asyncDrainTid :: !ThreadId
  , asyncFreshId  :: !(IORef Int)
  }

-- | Each 'Request' expects a 'Reply' with a matching 'CorrelationId'.
type CorrelationId = Int

-- | A 'Request' may optionally declare an 'InboxId'. If it does, it can only
-- be read by a 'handleAsyncReq' for that specific 'InboxId'. That is,
-- @'handleAsyncReq' p get Nothing@ will not receive messages meant for a
-- specific inbox.
--
-- This is useful to prevent mixing up reverse requests, where we want to send
-- many reverse requests but have the caller handle them without interleaving
-- them.
newtype InboxId = InboxId Int deriving (Show, Binary)

-- | Create a new mailbox from where we can read all requests addressed to this 'InboxId'.
newMailbox :: AsyncManager -> IO InboxId
newMailbox am = InboxId <$> freshId am
  -- `mailboxQueues` is written on demand, no need to do it here.

-- | Clean up a created mailbox by 'InboxId'.
closeMailbox :: AsyncManager -> InboxId -> IO ()
closeMailbox AsyncManager{..} (InboxId ii) =
  atomically (modifyTVar mailboxQueues (IntMap.delete ii))

-- | We have a single type for requests and replies because both the host and
-- interpreter may send requests *and* replies on the write end *and* on recv
-- both on the read end.
--
-- For instance:
--  1. The host sends a RunTH request on its Host Write End (HWE)
--  2. The interpreter sends a NewName TH request on its Interpreter Write End (IWE)
--  3. The host sends a reply to the TH request on its HWE
--  4. The interpreter sends the reply to the RunTH request on its IWE
--
-- Additionally, we want to keep concurrent TH requests for independent RunTH
-- calls separated. Thus the interpreter requests additionally specify a
-- mailbox announced by RunTH:
--  1. To interpreter:   @Request _ Nothing (RunTH <mailid>)@
--  2. From interpreter: @Request _ (Just <mailid>) NewName@
-- And the host will relate the <mailid> reverse requests to that RunTH run
-- exclusively.
data IddMsg  = Request !CorrelationId !(Maybe InboxId) LB.ByteString
             | Reply   !CorrelationId (Either SerializableException LB.ByteString)

instance Binary IddMsg where
  put (Request i ii bs) = putWord8 0 >> put i >> put ii >> put bs
  put (Reply i bs)      = putWord8 1 >> put i >> put bs
  get = do
    b <- getWord8
    case b of
      0 -> Request <$> get <*> get <*> get
      1 -> Reply   <$> get <*> get
      _ -> fail $ "impossible: Binary IddMsg - " ++ show b

newAsyncManager :: Pipe -> IO AsyncManager
newAsyncManager pipe = do
  asyncFreshId  <- newIORef 0
  pendingReply  <- newTVarIO IntMap.empty
  requestsQueue <- newTQueueIO
  mailboxQueues <- newTVarIO IntMap.empty

  -- Fork thread to drain read end.
  -- (cleaned up on 'closePipe')
  asyncDrainTid <- forkIOWithUnmask (drainPipe pipe)

  let am = AsyncManager{..}
  pure am

-- | Drains the read end of the Pipe and match 'Reply'es against pending 'Request's.
--
-- In pratice, we'll have both a thread draining the read end of the host's
-- 'Pipe' and a thread draining the read end of the interpreter's 'Pipe', since
-- both processes construct a 'Pipe' and send and receive messages
drainPipe :: Pipe -> (forall x. IO x -> IO x) -> IO ()
drainPipe p unmask = catch (unmask loop) replyToPendings where
  loop = do
    readPipe p >>= \case
      -- Receive a reply to a pending notification
      Just (Reply uq bs) -> do
        atomically $ do
          m <- readTVar (pendingReply am)
          case IntMap.lookup uq m of
            Nothing ->
              -- the req was dropped from pending bc there was an exception, and no
              -- one's listening any more. the reply is ignored
              pure ()
            Just wv -> do
              writeTVar (pendingReply am) (IntMap.delete uq m)
              -- signal matching request
              putTMVar wv (bimap (toException . RemoteProcessException) id bs)
        loop
      -- Receive a request and queue it
      Just (Request uq mbi bs) -> do
        atomically $ case mbi of
          Nothing ->
            -- "Global" request
            writeTQueue (requestsQueue am) (uq,bs)
          Just ii -> do
            -- "Specific mailbox" request
            q <- getMailbox am ii
            writeTQueue q (uq,bs)
        loop
      -- EOF on read handle
      Nothing -> do
        -- clean up pipe then exit loop
        replyToPendings (toException PipeClosedException)
        pure ()

  replyToPendings e = atomically $ do
    writeTVar (pipeIsClosed p) True
    pendings <- swapTVar (pendingReply am) IntMap.empty -- take pending
    mapM_ (\p -> putTMVar p (Left e {-host exception-})) pendings

  am = pipeAsyncMngr p

freshId :: AsyncManager -> IO Int
freshId AsyncManager{asyncFreshId} =
  atomicModifyIORef' asyncFreshId $ \i -> (i+1, i)

getMailbox :: AsyncManager -> InboxId -> STM (TQueue (CorrelationId, LB.ByteString))
getMailbox am (InboxId ii) = do
  mboxes <- readTVar (mailboxQueues am)
  case IntMap.lookup ii mboxes of
    Nothing -> do
      q <- newTQueue
      writeTVar (mailboxQueues am) (IntMap.insert ii q mboxes)
      pure q
    Just q ->
      pure q

--------------------------------------------------------------------------------
-- * Pipe thread-safe read/write
--------------------------------------------------------------------------------
-- All messages on the wire are 'IddMsg', which contain a correlation header
-- and identify whether they are requests or replies.

writePipe :: Pipe -> IddMsg -> IO ()
writePipe p@Pipe{..} = withLock p . putAll . execPut . put

-- | Only the 'drainPipe' thread should read from the pipe directly. Other
-- functions should wait for the matching reply to be delivered asynchronously.
-- (see 'withAsyncReq'). It doesn't lock to read bc it assumes single reader is 'drainPipe'.
--
-- Returns @Nothing@ on EOF.
readPipe :: Pipe -> IO (Maybe IddMsg)
readPipe Pipe{..} = do
  leftovers <- readIORef pipeLeftovers
  m <- getBin getSome get leftovers
  case m of
    Nothing -> return Nothing
    Just (result, new_leftovers) -> do
      writeIORef pipeLeftovers new_leftovers
      return (Just result)

getBin
  :: (IO ByteString) -> Get a -> Maybe ByteString
  -> IO (Maybe (a, Maybe ByteString))

getBin getsome get leftover = go leftover (runGetIncremental get)
 where
   go Nothing (Done leftover _ msg) =
     return (Just (msg, if B.null leftover then Nothing else Just leftover))
   go _ Done{} = throwIO (ErrorCall "getBin: Done with leftovers")
   go (Just leftover) (Partial fun) = do
     go Nothing (fun (Just leftover))
   go Nothing (Partial fun) = do
     -- putStrLn "before hGetSome"
     b <- getsome
     -- putStrLn $ "hGetSome: " ++ show (B.length b)
     if B.null b
        then return Nothing
        else go Nothing (fun (Just b))
   go _lft (Fail _rest _off str) =
     throwIO (ErrorCall ("getBin: " ++ str))

withLock :: Pipe -> IO c -> IO c
withLock Pipe{..} = bracket (takeMVar pipeLock) (putMVar pipeLock) . const

--------------------------------------------------------------------------------
-- * Consume `reply` exactly once
--------------------------------------------------------------------------------

-- | Every request should get exactly one reply.
data WriteReply a where
  WriteReply :: (Either SomeException a -> IO ()) %1 -> WriteReply a

-- | Write a reply exactly once (consuming the ability to write more replies)
writeReply :: WriteReply a %1 -> a -> IO ()
writeReply (WriteReply r) = \x -> r (Right x)

-- | Infix, linear, 'unIO'
(|#>) :: IO a %1 -> State# RealWorld -> (# State# RealWorld, a #)
(|#>) (IO fs) s = fs s
