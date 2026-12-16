{-# LANGUAGE MultiWayIf #-}

{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

----------------------------------------------------------------------------
--
-- Stg to C--: primitive operations
--
-- (c) The University of Glasgow 2004-2006
--
-----------------------------------------------------------------------------

module GHC.StgToCmm.Prim (
   cgOpApp,
   shouldInlinePrimOp
 ) where

import GHC.Prelude hiding ((<*>))

import GHC.Platform
import GHC.Platform.CpuFeatures
import GHC.Platform.Profile

import GHC.StgToCmm.Config
import GHC.StgToCmm.Layout
import GHC.StgToCmm.Foreign
import GHC.StgToCmm.Monad
import GHC.StgToCmm.Utils
import GHC.StgToCmm.Lit ( newByteStringCLit )
import GHC.StgToCmm.Ticky
import GHC.StgToCmm.Heap
import GHC.StgToCmm.Prof ( costCentreFrom )

import GHC.Types.Basic
import GHC.Types.Name.Occurrence ( occNameFS )
import GHC.Types.Literal.Floating
import GHC.Cmm.BlockId
import GHC.Cmm.Graph
import GHC.Stg.Syntax
import GHC.Cmm
import GHC.Unit         ( rtsUnit )
import GHC.Core.Type    ( Type, tyConAppTyCon_maybe )
import GHC.Core.TyCon
import GHC.Cmm.CLabel
import GHC.Cmm.Info     ( closureInfoPtr )
import GHC.Cmm.Utils
import GHC.Builtin.PrimOps
import GHC.Runtime.Heap.Layout
import GHC.Data.FastString
import GHC.Utils.Misc
import GHC.Utils.Panic
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe

import Control.Monad (liftM, when, unless, zipWithM_)
import GHC.Utils.Outputable

------------------------------------------------------------------------
--      Primitive operations and foreign calls
------------------------------------------------------------------------

{- Note [Foreign call results]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~
A foreign call always returns an unboxed tuple of results, one
of which is the state token.  This seems to happen even for pure
calls.

Even if we returned a single result for pure calls, it'd still be
right to wrap it in a singleton unboxed tuple, because the result
might be a Haskell closure pointer, we don't want to evaluate it. -}

----------------------------------
cgOpApp :: StgOp        -- The op
        -> [StgArg]     -- Arguments
        -> Type         -- Result type (always an unboxed tuple)
        -> FCode ReturnKind

-- Foreign calls
cgOpApp (StgFCallOp fcall ty) stg_args res_ty
  = cgForeignCall fcall ty stg_args res_ty
      -- See Note [Foreign call results]

cgOpApp (StgPrimOp primop) args res_ty = do
    cfg <- getStgToCmmConfig
    cmm_args <- getNonVoidArgAmodes args
    cmmPrimOpApp cfg primop cmm_args (Just res_ty)

cgOpApp (StgPrimCallOp primcall) args _res_ty
  = do  { cmm_args <- getNonVoidArgAmodes args
        ; let fun = CmmLit (CmmLabel (mkPrimCallLabel primcall))
        ; emitCall (NativeNodeCall, NativeReturn) fun cmm_args }

cmmPrimOpApp :: StgToCmmConfig -> PrimOp -> [CmmExpr] -> Maybe Type -> FCode ReturnKind
cmmPrimOpApp cfg primop cmm_args mres_ty = do
  let PrimopCmmEmit _inline f = emitPrimOp cfg primop cmm_args
  let
     -- if the result type isn't explicitly given, we directly use the
     -- result type of the primop.
     res_ty = fromMaybe (primOpResultType primop) mres_ty
  f res_ty

externalPrimop :: PrimOp -> [CmmExpr] -> PrimopCmmEmit
externalPrimop primop args = outOfLinePrimop (callExternalPrimop primop args)

outOfLinePrimop :: FCode ReturnKind -> PrimopCmmEmit
outOfLinePrimop code = PrimopCmmEmit
  { primopCmmInline = False
  , primopCmmCode = \_res_ty -> code
  }

callExternalPrimop :: PrimOp -> [CmmExpr] -> FCode ReturnKind
callExternalPrimop primop args = do
  let fun = CmmLit (CmmLabel (mkRtsPrimOpLabel primop))
  emitCall (NativeNodeCall, NativeReturn) fun args


-- | Interpret the argument as an unsigned value, assuming the value
-- is given in two-complement form in the given width.
--
-- Example: @asUnsigned W64 (-1)@ is 18446744073709551615.
--
-- This function is used to work around the fact that many array
-- primops take Int# arguments, but we interpret them as unsigned
-- quantities in the code gen. This means that we have to be careful
-- every time we work on e.g. a CmmInt literal that corresponds to the
-- array size, as it might contain a negative Integer value if the
-- user passed a value larger than 2^(wORD_SIZE_IN_BITS-1) as the Int#
-- literal.
asUnsigned :: Width -> Integer -> Integer
asUnsigned w n = n .&. (bit (widthInBits w) - 1)

------------------------------------------------------------------------
--      Emitting code for a primop
------------------------------------------------------------------------

shouldInlinePrimOp :: StgToCmmConfig -> PrimOp -> [CmmExpr] -> Bool
shouldInlinePrimOp cfg op args = case emitPrimOp cfg op args of
  PrimopCmmEmit inline _ -> inline

-- TODO: Several primop implementations (e.g. 'doNewByteArrayOp') use
-- ByteOff (or some other fixed width signed type) to represent
-- array sizes or indices. This means that these will overflow for
-- large enough sizes.

-- TODO: Several primops, such as 'copyArray#', only have an inline
-- implementation (below) but could possibly have both an inline
-- implementation and an out-of-line implementation, just like
-- 'newArray#'. This would lower the amount of code generated,
-- hopefully without a performance impact (needs to be measured).

-- | The big function handling all the primops.
--
-- In the simple case, there is just one implementation, and we emit that.
--
-- In more complex cases, there is a foreign call (out of line) fallback. This
-- might happen e.g. if there's enough static information, such as statically
-- known arguments.
emitPrimOp
  :: StgToCmmConfig
  -> PrimOp            -- ^ The primop
  -> [CmmExpr]         -- ^ The primop arguments
  -> PrimopCmmEmit
emitPrimOp cfg primop =
  let max_inl_alloc_size = fromIntegral (stgToCmmMaxInlAllocSize cfg)
  in case primop of
  NewByteArrayOp_Char -> \case
    [(CmmLit (CmmInt n w))]
      | asUnsigned w n <= max_inl_alloc_size
      -> inlinePrimop  $ \ [res] -> doNewByteArrayOp res (fromInteger n)
    args -> externalPrimop primop args

  NewArrayOp -> \case
    [(CmmLit (CmmInt n w)), init]
      | wordsToBytes platform (asUnsigned w n) <= max_inl_alloc_size
      -> inlinePrimop $ \[res] -> doNewArrayOp res (arrPtrsRep platform (fromInteger n)) mkMAP_DIRTY_infoLabel
        [ (mkIntExpr platform (fromInteger n),
           fixedHdrSize profile + pc_OFFSET_StgMutArrPtrs_ptrs (platformConstants platform))
        , (mkIntExpr platform (toTargetInt (nonHdrSizeW (arrPtrsRep platform (fromInteger n)))),
           fixedHdrSize profile + pc_OFFSET_StgMutArrPtrs_size (platformConstants platform))
        ]
        (fromInteger n) init
    args -> externalPrimop primop args

  CopyArrayOp -> \case
    [src, src_off, dst, dst_off, (CmmLit (CmmInt n _))] ->
      inlinePrimop $ \ [] -> doCopyArrayOp primop src src_off dst dst_off (fromInteger n)
    [src, src_off, dst, dst_off, n] ->
      outOfLinePrimop $ do
        profile  <- getProfile
        platform <- getPlatform
        whenCheckBounds $ ifNonZero n $ do
          emitRangeBoundsCheck primop src_off n (ptrArraySize platform profile src)
          emitRangeBoundsCheck primop dst_off n (ptrArraySize platform profile dst)
        callExternalPrimop CopyArrayOp [src, src_off, dst, dst_off, n]
    _ -> panic "CopyArrayOp"

  CopyMutableArrayOp -> \case
    [src, src_off, dst, dst_off, (CmmLit (CmmInt n _))] ->
      inlinePrimop $ \ [] -> doCopyMutableArrayOp primop src src_off dst dst_off (fromInteger n)
    [src, src_off, dst, dst_off, n] ->
      outOfLinePrimop $ do
        profile  <- getProfile
        platform <- getPlatform
        whenCheckBounds $ ifNonZero n $ do
          emitRangeBoundsCheck primop src_off n (ptrArraySize platform profile src)
          emitRangeBoundsCheck primop dst_off n (ptrArraySize platform profile dst)
        callExternalPrimop CopyMutableArrayOp [src, src_off, dst, dst_off, n]
    _ -> panic "CopyMutableArrayOp"

  CloneArrayOp -> \case
    [src, src_off, (CmmLit (CmmInt n w))]
      | wordsToBytes platform (asUnsigned w n) <= max_inl_alloc_size
      -> inlinePrimop $ \ [res] -> emitCloneArray primop mkMAP_FROZEN_CLEAN_infoLabel res src src_off (fromInteger n)
    args -> externalRangePrimop (ptrArraySize platform profile) args

  CloneMutableArrayOp -> \case
    [src, src_off, (CmmLit (CmmInt n w))]
      | wordsToBytes platform (asUnsigned w n) <= max_inl_alloc_size
      -> inlinePrimop $ \ [res] -> emitCloneArray primop mkMAP_DIRTY_infoLabel res src src_off (fromInteger n)
    args -> externalRangePrimop (ptrArraySize platform profile) args

  FreezeArrayOp -> \case
    [src, src_off, (CmmLit (CmmInt n w))]
      | wordsToBytes platform (asUnsigned w n) <= max_inl_alloc_size
      -> inlinePrimop $ \ [res] -> emitCloneArray primop mkMAP_FROZEN_CLEAN_infoLabel res src src_off (fromInteger n)
    args -> externalRangePrimop (ptrArraySize platform profile) args

  ThawArrayOp -> \case
    [src, src_off, (CmmLit (CmmInt n w))]
      | wordsToBytes platform (asUnsigned w n) <= max_inl_alloc_size
      -> inlinePrimop $ \ [res] -> emitCloneArray primop mkMAP_DIRTY_infoLabel res src src_off (fromInteger n)
    args -> externalRangePrimop (ptrArraySize platform profile) args

  NewSmallArrayOp -> \case
    [(CmmLit (CmmInt n w)), init]
      | wordsToBytes platform (asUnsigned w n) <= max_inl_alloc_size
      -> inlinePrimop $ \ [res] ->
        doNewArrayOp res (smallArrPtrsRep (fromInteger n)) mkSMAP_DIRTY_infoLabel
        [ (mkIntExpr platform (fromInteger n),
           fixedHdrSize profile + pc_OFFSET_StgSmallMutArrPtrs_ptrs (platformConstants platform))
        ]
        (fromInteger n) init
    args -> externalPrimop primop args

  CopySmallArrayOp -> \case
    [src, src_off, dst, dst_off, (CmmLit (CmmInt n _))] ->
      inlinePrimop $ \ [] -> doCopySmallArrayOp primop src src_off dst dst_off (fromInteger n)
    [src, src_off, dst, dst_off, n] ->
      outOfLinePrimop $ do
        profile  <- getProfile
        platform <- getPlatform
        whenCheckBounds $ ifNonZero n $ do
          emitRangeBoundsCheck primop src_off n (smallPtrArraySize platform profile src)
          emitRangeBoundsCheck primop dst_off n (smallPtrArraySize platform profile dst)
        callExternalPrimop CopySmallArrayOp [src, src_off, dst, dst_off, n]
    _ -> panic "CopySmallArrayOp"

  CopySmallMutableArrayOp -> \case
    [src, src_off, dst, dst_off, (CmmLit (CmmInt n _))] ->
      inlinePrimop $ \ [] -> doCopySmallMutableArrayOp primop src src_off dst dst_off (fromInteger n)
    [src, src_off, dst, dst_off, n] ->
      outOfLinePrimop $ do
        profile  <- getProfile
        platform <- getPlatform
        whenCheckBounds $ ifNonZero n $ do
          emitRangeBoundsCheck primop src_off n (smallPtrArraySize platform profile src)
          emitRangeBoundsCheck primop dst_off n (smallPtrArraySize platform profile dst)
        callExternalPrimop CopySmallMutableArrayOp [src, src_off, dst, dst_off, n]
    _ -> panic "CopySmallMutableArrayOp"

  CloneSmallArrayOp -> \case
    [src, src_off, (CmmLit (CmmInt n w))]
      | wordsToBytes platform (asUnsigned w n) <= max_inl_alloc_size
      -> inlinePrimop $ \ [res] -> emitCloneSmallArray primop mkSMAP_FROZEN_CLEAN_infoLabel res src src_off (fromInteger n)
    args -> externalRangePrimop (smallPtrArraySize platform profile) args

  CloneSmallMutableArrayOp -> \case
    [src, src_off, (CmmLit (CmmInt n w))]
      | wordsToBytes platform (asUnsigned w n) <= max_inl_alloc_size
      -> inlinePrimop $ \ [res] -> emitCloneSmallArray primop mkSMAP_DIRTY_infoLabel res src src_off (fromInteger n)
    args -> externalRangePrimop (smallPtrArraySize platform profile) args

  FreezeSmallArrayOp -> \case
    [src, src_off, (CmmLit (CmmInt n w))]
      | wordsToBytes platform (asUnsigned w n) <= max_inl_alloc_size
      -> inlinePrimop $ \ [res] -> emitCloneSmallArray primop mkSMAP_FROZEN_CLEAN_infoLabel res src src_off (fromInteger n)
    args -> externalRangePrimop (smallPtrArraySize platform profile) args

  ThawSmallArrayOp -> \case
    [src, src_off, (CmmLit (CmmInt n w))]
      | wordsToBytes platform (asUnsigned w n) <= max_inl_alloc_size
      -> inlinePrimop $ \ [res] -> emitCloneSmallArray primop mkSMAP_DIRTY_infoLabel res src src_off (fromInteger n)
    args -> externalRangePrimop (smallPtrArraySize platform profile) args

-- First we handle various awkward cases specially.

  ParOp -> \[arg] -> inlinePrimop $ \[res] ->
    -- for now, just implement this in a C function
    -- later, we might want to inline it.
    emitCCall
        [(res,NoHint)]
        (CmmLit (CmmLabel (mkForeignLabel (fsLit "newSpark") ForeignLabelInExternalPackage IsFunction)))
        [(baseExpr platform, AddrHint), (arg,AddrHint)]

  SparkOp -> \[arg] -> inlinePrimop $ \[res] -> do
    -- returns the value of arg in res.  We're going to therefore
    -- refer to arg twice (once to pass to newSpark(), and once to
    -- assign to res), so put it in a temporary.
    tmp <- assignTemp arg
    tmp2 <- newTemp (bWord platform)
    emitCCall
        [(tmp2,NoHint)]
        (CmmLit (CmmLabel (mkForeignLabel (fsLit "newSpark") ForeignLabelInExternalPackage IsFunction)))
        [(baseExpr platform, AddrHint), ((CmmReg (CmmLocal tmp)), AddrHint)]
    emitAssign (CmmLocal res) (CmmReg (CmmLocal tmp))

  GetCCSOfOp -> \[arg] -> inlinePrimop $ \[res] -> do
    let
      val
       | profileIsProfiling profile = costCentreFrom platform (cmmUntag platform arg)
       | otherwise                  = CmmLit (zeroCLit platform)
    emitAssign (CmmLocal res) val

  GetCurrentCCSOp -> \[_] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) (cccsExpr platform)

  MyThreadIdOp -> \[] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) (currentTSOExpr platform)

  ReadMutVarOp -> \[mutv] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_AtomicRead (wordWidth platform) MemOrderAcquire)
        [ cmmOffsetW platform mutv (fixedHdrSizeW profile) ]

  WriteMutVarOp -> \[mutv, var] -> inlinePrimop $ \[] -> do
    old_val <- CmmLocal <$> newTemp (cmmExprType platform var)
    emitAssign old_val (cmmLoadIndexW platform mutv (fixedHdrSizeW profile) (gcWord platform))

    -- Without this write barrier, other CPUs may see this pointer before
    -- the writes for the closure it points to have occurred.
    -- Note that this also must come after we read the old value to ensure
    -- that the read of old_val comes before another core's write to the
    -- MutVar's value.
    emitPrimCall [] (MO_AtomicWrite (wordWidth platform) MemOrderRelease)
        [ cmmOffsetW platform mutv (fixedHdrSizeW profile), var ]
    emitDirtyMutVar mutv (CmmReg old_val)

  AtomicSwapMutVarOp -> \[mutv, val] -> inlinePrimop $ \[res] -> do
    let dst = cmmOffsetW platform mutv (fixedHdrSizeW profile)
    emitPrimCall [res] (MO_Xchg (wordWidth platform)) [dst, val]
    emitDirtyMutVar mutv (CmmReg (CmmLocal res))

  TryPutMVarOp -> \[mvar, val] -> inlinePrimop $ \[res] -> do
    cres <- newTemp b8
    emitCCall
      [(cres, NoHint)]
      ( CmmLit
          ( CmmLabel
              ( mkForeignLabel
                  (fsLit "performTryPutMVar")
                  ForeignLabelInExternalPackage
                  IsFunction
              )
          )
      )
      [(myCapabilityExpr platform, AddrHint), (mvar, AddrHint), (val, AddrHint)]
    emitAssign (CmmLocal res) $
      CmmMachOp
        (MO_UU_Conv W8 (wordWidth platform))
        [CmmReg (CmmLocal cres)]

--  #define sizzeofByteArrayzh(r,a) \
--     r = ((StgArrBytes *)(a))->bytes
  SizeofByteArrayOp -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) (byteArraySize platform profile arg)

--  #define sizzeofMutableByteArrayzh(r,a) \
--      r = ((StgArrBytes *)(a))->bytes
  SizeofMutableByteArrayOp -> emitPrimOp cfg SizeofByteArrayOp

--  #define getSizzeofMutableByteArrayzh(r,a) \
--      r = ((StgArrBytes *)(a))->bytes
  GetSizeofMutableByteArrayOp -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) (byteArraySize platform profile arg)


--  #define touchzh(o)                  /* nothing */
  TouchOp -> \args@[_] -> inlinePrimop $ \res@[] ->
    emitPrimCall res MO_Touch args

--  #define byteArrayContentszh(r,a) r = BYTE_ARR_CTS(a)
  ByteArrayContents_Char -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) (cmmOffsetB platform arg (arrWordsHdrSize profile))

--  #define mutableByteArrayContentszh(r,a) r = BYTE_ARR_CTS(a)
  MutableByteArrayContents_Char -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) (cmmOffsetB platform arg (arrWordsHdrSize profile))

--  #define stableNameToIntzh(r,s)   (r = ((StgStableName *)s)->sn)
  StableNameToIntOp -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) (cmmLoadIndexW platform arg (fixedHdrSizeW profile) (bWord platform))

  EqStablePtrOp -> opTranslate (mo_wordEq platform)

  ReallyUnsafePtrEqualityOp -> \[arg1, arg2] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) (CmmMachOp (mo_wordEq platform) [arg1,arg2])

--  #define addrToHValuezh(r,a) r=(P_)a
  AddrToAnyOp -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) arg

--  #define hvalueToAddrzh(r, a) r=(W_)a
  AnyToAddrOp -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) arg

{- Freezing arrays-of-ptrs requires changing an info table, for the
   benefit of the generational collector.  It needs to scavenge mutable
   objects, even if they are in old space.  When they become immutable,
   they can be removed from this scavenge list.  -}

--  #define unsafeFreezzeArrayzh(r,a)
--      {
--        SET_INFO((StgClosure *)a,&stg_MUT_ARR_PTRS_FROZEN_DIRTY_info);
--        r = a;
--      }
  UnsafeFreezeArrayOp -> \[arg] -> inlinePrimop $ \[res] ->
    emit $ catAGraphs
      [ setInfo arg (CmmLit (CmmLabel mkMAP_FROZEN_DIRTY_infoLabel)),
        mkAssign (CmmLocal res) arg ]
  UnsafeFreezeSmallArrayOp -> \[arg] -> inlinePrimop $ \[res] ->
    emit $ catAGraphs
      [ setInfo arg (CmmLit (CmmLabel mkSMAP_FROZEN_DIRTY_infoLabel)),
        mkAssign (CmmLocal res) arg ]

--  #define unsafeFreezzeByteArrayzh(r,a)       r=(a)
  UnsafeFreezeByteArrayOp -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) arg

--  #define unsafeThawByteArrayzh(r,a)       r=(a)
  UnsafeThawByteArrayOp -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) arg

-- Reading/writing pointer arrays

  ReadArrayOp -> \[obj, ix] -> inlinePrimop $ \[res] ->
    doReadPtrArrayOp primop res obj ix
  IndexArrayOp -> \[obj, ix] -> inlinePrimop $ \[res] ->
    doReadPtrArrayOp primop res obj ix
  WriteArrayOp -> \[obj, ix, v] -> inlinePrimop $ \[] ->
    doWritePtrArrayOp primop obj ix v

  ReadSmallArrayOp -> \[obj, ix] -> inlinePrimop $ \[res] ->
    doReadSmallPtrArrayOp primop res obj ix
  IndexSmallArrayOp -> \[obj, ix] -> inlinePrimop $ \[res] ->
    doReadSmallPtrArrayOp primop res obj ix
  WriteSmallArrayOp -> \[obj,ix,v] -> inlinePrimop $ \[] ->
    doWriteSmallPtrArrayOp primop obj ix v

-- Getting the size of pointer arrays

  SizeofArrayOp -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) (ptrArraySize platform profile arg)
  SizeofMutableArrayOp      -> emitPrimOp cfg SizeofArrayOp
  SizeofSmallArrayOp -> \[arg] -> inlinePrimop $ \[res] ->
    emitAssign (CmmLocal res) (smallPtrArraySize platform profile arg)

  SizeofSmallMutableArrayOp    -> emitPrimOp cfg SizeofSmallArrayOp
  GetSizeofSmallMutableArrayOp -> emitPrimOp cfg SizeofSmallArrayOp

-- IndexXXXoffAddr

  IndexOffAddrOp_Char -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   (Just (mo_u_8ToWord platform)) b8 res args
  IndexOffAddrOp_WideChar -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   (Just (mo_u_32ToWord platform)) b32 res args
  IndexOffAddrOp_Int -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing (bWord platform) res args
  IndexOffAddrOp_Word -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing (bWord platform) res args
  IndexOffAddrOp_Addr -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing (bWord platform) res args
  IndexOffAddrOp_Float -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing f32 res args
  IndexOffAddrOp_Double -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing f64 res args
  IndexOffAddrOp_StablePtr -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing (bWord platform) res args
  IndexOffAddrOp_Int8 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b8  res args
  IndexOffAddrOp_Int16 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b16 res args
  IndexOffAddrOp_Int32 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b32 res args
  IndexOffAddrOp_Int64 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b64 res args
  IndexOffAddrOp_Word8 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b8  res args
  IndexOffAddrOp_Word16 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b16 res args
  IndexOffAddrOp_Word32 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b32 res args
  IndexOffAddrOp_Word64 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b64 res args

-- ReadXXXoffAddr, which are identical, for our purposes, to IndexXXXoffAddr.

  ReadOffAddrOp_Char -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   (Just (mo_u_8ToWord platform)) b8 res args
  ReadOffAddrOp_WideChar -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   (Just (mo_u_32ToWord platform)) b32 res args
  ReadOffAddrOp_Int -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing (bWord platform) res args
  ReadOffAddrOp_Word -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing (bWord platform) res args
  ReadOffAddrOp_Addr -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing (bWord platform) res args
  ReadOffAddrOp_Float -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing f32 res args
  ReadOffAddrOp_Double -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing f64 res args
  ReadOffAddrOp_StablePtr -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing (bWord platform) res args
  ReadOffAddrOp_Int8 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b8  res args
  ReadOffAddrOp_Int16 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b16 res args
  ReadOffAddrOp_Int32 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b32 res args
  ReadOffAddrOp_Int64 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b64 res args
  ReadOffAddrOp_Word8 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b8  res args
  ReadOffAddrOp_Word16 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b16 res args
  ReadOffAddrOp_Word32 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b32 res args
  ReadOffAddrOp_Word64 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOp   Nothing b64 res args

-- IndexWord8OffAddrAsXXX

  IndexOffAddrOp_Word8AsChar -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   (Just (mo_u_8ToWord platform)) b8 b8 res args
  IndexOffAddrOp_Word8AsWideChar -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   (Just (mo_u_32ToWord platform)) b32 b8 res args
  IndexOffAddrOp_Word8AsInt -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing (bWord platform) b8 res args
  IndexOffAddrOp_Word8AsWord -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing (bWord platform) b8 res args
  IndexOffAddrOp_Word8AsAddr -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing (bWord platform) b8 res args
  IndexOffAddrOp_Word8AsFloat -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing f32 b8 res args
  IndexOffAddrOp_Word8AsDouble -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing f64 b8 res args
  IndexOffAddrOp_Word8AsStablePtr -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing (bWord platform) b8 res args
  IndexOffAddrOp_Word8AsInt16 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b16 b8 res args
  IndexOffAddrOp_Word8AsInt32 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b32 b8 res args
  IndexOffAddrOp_Word8AsInt64 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b64 b8 res args
  IndexOffAddrOp_Word8AsWord16 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b16 b8 res args
  IndexOffAddrOp_Word8AsWord32 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b32 b8 res args
  IndexOffAddrOp_Word8AsWord64 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b64 b8 res args

-- ReadWord8OffAddrAsXXX, identical to IndexWord8OffAddrAsXXX

  ReadOffAddrOp_Word8AsChar -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   (Just (mo_u_8ToWord platform)) b8 b8 res args
  ReadOffAddrOp_Word8AsWideChar -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   (Just (mo_u_32ToWord platform)) b32 b8 res args
  ReadOffAddrOp_Word8AsInt -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing (bWord platform) b8 res args
  ReadOffAddrOp_Word8AsWord -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing (bWord platform) b8 res args
  ReadOffAddrOp_Word8AsAddr -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing (bWord platform) b8 res args
  ReadOffAddrOp_Word8AsFloat -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing f32 b8 res args
  ReadOffAddrOp_Word8AsDouble -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing f64 b8 res args
  ReadOffAddrOp_Word8AsStablePtr -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing (bWord platform) b8 res args
  ReadOffAddrOp_Word8AsInt16 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b16 b8 res args
  ReadOffAddrOp_Word8AsInt32 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b32 b8 res args
  ReadOffAddrOp_Word8AsInt64 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b64 b8 res args
  ReadOffAddrOp_Word8AsWord16 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b16 b8 res args
  ReadOffAddrOp_Word8AsWord32 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b32 b8 res args
  ReadOffAddrOp_Word8AsWord64 -> \args -> inlinePrimop $ \res ->
    doIndexOffAddrOpAs   Nothing b64 b8 res args

-- WriteWord8ArrayAsXXX
  WriteOffAddrOp_Word8AsChar -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp (Just (mo_WordTo8 platform))  b8 res args
  WriteOffAddrOp_Word8AsWideChar -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp (Just (mo_WordTo32 platform)) b8 res args
  WriteOffAddrOp_Word8AsInt -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsWord -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsAddr -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsFloat -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsDouble -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsStablePtr -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsInt16 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsInt32 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsInt64 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsWord16 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsWord32 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word8AsWord64 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args

-- IndexXXXArray

  IndexByteArrayOp_Char -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   (Just (mo_u_8ToWord platform)) b8 res args
  IndexByteArrayOp_WideChar -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   (Just (mo_u_32ToWord platform)) b32 res args
  IndexByteArrayOp_Int -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing (bWord platform) res args
  IndexByteArrayOp_Word -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing (bWord platform) res args
  IndexByteArrayOp_Addr -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing (bWord platform) res args
  IndexByteArrayOp_Float -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing f32 res args
  IndexByteArrayOp_Double -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing f64 res args
  IndexByteArrayOp_StablePtr -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing (bWord platform) res args
  IndexByteArrayOp_Int8 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b8  res args
  IndexByteArrayOp_Int16 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b16  res args
  IndexByteArrayOp_Int32 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b32  res args
  IndexByteArrayOp_Int64 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b64  res args
  IndexByteArrayOp_Word8 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b8  res args
  IndexByteArrayOp_Word16 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b16  res args
  IndexByteArrayOp_Word32 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b32  res args
  IndexByteArrayOp_Word64 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b64  res args

-- ReadXXXArray, identical to IndexXXXArray.

  ReadByteArrayOp_Char -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   (Just (mo_u_8ToWord platform)) b8 res args
  ReadByteArrayOp_WideChar -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   (Just (mo_u_32ToWord platform)) b32 res args
  ReadByteArrayOp_Int -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing (bWord platform) res args
  ReadByteArrayOp_Word -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing (bWord platform) res args
  ReadByteArrayOp_Addr -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing (bWord platform) res args
  ReadByteArrayOp_Float -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing f32 res args
  ReadByteArrayOp_Double -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing f64 res args
  ReadByteArrayOp_StablePtr -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing (bWord platform) res args
  ReadByteArrayOp_Int8 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b8  res args
  ReadByteArrayOp_Int16 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b16  res args
  ReadByteArrayOp_Int32 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b32  res args
  ReadByteArrayOp_Int64 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b64  res args
  ReadByteArrayOp_Word8 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b8  res args
  ReadByteArrayOp_Word16 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b16  res args
  ReadByteArrayOp_Word32 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b32  res args
  ReadByteArrayOp_Word64 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOp primop   Nothing b64  res args

-- IndexWord8ArrayAsXXX

  IndexByteArrayOp_Word8AsChar -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   (Just (mo_u_8ToWord platform)) b8 b8 res args
  IndexByteArrayOp_Word8AsWideChar -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   (Just (mo_u_32ToWord platform)) b32 b8 res args
  IndexByteArrayOp_Word8AsInt -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing (bWord platform) b8 res args
  IndexByteArrayOp_Word8AsWord -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing (bWord platform) b8 res args
  IndexByteArrayOp_Word8AsAddr -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing (bWord platform) b8 res args
  IndexByteArrayOp_Word8AsFloat -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing f32 b8 res args
  IndexByteArrayOp_Word8AsDouble -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing f64 b8 res args
  IndexByteArrayOp_Word8AsStablePtr -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing (bWord platform) b8 res args
  IndexByteArrayOp_Word8AsInt16 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b16 b8 res args
  IndexByteArrayOp_Word8AsInt32 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b32 b8 res args
  IndexByteArrayOp_Word8AsInt64 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b64 b8 res args
  IndexByteArrayOp_Word8AsWord16 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b16 b8 res args
  IndexByteArrayOp_Word8AsWord32 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b32 b8 res args
  IndexByteArrayOp_Word8AsWord64 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b64 b8 res args

-- ReadInt8ArrayAsXXX, identical to IndexInt8ArrayAsXXX

  ReadByteArrayOp_Word8AsChar -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   (Just (mo_u_8ToWord platform)) b8 b8 res args
  ReadByteArrayOp_Word8AsWideChar -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   (Just (mo_u_32ToWord platform)) b32 b8 res args
  ReadByteArrayOp_Word8AsInt -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing (bWord platform) b8 res args
  ReadByteArrayOp_Word8AsWord -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing (bWord platform) b8 res args
  ReadByteArrayOp_Word8AsAddr -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing (bWord platform) b8 res args
  ReadByteArrayOp_Word8AsFloat -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing f32 b8 res args
  ReadByteArrayOp_Word8AsDouble -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing f64 b8 res args
  ReadByteArrayOp_Word8AsStablePtr -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing (bWord platform) b8 res args
  ReadByteArrayOp_Word8AsInt16 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b16 b8 res args
  ReadByteArrayOp_Word8AsInt32 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b32 b8 res args
  ReadByteArrayOp_Word8AsInt64 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b64 b8 res args
  ReadByteArrayOp_Word8AsWord16 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b16 b8 res args
  ReadByteArrayOp_Word8AsWord32 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b32 b8 res args
  ReadByteArrayOp_Word8AsWord64 -> \args -> inlinePrimop $ \res ->
    doIndexByteArrayOpAs primop   Nothing b64 b8 res args

-- WriteXXXoffAddr

  WriteOffAddrOp_Char -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp (Just (mo_WordTo8 platform))  b8 res args
  WriteOffAddrOp_WideChar -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp (Just (mo_WordTo32 platform)) b32 res args
  WriteOffAddrOp_Int -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing (bWord platform) res args
  WriteOffAddrOp_Word -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing (bWord platform) res args
  WriteOffAddrOp_Addr -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing (bWord platform) res args
  WriteOffAddrOp_Float -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing f32 res args
  WriteOffAddrOp_Double -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing f64 res args
  WriteOffAddrOp_StablePtr -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing (bWord platform) res args
  WriteOffAddrOp_Int8 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Int16 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b16 res args
  WriteOffAddrOp_Int32 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b32 res args
  WriteOffAddrOp_Int64 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b64 res args
  WriteOffAddrOp_Word8 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b8 res args
  WriteOffAddrOp_Word16 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b16 res args
  WriteOffAddrOp_Word32 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b32 res args
  WriteOffAddrOp_Word64 -> \args -> inlinePrimop $ \res ->
    doWriteOffAddrOp Nothing b64 res args

-- WriteXXXArray

  WriteByteArrayOp_Char -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop (Just (mo_WordTo8 platform))  b8 res args
  WriteByteArrayOp_WideChar -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop (Just (mo_WordTo32 platform)) b32 res args
  WriteByteArrayOp_Int -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing (bWord platform) res args
  WriteByteArrayOp_Word -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing (bWord platform) res args
  WriteByteArrayOp_Addr -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing (bWord platform) res args
  WriteByteArrayOp_Float -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing f32 res args
  WriteByteArrayOp_Double -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing f64 res args
  WriteByteArrayOp_StablePtr -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing (bWord platform) res args
  WriteByteArrayOp_Int8 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Int16 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b16 res args
  WriteByteArrayOp_Int32 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b32 res args
  WriteByteArrayOp_Int64 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b64 res args
  WriteByteArrayOp_Word8 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8  res args
  WriteByteArrayOp_Word16 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b16 res args
  WriteByteArrayOp_Word32 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b32 res args
  WriteByteArrayOp_Word64 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b64 res args

-- WriteInt8ArrayAsXXX

  WriteByteArrayOp_Word8AsChar -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop (Just (mo_WordTo8 platform))  b8 res args
  WriteByteArrayOp_Word8AsWideChar -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop (Just (mo_WordTo32 platform)) b8 res args
  WriteByteArrayOp_Word8AsInt -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsWord -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsAddr -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsFloat -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsDouble -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsStablePtr -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsInt16 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsInt32 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsInt64 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsWord16 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsWord32 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args
  WriteByteArrayOp_Word8AsWord64 -> \args -> inlinePrimop $ \res ->
    doWriteByteArrayOp primop Nothing b8 res args

-- Copying and setting byte arrays
  CopyByteArrayOp -> \[src,src_off,dst,dst_off,n] -> inlinePrimop $ \[] ->
    doCopyByteArrayOp primop src src_off dst dst_off n
  CopyMutableByteArrayOp -> \[src,src_off,dst,dst_off,n] -> inlinePrimop $ \[] ->
    doCopyMutableByteArrayOp primop src src_off dst dst_off n
  CopyMutableByteArrayNonOverlappingOp -> \[src,src_off,dst,dst_off,n] -> inlinePrimop $ \[] ->
    doCopyMutableByteArrayNonOverlappingOp primop src src_off dst dst_off n
  CopyByteArrayToAddrOp -> \[src,src_off,dst,n] -> inlinePrimop $ \[] ->
    doCopyByteArrayToAddrOp primop src src_off dst n
  CopyMutableByteArrayToAddrOp -> \[src,src_off,dst,n] -> inlinePrimop $ \[] ->
    doCopyMutableByteArrayToAddrOp primop src src_off dst n
  CopyAddrToByteArrayOp -> \[src,dst,dst_off,n] -> inlinePrimop $ \[] ->
    doCopyAddrToByteArrayOp primop src dst dst_off n
  CopyAddrToAddrOp -> \[src,dst,n] -> inlinePrimop $ \[] ->
    doCopyAddrToAddrOp src dst n
  CopyAddrToAddrNonOverlappingOp -> \[src,dst,n] -> inlinePrimop $ \[] ->
    doCopyAddrToAddrNonOverlappingOp primop src dst n
  SetByteArrayOp -> \[ba,off,len,c] -> inlinePrimop $ \[] ->
    doSetByteArrayOp primop ba off len c
  SetAddrRangeOp -> \[dst,len,c] -> inlinePrimop $ \[] ->
    doSetAddrRangeOp dst len c

-- Comparing byte arrays
  CompareByteArraysOp -> \[ba1,ba1_off,ba2,ba2_off,n] -> inlinePrimop $ \[res] ->
    doCompareByteArraysOp primop res ba1 ba1_off ba2 ba2_off n

  BSwap16Op -> \[w] -> inlinePrimop $ \[res] ->
    emitBSwapCall res w W16
  BSwap32Op -> \[w] -> inlinePrimop $ \[res] ->
    emitBSwapCall res w W32
  BSwap64Op -> \[w] -> inlinePrimop $ \[res] ->
    emitBSwapCall res w W64
  BSwapOp -> \[w] -> inlinePrimop $ \[res] ->
    emitBSwapCall res w (wordWidth platform)

  BRev8Op -> \[w] -> inlinePrimop $ \[res] ->
    emitBRevCall res w W8
  BRev16Op -> \[w] -> inlinePrimop $ \[res] ->
    emitBRevCall res w W16
  BRev32Op -> \[w] -> inlinePrimop $ \[res] ->
    emitBRevCall res w W32
  BRev64Op -> \[w] -> inlinePrimop $ \[res] ->
    emitBRevCall res w W64
  BRevOp -> \[w] -> inlinePrimop $ \[res] ->
    emitBRevCall res w (wordWidth platform)

-- Population count
  PopCnt8Op -> \[w] -> inlinePrimop $ \[res] ->
    emitPopCntCall res w W8
  PopCnt16Op -> \[w] -> inlinePrimop $ \[res] ->
    emitPopCntCall res w W16
  PopCnt32Op -> \[w] -> inlinePrimop $ \[res] ->
    emitPopCntCall res w W32
  PopCnt64Op -> \[w] -> inlinePrimop $ \[res] ->
    emitPopCntCall res w W64
  PopCntOp -> \[w] -> inlinePrimop $ \[res] ->
    emitPopCntCall res w (wordWidth platform)

-- Parallel bit deposit
  Pdep8Op -> \[src, mask] -> inlinePrimop $ \[res] ->
    emitPdepCall res src mask W8
  Pdep16Op -> \[src, mask] -> inlinePrimop $ \[res] ->
    emitPdepCall res src mask W16
  Pdep32Op -> \[src, mask] -> inlinePrimop $ \[res] ->
    emitPdepCall res src mask W32
  Pdep64Op -> \[src, mask] -> inlinePrimop $ \[res] ->
    emitPdepCall res src mask W64
  PdepOp -> \[src, mask] -> inlinePrimop $ \[res] ->
    emitPdepCall res src mask (wordWidth platform)

-- Parallel bit extract
  Pext8Op -> \[src, mask] -> inlinePrimop $ \[res] ->
    emitPextCall res src mask W8
  Pext16Op -> \[src, mask] -> inlinePrimop $ \[res] ->
    emitPextCall res src mask W16
  Pext32Op -> \[src, mask] -> inlinePrimop $ \[res] ->
    emitPextCall res src mask W32
  Pext64Op -> \[src, mask] -> inlinePrimop $ \[res] ->
    emitPextCall res src mask W64
  PextOp -> \[src, mask] -> inlinePrimop $ \[res] ->
    emitPextCall res src mask (wordWidth platform)

-- count leading zeros
  Clz8Op -> \[w] -> inlinePrimop $ \[res] ->
    emitClzCall res w W8
  Clz16Op -> \[w] -> inlinePrimop $ \[res] ->
    emitClzCall res w W16
  Clz32Op -> \[w] -> inlinePrimop $ \[res] ->
    emitClzCall res w W32
  Clz64Op -> \[w] -> inlinePrimop $ \[res] ->
    emitClzCall res w W64
  ClzOp -> \[w] -> inlinePrimop $ \[res] ->
    emitClzCall res w (wordWidth platform)

-- count trailing zeros
  Ctz8Op -> \[w] -> inlinePrimop $ \[res] ->
    emitCtzCall res w W8
  Ctz16Op -> \[w] -> inlinePrimop $ \[res] ->
    emitCtzCall res w W16
  Ctz32Op -> \[w] -> inlinePrimop $ \[res] ->
    emitCtzCall res w W32
  Ctz64Op -> \[w] -> inlinePrimop $ \[res] ->
    emitCtzCall res w W64
  CtzOp -> \[w] -> inlinePrimop $ \[res] ->
    emitCtzCall res w (wordWidth platform)

-- Unsigned int to floating point conversions
  WordToFloatOp -> \[w] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_UF_Conv W32) [w]
  WordToDoubleOp -> \[w] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_UF_Conv W64) [w]

-- Atomic operations
  InterlockedExchange_Addr -> \[src, value] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_Xchg (wordWidth platform)) [src, value]
  InterlockedExchange_Word -> \[src, value] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_Xchg (wordWidth platform)) [src, value]

  FetchAddAddrOp_Word -> \[addr, n] -> inlinePrimop $ \[res] ->
    doAtomicAddrRMW res AMO_Add addr (bWord platform) n
  FetchSubAddrOp_Word -> \[addr, n] -> inlinePrimop $ \[res] ->
    doAtomicAddrRMW res AMO_Sub addr (bWord platform) n
  FetchAndAddrOp_Word -> \[addr, n] -> inlinePrimop $ \[res] ->
    doAtomicAddrRMW res AMO_And addr (bWord platform) n
  FetchNandAddrOp_Word -> \[addr, n] -> inlinePrimop $ \[res] ->
    doAtomicAddrRMW res AMO_Nand addr (bWord platform) n
  FetchOrAddrOp_Word -> \[addr, n] -> inlinePrimop $ \[res] ->
    doAtomicAddrRMW res AMO_Or addr (bWord platform) n
  FetchXorAddrOp_Word -> \[addr, n] -> inlinePrimop $ \[res] ->
    doAtomicAddrRMW res AMO_Xor addr (bWord platform) n

  AtomicReadAddrOp_Word -> \[addr] -> inlinePrimop $ \[res] ->
    doAtomicReadAddr res addr (bWord platform)
  AtomicWriteAddrOp_Word -> \[addr, val] -> inlinePrimop $ \[] ->
    doAtomicWriteAddr addr (bWord platform) val

  CasAddrOp_Addr -> \[dst, expected, new] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_Cmpxchg (wordWidth platform)) [dst, expected, new]
  CasAddrOp_Word -> \[dst, expected, new] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_Cmpxchg (wordWidth platform)) [dst, expected, new]
  CasAddrOp_Word8 -> \[dst, expected, new] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_Cmpxchg W8) [dst, expected, new]
  CasAddrOp_Word16 -> \[dst, expected, new] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_Cmpxchg W16) [dst, expected, new]
  CasAddrOp_Word32 -> \[dst, expected, new] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_Cmpxchg W32) [dst, expected, new]
  CasAddrOp_Word64 -> \[dst, expected, new] -> inlinePrimop $ \[res] ->
    emitPrimCall [res] (MO_Cmpxchg W64) [dst, expected, new]

-- SIMD primops
  (VecBroadcastOp vcat n w) -> \[e] -> inlinePrimop $ \[res] -> do
    checkVecCompatibility cfg vcat n w
    doVecBroadcastOp ty e res
   where

    ty :: CmmType
    ty = vecCmmType vcat n w

  (VecPackOp vcat n w) -> \es -> inlinePrimop $ \[res] -> do
    checkVecCompatibility cfg vcat n w
    when (es `lengthIsNot` n) $
        panic "emitPrimOp: VecPackOp has wrong number of arguments"
    doVecPackOp ty es res
   where
    ty :: CmmType
    ty = vecCmmType vcat n w

  (VecUnpackOp vcat n w) -> \[arg] -> inlinePrimop $ \res -> do
    checkVecCompatibility cfg vcat n w
    when (res `lengthIsNot` n) $
        panic "emitPrimOp: VecUnpackOp has wrong number of results"
    doVecUnpackOp ty arg res
   where
    ty :: CmmType
    ty = vecCmmType vcat n w

  (VecInsertOp vcat n w) -> \[v,e,i] -> inlinePrimop $ \[res] -> do
    checkVecCompatibility cfg vcat n w
    doVecInsertOp ty v e i res
   where
    ty :: CmmType
    ty = vecCmmType vcat n w

  (VecIndexByteArrayOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doIndexByteArrayOp primop Nothing ty res0 args
   where
    ty :: CmmType
    ty = vecCmmType vcat n w

  (VecReadByteArrayOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doIndexByteArrayOp primop Nothing ty res0 args
   where
    ty :: CmmType
    ty = vecCmmType vcat n w

  (VecWriteByteArrayOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doWriteByteArrayOp primop Nothing ty res0 args
   where
    ty :: CmmType
    ty = vecCmmType vcat n w

  (VecIndexOffAddrOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doIndexOffAddrOp Nothing ty res0 args
   where
    ty :: CmmType
    ty = vecCmmType vcat n w

  (VecReadOffAddrOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doIndexOffAddrOp Nothing ty res0 args
   where
    ty :: CmmType
    ty = vecCmmType vcat n w

  (VecWriteOffAddrOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doWriteOffAddrOp Nothing ty res0 args
   where
    ty :: CmmType
    ty = vecCmmType vcat n w

  (VecIndexScalarByteArrayOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doIndexByteArrayOpAs primop Nothing vecty ty res0 args
   where
    vecty :: CmmType
    vecty = vecCmmType vcat n w

    ty :: CmmType
    ty = vecCmmCat vcat w

  (VecReadScalarByteArrayOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doIndexByteArrayOpAs primop Nothing vecty ty res0 args
   where
    vecty :: CmmType
    vecty = vecCmmType vcat n w

    ty :: CmmType
    ty = vecCmmCat vcat w

  (VecWriteScalarByteArrayOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doWriteByteArrayOp primop Nothing ty res0 args
   where
    ty :: CmmType
    ty = vecCmmCat vcat w

  (VecIndexScalarOffAddrOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doIndexOffAddrOpAs Nothing vecty ty res0 args
   where
    vecty :: CmmType
    vecty = vecCmmType vcat n w

    ty :: CmmType
    ty = vecCmmCat vcat w

  (VecReadScalarOffAddrOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doIndexOffAddrOpAs Nothing vecty ty res0 args
   where
    vecty :: CmmType
    vecty = vecCmmType vcat n w

    ty :: CmmType
    ty = vecCmmCat vcat w

  (VecWriteScalarOffAddrOp vcat n w) -> \args -> inlinePrimop $ \res0 -> do
    checkVecCompatibility cfg vcat n w
    doWriteOffAddrOp Nothing ty res0 args
   where
    ty :: CmmType
    ty = vecCmmCat vcat w

  VecShuffleOp vcat n w -> \ args -> inlinePrimop $ \ [res] -> do
    checkVecCompatibility cfg vcat n w
    doShuffleOp (vecCmmType vcat n w) args res

-- Prefetch
  PrefetchByteArrayOp3         -> \args -> inlinePrimop $ \[] ->
    doPrefetchByteArrayOp 3  args
  PrefetchMutableByteArrayOp3  -> \args -> inlinePrimop $ \[] ->
    doPrefetchMutableByteArrayOp 3  args
  PrefetchAddrOp3              -> \args -> inlinePrimop $ \[] ->
    doPrefetchAddrOp  3  args
  PrefetchValueOp3             -> \args -> inlinePrimop $ \[] ->
    doPrefetchValueOp 3 args

  PrefetchByteArrayOp2         -> \args -> inlinePrimop $ \[] ->
    doPrefetchByteArrayOp 2  args
  PrefetchMutableByteArrayOp2  -> \args -> inlinePrimop $ \[] ->
    doPrefetchMutableByteArrayOp 2  args
  PrefetchAddrOp2              -> \args -> inlinePrimop $ \[] ->
    doPrefetchAddrOp 2  args
  PrefetchValueOp2             -> \args -> inlinePrimop $ \[] ->
    doPrefetchValueOp 2 args
  PrefetchByteArrayOp1         -> \args -> inlinePrimop $ \[] ->
    doPrefetchByteArrayOp 1  args
  PrefetchMutableByteArrayOp1  -> \args -> inlinePrimop $ \[] ->
    doPrefetchMutableByteArrayOp 1  args
  PrefetchAddrOp1              -> \args -> inlinePrimop $ \[] ->
    doPrefetchAddrOp 1  args
  PrefetchValueOp1             -> \args -> inlinePrimop $ \[] ->
    doPrefetchValueOp 1 args

  PrefetchByteArrayOp0         -> \args -> inlinePrimop $ \[] ->
    doPrefetchByteArrayOp 0  args
  PrefetchMutableByteArrayOp0  -> \args -> inlinePrimop $ \[] ->
    doPrefetchMutableByteArrayOp 0  args
  PrefetchAddrOp0              -> \args -> inlinePrimop $ \[] ->
    doPrefetchAddrOp 0  args
  PrefetchValueOp0             -> \args -> inlinePrimop $ \[] ->
    doPrefetchValueOp 0 args

-- Atomic read-modify-write
  FetchAddByteArrayOp_Int -> \[mba, ix, n] -> inlinePrimop $ \[res] ->
    doAtomicByteArrayRMW primop res AMO_Add mba ix (bWord platform) n
  FetchSubByteArrayOp_Int -> \[mba, ix, n] -> inlinePrimop $ \[res] ->
    doAtomicByteArrayRMW primop res AMO_Sub mba ix (bWord platform) n
  FetchAndByteArrayOp_Int -> \[mba, ix, n] -> inlinePrimop $ \[res] ->
    doAtomicByteArrayRMW primop res AMO_And mba ix (bWord platform) n
  FetchNandByteArrayOp_Int -> \[mba, ix, n] -> inlinePrimop $ \[res] ->
    doAtomicByteArrayRMW primop res AMO_Nand mba ix (bWord platform) n
  FetchOrByteArrayOp_Int -> \[mba, ix, n] -> inlinePrimop $ \[res] ->
    doAtomicByteArrayRMW primop res AMO_Or mba ix (bWord platform) n
  FetchXorByteArrayOp_Int -> \[mba, ix, n] -> inlinePrimop $ \[res] ->
    doAtomicByteArrayRMW primop res AMO_Xor mba ix (bWord platform) n
  AtomicReadByteArrayOp_Int -> \[mba, ix] -> inlinePrimop $ \[res] ->
    doAtomicReadByteArray primop res mba ix (bWord platform)
  AtomicWriteByteArrayOp_Int -> \[mba, ix, val] -> inlinePrimop $ \[] ->
    doAtomicWriteByteArray primop mba ix (bWord platform) val
  CasByteArrayOp_Int -> \[mba, ix, old, new] -> inlinePrimop $ \[res] ->
    doCasByteArray primop res mba ix (bWord platform) old new
  CasByteArrayOp_Int8 -> \[mba, ix, old, new] -> inlinePrimop $ \[res] ->
    doCasByteArray primop res mba ix b8 old new
  CasByteArrayOp_Int16 -> \[mba, ix, old, new] -> inlinePrimop $ \[res] ->
    doCasByteArray primop res mba ix b16 old new
  CasByteArrayOp_Int32 -> \[mba, ix, old, new] -> inlinePrimop $ \[res] ->
    doCasByteArray primop res mba ix b32 old new
  CasByteArrayOp_Int64 -> \[mba, ix, old, new] -> inlinePrimop $ \[res] ->
    doCasByteArray primop res mba ix b64 old new

-- The rest just translate straightforwardly

  Int8ToWord8Op   -> \args -> opNop args
  Word8ToInt8Op   -> \args -> opNop args
  Int16ToWord16Op -> \args -> opNop args
  Word16ToInt16Op -> \args -> opNop args
  Int32ToWord32Op -> \args -> opNop args
  Word32ToInt32Op -> \args -> opNop args
  Int64ToWord64Op -> \args -> opNop args
  Word64ToInt64Op -> \args -> opNop args
  IntToWordOp     -> \args -> opNop args
  WordToIntOp     -> \args -> opNop args
  IntToAddrOp     -> \args -> opNop args
  AddrToIntOp     -> \args -> opNop args
  ChrOp           -> \args -> opNop args  -- Int# and Char# are rep'd the same
  OrdOp           -> \args -> opNop args

  Narrow8IntOp   -> \args -> opNarrow args (MO_SS_Conv, W8)
  Narrow16IntOp  -> \args -> opNarrow args (MO_SS_Conv, W16)
  Narrow32IntOp  -> \args -> opNarrow args (MO_SS_Conv, W32)
  Narrow8WordOp  -> \args -> opNarrow args (MO_UU_Conv, W8)
  Narrow16WordOp -> \args -> opNarrow args (MO_UU_Conv, W16)
  Narrow32WordOp -> \args -> opNarrow args (MO_UU_Conv, W32)

  DoublePowerOp  -> opCallish MO_F64_Pwr
  DoubleSinOp    -> opCallish MO_F64_Sin
  DoubleCosOp    -> opCallish MO_F64_Cos
  DoubleTanOp    -> opCallish MO_F64_Tan
  DoubleSinhOp   -> opCallish MO_F64_Sinh
  DoubleCoshOp   -> opCallish MO_F64_Cosh
  DoubleTanhOp   -> opCallish MO_F64_Tanh
  DoubleAsinOp   -> opCallish MO_F64_Asin
  DoubleAcosOp   -> opCallish MO_F64_Acos
  DoubleAtanOp   -> opCallish MO_F64_Atan
  DoubleAsinhOp  -> opCallish MO_F64_Asinh
  DoubleAcoshOp  -> opCallish MO_F64_Acosh
  DoubleAtanhOp  -> opCallish MO_F64_Atanh
  DoubleLogOp    -> opCallish MO_F64_Log
  DoubleLog1POp  -> opCallish MO_F64_Log1P
  DoubleExpOp    -> opCallish MO_F64_Exp
  DoubleExpM1Op  -> opCallish MO_F64_ExpM1
  DoubleSqrtOp   -> opCallish MO_F64_Sqrt
  DoubleFabsOp   -> opCallish MO_F64_Fabs

  FloatPowerOp   -> opCallish MO_F32_Pwr
  FloatSinOp     -> opCallish MO_F32_Sin
  FloatCosOp     -> opCallish MO_F32_Cos
  FloatTanOp     -> opCallish MO_F32_Tan
  FloatSinhOp    -> opCallish MO_F32_Sinh
  FloatCoshOp    -> opCallish MO_F32_Cosh
  FloatTanhOp    -> opCallish MO_F32_Tanh
  FloatAsinOp    -> opCallish MO_F32_Asin
  FloatAcosOp    -> opCallish MO_F32_Acos
  FloatAtanOp    -> opCallish MO_F32_Atan
  FloatAsinhOp   -> opCallish MO_F32_Asinh
  FloatAcoshOp   -> opCallish MO_F32_Acosh
  FloatAtanhOp   -> opCallish MO_F32_Atanh
  FloatLogOp     -> opCallish MO_F32_Log
  FloatLog1POp   -> opCallish MO_F32_Log1P
  FloatExpOp     -> opCallish MO_F32_Exp
  FloatExpM1Op   -> opCallish MO_F32_ExpM1
  FloatSqrtOp    -> opCallish MO_F32_Sqrt
  FloatFabsOp    -> opCallish MO_F32_Fabs

-- Native word signless ops

  IntAddOp       -> opTranslate (mo_wordAdd platform)
  IntSubOp       -> opTranslate (mo_wordSub platform)
  WordAddOp      -> opTranslate (mo_wordAdd platform)
  WordSubOp      -> opTranslate (mo_wordSub platform)
  AddrAddOp      -> opTranslate (mo_wordAdd platform)
  AddrSubOp      -> opTranslate (mo_wordSub platform)

  IntEqOp        -> opTranslate (mo_wordEq platform)
  IntNeOp        -> opTranslate (mo_wordNe platform)
  WordEqOp       -> opTranslate (mo_wordEq platform)
  WordNeOp       -> opTranslate (mo_wordNe platform)
  AddrEqOp       -> opTranslate (mo_wordEq platform)
  AddrNeOp       -> opTranslate (mo_wordNe platform)

  WordAndOp      -> opTranslate (mo_wordAnd platform)
  WordOrOp       -> opTranslate (mo_wordOr platform)
  WordXorOp      -> opTranslate (mo_wordXor platform)
  WordNotOp      -> opTranslate (mo_wordNot platform)
  WordSllOp      -> opTranslate (mo_wordShl platform)
  WordSrlOp      -> opTranslate (mo_wordUShr platform)

  AddrRemOp      -> opTranslate (mo_wordURem platform)

-- Native word signed ops

  IntMulOp        -> opTranslate (mo_wordMul platform)
  IntMulMayOfloOp -> opTranslate (MO_S_MulMayOflo (wordWidth platform))
  IntQuotOp       -> opTranslate (mo_wordSQuot platform)
  IntRemOp        -> opTranslate (mo_wordSRem platform)
  IntNegOp        -> opTranslate (mo_wordSNeg platform)

  IntGeOp        -> opTranslate (mo_wordSGe platform)
  IntLeOp        -> opTranslate (mo_wordSLe platform)
  IntGtOp        -> opTranslate (mo_wordSGt platform)
  IntLtOp        -> opTranslate (mo_wordSLt platform)

  IntAndOp       -> opTranslate (mo_wordAnd platform)
  IntOrOp        -> opTranslate (mo_wordOr platform)
  IntXorOp       -> opTranslate (mo_wordXor platform)
  IntNotOp       -> opTranslate (mo_wordNot platform)
  IntSllOp       -> opTranslate (mo_wordShl platform)
  IntSraOp       -> opTranslate (mo_wordSShr platform)
  IntSrlOp       -> opTranslate (mo_wordUShr platform)

-- Native word unsigned ops

  WordGeOp       -> opTranslate (mo_wordUGe platform)
  WordLeOp       -> opTranslate (mo_wordULe platform)
  WordGtOp       -> opTranslate (mo_wordUGt platform)
  WordLtOp       -> opTranslate (mo_wordULt platform)

  WordMulOp      -> opTranslate (mo_wordMul platform)
  WordQuotOp     -> opTranslate (mo_wordUQuot platform)
  WordRemOp      -> opTranslate (mo_wordURem platform)

  AddrGeOp       -> opTranslate (mo_wordUGe platform)
  AddrLeOp       -> opTranslate (mo_wordULe platform)
  AddrGtOp       -> opTranslate (mo_wordUGt platform)
  AddrLtOp       -> opTranslate (mo_wordULt platform)

-- Int8# signed ops

  Int8ToIntOp    -> opTranslate (MO_SS_Conv W8 (wordWidth platform))
  IntToInt8Op    -> opTranslate (MO_SS_Conv (wordWidth platform) W8)
  Int8NegOp      -> opTranslate (MO_S_Neg W8)
  Int8AddOp      -> opTranslate (MO_Add W8)
  Int8SubOp      -> opTranslate (MO_Sub W8)
  Int8MulOp      -> opTranslate (MO_Mul W8)
  Int8QuotOp     -> opTranslate (MO_S_Quot W8)
  Int8RemOp      -> opTranslate (MO_S_Rem W8)

  Int8SllOp     -> opTranslate (MO_Shl W8)
  Int8SraOp     -> opTranslate (MO_S_Shr W8)
  Int8SrlOp     -> opTranslate (MO_U_Shr W8)

  Int8EqOp       -> opTranslate (MO_Eq W8)
  Int8GeOp       -> opTranslate (MO_S_Ge W8)
  Int8GtOp       -> opTranslate (MO_S_Gt W8)
  Int8LeOp       -> opTranslate (MO_S_Le W8)
  Int8LtOp       -> opTranslate (MO_S_Lt W8)
  Int8NeOp       -> opTranslate (MO_Ne W8)

-- Word8# unsigned ops

  Word8ToWordOp  -> opTranslate (MO_UU_Conv W8 (wordWidth platform))
  WordToWord8Op  -> opTranslate (MO_UU_Conv (wordWidth platform) W8)
  Word8AddOp     -> opTranslate (MO_Add W8)
  Word8SubOp     -> opTranslate (MO_Sub W8)
  Word8MulOp     -> opTranslate (MO_Mul W8)
  Word8QuotOp    -> opTranslate (MO_U_Quot W8)
  Word8RemOp     -> opTranslate (MO_U_Rem W8)

  Word8AndOp    -> opTranslate (MO_And W8)
  Word8OrOp     -> opTranslate (MO_Or W8)
  Word8XorOp    -> opTranslate (MO_Xor W8)
  Word8NotOp    -> opTranslate (MO_Not W8)
  Word8SllOp    -> opTranslate (MO_Shl W8)
  Word8SrlOp    -> opTranslate (MO_U_Shr W8)

  Word8EqOp      -> opTranslate (MO_Eq W8)
  Word8GeOp      -> opTranslate (MO_U_Ge W8)
  Word8GtOp      -> opTranslate (MO_U_Gt W8)
  Word8LeOp      -> opTranslate (MO_U_Le W8)
  Word8LtOp      -> opTranslate (MO_U_Lt W8)
  Word8NeOp      -> opTranslate (MO_Ne W8)

-- Int16# signed ops

  Int16ToIntOp   -> opTranslate (MO_SS_Conv W16 (wordWidth platform))
  IntToInt16Op   -> opTranslate (MO_SS_Conv (wordWidth platform) W16)
  Int16NegOp     -> opTranslate (MO_S_Neg W16)
  Int16AddOp     -> opTranslate (MO_Add W16)
  Int16SubOp     -> opTranslate (MO_Sub W16)
  Int16MulOp     -> opTranslate (MO_Mul W16)
  Int16QuotOp    -> opTranslate (MO_S_Quot W16)
  Int16RemOp     -> opTranslate (MO_S_Rem W16)

  Int16SllOp     -> opTranslate (MO_Shl W16)
  Int16SraOp     -> opTranslate (MO_S_Shr W16)
  Int16SrlOp     -> opTranslate (MO_U_Shr W16)

  Int16EqOp      -> opTranslate (MO_Eq W16)
  Int16GeOp      -> opTranslate (MO_S_Ge W16)
  Int16GtOp      -> opTranslate (MO_S_Gt W16)
  Int16LeOp      -> opTranslate (MO_S_Le W16)
  Int16LtOp      -> opTranslate (MO_S_Lt W16)
  Int16NeOp      -> opTranslate (MO_Ne W16)

-- Word16# unsigned ops

  Word16ToWordOp -> opTranslate (MO_UU_Conv W16 (wordWidth platform))
  WordToWord16Op -> opTranslate (MO_UU_Conv (wordWidth platform) W16)
  Word16AddOp    -> opTranslate (MO_Add W16)
  Word16SubOp    -> opTranslate (MO_Sub W16)
  Word16MulOp    -> opTranslate (MO_Mul W16)
  Word16QuotOp   -> opTranslate (MO_U_Quot W16)
  Word16RemOp    -> opTranslate (MO_U_Rem W16)

  Word16AndOp    -> opTranslate (MO_And W16)
  Word16OrOp     -> opTranslate (MO_Or W16)
  Word16XorOp    -> opTranslate (MO_Xor W16)
  Word16NotOp    -> opTranslate (MO_Not W16)
  Word16SllOp    -> opTranslate (MO_Shl W16)
  Word16SrlOp    -> opTranslate (MO_U_Shr W16)

  Word16EqOp     -> opTranslate (MO_Eq W16)
  Word16GeOp     -> opTranslate (MO_U_Ge W16)
  Word16GtOp     -> opTranslate (MO_U_Gt W16)
  Word16LeOp     -> opTranslate (MO_U_Le W16)
  Word16LtOp     -> opTranslate (MO_U_Lt W16)
  Word16NeOp     -> opTranslate (MO_Ne W16)

-- Int32# signed ops

  Int32ToIntOp   -> opTranslate (MO_SS_Conv W32 (wordWidth platform))
  IntToInt32Op   -> opTranslate (MO_SS_Conv (wordWidth platform) W32)
  Int32NegOp     -> opTranslate (MO_S_Neg W32)
  Int32AddOp     -> opTranslate (MO_Add W32)
  Int32SubOp     -> opTranslate (MO_Sub W32)
  Int32MulOp     -> opTranslate (MO_Mul W32)
  Int32QuotOp    -> opTranslate (MO_S_Quot W32)
  Int32RemOp     -> opTranslate (MO_S_Rem W32)

  Int32SllOp     -> opTranslate (MO_Shl W32)
  Int32SraOp     -> opTranslate (MO_S_Shr W32)
  Int32SrlOp     -> opTranslate (MO_U_Shr W32)

  Int32EqOp      -> opTranslate (MO_Eq W32)
  Int32GeOp      -> opTranslate (MO_S_Ge W32)
  Int32GtOp      -> opTranslate (MO_S_Gt W32)
  Int32LeOp      -> opTranslate (MO_S_Le W32)
  Int32LtOp      -> opTranslate (MO_S_Lt W32)
  Int32NeOp      -> opTranslate (MO_Ne W32)

-- Word32# unsigned ops

  Word32ToWordOp -> opTranslate (MO_UU_Conv W32 (wordWidth platform))
  WordToWord32Op -> opTranslate (MO_UU_Conv (wordWidth platform) W32)
  Word32AddOp    -> opTranslate (MO_Add W32)
  Word32SubOp    -> opTranslate (MO_Sub W32)
  Word32MulOp    -> opTranslate (MO_Mul W32)
  Word32QuotOp   -> opTranslate (MO_U_Quot W32)
  Word32RemOp    -> opTranslate (MO_U_Rem W32)

  Word32AndOp    -> opTranslate (MO_And W32)
  Word32OrOp     -> opTranslate (MO_Or W32)
  Word32XorOp    -> opTranslate (MO_Xor W32)
  Word32NotOp    -> opTranslate (MO_Not W32)
  Word32SllOp    -> opTranslate (MO_Shl W32)
  Word32SrlOp    -> opTranslate (MO_U_Shr W32)

  Word32EqOp     -> opTranslate (MO_Eq W32)
  Word32GeOp     -> opTranslate (MO_U_Ge W32)
  Word32GtOp     -> opTranslate (MO_U_Gt W32)
  Word32LeOp     -> opTranslate (MO_U_Le W32)
  Word32LtOp     -> opTranslate (MO_U_Lt W32)
  Word32NeOp     -> opTranslate (MO_Ne W32)

-- Int64# signed ops

  Int64ToIntOp   -> opTranslate64 (MO_SS_Conv W64 (wordWidth platform)) MO_I64_ToI
  IntToInt64Op   -> opTranslate64 (MO_SS_Conv (wordWidth platform) W64) MO_I64_FromI
  Int64NegOp     -> opTranslate64 (MO_S_Neg  W64) MO_x64_Neg
  Int64AddOp     -> opTranslate64 (MO_Add    W64) MO_x64_Add
  Int64SubOp     -> opTranslate64 (MO_Sub    W64) MO_x64_Sub
  Int64MulOp     -> opTranslate64 (MO_Mul    W64) MO_x64_Mul
  Int64QuotOp
    | allowQuot64 -> opTranslate (MO_S_Quot W64)
    | otherwise   -> opCallish MO_I64_Quot
  Int64RemOp
    | allowQuot64 -> opTranslate (MO_S_Rem W64)
    | otherwise   -> opCallish MO_I64_Rem

  Int64SllOp     -> opTranslate64 (MO_Shl   W64) MO_x64_Shl
  Int64SraOp     -> opTranslate64 (MO_S_Shr W64) MO_I64_Shr
  Int64SrlOp     -> opTranslate64 (MO_U_Shr W64) MO_W64_Shr

  Int64EqOp      -> opTranslate64 (MO_Eq   W64)  MO_x64_Eq
  Int64GeOp      -> opTranslate64 (MO_S_Ge W64)  MO_I64_Ge
  Int64GtOp      -> opTranslate64 (MO_S_Gt W64)  MO_I64_Gt
  Int64LeOp      -> opTranslate64 (MO_S_Le W64)  MO_I64_Le
  Int64LtOp      -> opTranslate64 (MO_S_Lt W64)  MO_I64_Lt
  Int64NeOp      -> opTranslate64 (MO_Ne   W64)  MO_x64_Ne

-- Word64# unsigned ops

  Word64ToWordOp -> opTranslate64 (MO_UU_Conv W64 (wordWidth platform)) MO_W64_ToW
  WordToWord64Op -> opTranslate64 (MO_UU_Conv (wordWidth platform) W64) MO_W64_FromW
  Word64AddOp    -> opTranslate64 (MO_Add    W64) MO_x64_Add
  Word64SubOp    -> opTranslate64 (MO_Sub    W64) MO_x64_Sub
  Word64MulOp    -> opTranslate64 (MO_Mul    W64) MO_x64_Mul
  Word64QuotOp
    | allowQuot64 -> opTranslate (MO_U_Quot W64)
    | otherwise   -> opCallish   MO_W64_Quot
  Word64RemOp
    | allowQuot64 -> opTranslate (MO_U_Rem W64)
    | otherwise   -> opCallish   MO_W64_Rem

  Word64AndOp    -> opTranslate64 (MO_And   W64) MO_x64_And
  Word64OrOp     -> opTranslate64 (MO_Or    W64) MO_x64_Or
  Word64XorOp    -> opTranslate64 (MO_Xor   W64) MO_x64_Xor
  Word64NotOp    -> opTranslate64 (MO_Not   W64) MO_x64_Not
  Word64SllOp    -> opTranslate64 (MO_Shl   W64) MO_x64_Shl
  Word64SrlOp    -> opTranslate64 (MO_U_Shr W64) MO_W64_Shr

  Word64EqOp     -> opTranslate64 (MO_Eq   W64)  MO_x64_Eq
  Word64GeOp     -> opTranslate64 (MO_U_Ge W64)  MO_W64_Ge
  Word64GtOp     -> opTranslate64 (MO_U_Gt W64)  MO_W64_Gt
  Word64LeOp     -> opTranslate64 (MO_U_Le W64)  MO_W64_Le
  Word64LtOp     -> opTranslate64 (MO_U_Lt W64)  MO_W64_Lt
  Word64NeOp     -> opTranslate64 (MO_Ne   W64)  MO_x64_Ne

-- Char# ops

  CharEqOp       -> opTranslate (MO_Eq (wordWidth platform))
  CharNeOp       -> opTranslate (MO_Ne (wordWidth platform))
  CharGeOp       -> opTranslate (MO_U_Ge (wordWidth platform))
  CharLeOp       -> opTranslate (MO_U_Le (wordWidth platform))
  CharGtOp       -> opTranslate (MO_U_Gt (wordWidth platform))
  CharLtOp       -> opTranslate (MO_U_Lt (wordWidth platform))

-- Double ops

  DoubleEqOp     -> opTranslate (MO_F_Eq W64)
  DoubleNeOp     -> opTranslate (MO_F_Ne W64)
  DoubleGeOp     -> opTranslate (MO_F_Ge W64)
  DoubleLeOp     -> opTranslate (MO_F_Le W64)
  DoubleGtOp     -> opTranslate (MO_F_Gt W64)
  DoubleLtOp     -> opTranslate (MO_F_Lt W64)

  DoubleMinOp     -> opTranslate (MO_F_Min W64)
  DoubleMaxOp     -> opTranslate (MO_F_Max W64)

  DoubleAddOp    -> opTranslate (MO_F_Add W64)
  DoubleSubOp    -> opTranslate (MO_F_Sub W64)
  DoubleMulOp    -> opTranslate (MO_F_Mul W64)
  DoubleDivOp    -> opTranslate (MO_F_Quot W64)
  DoubleNegOp    -> opTranslate (MO_F_Neg W64)

  DoubleFMAdd    -> fmaOp FMAdd  1 W64
  DoubleFMSub    -> fmaOp FMSub  1 W64
  DoubleFNMAdd   -> fmaOp FNMAdd 1 W64
  DoubleFNMSub   -> fmaOp FNMSub 1 W64

-- Float ops

  FloatEqOp     -> opTranslate (MO_F_Eq W32)
  FloatNeOp     -> opTranslate (MO_F_Ne W32)
  FloatGeOp     -> opTranslate (MO_F_Ge W32)
  FloatLeOp     -> opTranslate (MO_F_Le W32)
  FloatGtOp     -> opTranslate (MO_F_Gt W32)
  FloatLtOp     -> opTranslate (MO_F_Lt W32)

  FloatAddOp    -> opTranslate (MO_F_Add  W32)
  FloatSubOp    -> opTranslate (MO_F_Sub  W32)
  FloatMulOp    -> opTranslate (MO_F_Mul  W32)
  FloatDivOp    -> opTranslate (MO_F_Quot W32)
  FloatNegOp    -> opTranslate (MO_F_Neg  W32)

  FloatFMAdd    -> fmaOp FMAdd  1 W32
  FloatFMSub    -> fmaOp FMSub  1 W32
  FloatFNMAdd   -> fmaOp FNMAdd 1 W32
  FloatFNMSub   -> fmaOp FNMSub 1 W32

  FloatMinOp    -> opTranslate (MO_F_Min W32)
  FloatMaxOp    -> opTranslate (MO_F_Max W32)

-- Vector ops

  (VecAddOp  FloatVec n w) -> opTranslate (MO_VF_Add  n w)
  (VecSubOp  FloatVec n w) -> opTranslate (MO_VF_Sub  n w)
  (VecMulOp  FloatVec n w) -> opTranslate (MO_VF_Mul  n w)
  (VecDivOp  FloatVec n w) -> opTranslate (MO_VF_Quot n w)
  (VecQuotOp FloatVec _ _) -> \_ -> panic "unsupported primop"
  (VecRemOp  FloatVec _ _) -> \_ -> panic "unsupported primop"
  (VecNegOp  FloatVec n w) -> opTranslate (MO_VF_Neg  n w)
  (VecAbsOp  FloatVec n w) -> opTranslate (MO_VF_Abs  n w)
  (VecSqrtOp FloatVec n w) -> opTranslate (MO_VF_Sqrt n w)
  (VecMinOp  FloatVec n w) -> opTranslate (MO_VF_Min  n w)
  (VecMaxOp  FloatVec n w) -> opTranslate (MO_VF_Max  n w)

  (VecAddOp  IntVec n w) -> opTranslate (MO_V_Add   n w)
  (VecSubOp  IntVec n w) -> opTranslate (MO_V_Sub   n w)
  (VecMulOp  IntVec n w) -> opTranslate (MO_V_Mul   n w)
  (VecDivOp  IntVec _ _) -> \_ -> panic "unsupported primop"
  (VecQuotOp IntVec n w) -> opCallish (MO_VS_Quot n w)
  (VecRemOp  IntVec n w) -> opCallish (MO_VS_Rem n w)
  (VecNegOp  IntVec n w) -> opTranslate (MO_VS_Neg  n w)
  (VecAbsOp  IntVec n w) -> opTranslate (MO_VS_Abs  n w)
  (VecSqrtOp IntVec _ _) -> \_ -> panic "unsupported primop"
  (VecMinOp  IntVec 2 W64)
    | not allowIntWord64X2MinMax -> opCallish MO_I64X2_Min
  (VecMinOp  IntVec n w) -> opTranslate (MO_VS_Min  n w)
  (VecMaxOp  IntVec 2 W64)
    | not allowIntWord64X2MinMax -> opCallish MO_I64X2_Max
  (VecMaxOp  IntVec n w) -> opTranslate (MO_VS_Max  n w)

  (VecAddOp  WordVec n w) -> opTranslate (MO_V_Add   n w)
  (VecSubOp  WordVec n w) -> opTranslate (MO_V_Sub   n w)
  (VecMulOp  WordVec n w) -> opTranslate (MO_V_Mul   n w)
  (VecDivOp  WordVec _ _) -> \_ -> panic "unsupported primop"
  (VecQuotOp WordVec n w) -> opCallish (MO_VU_Quot n w)
  (VecRemOp  WordVec n w) -> opCallish (MO_VU_Rem n w)
  (VecNegOp  WordVec _ _) -> \_ -> panic "unsupported primop"
  (VecAbsOp  WordVec _ _) -> \_ -> panic "unsupported primop"
  (VecSqrtOp WordVec _ _) -> \_ -> panic "unsupported primop"
  (VecMinOp  WordVec 2 W64)
    | not allowIntWord64X2MinMax -> opCallish MO_W64X2_Min
  (VecMinOp  WordVec n w) -> opTranslate (MO_VU_Min  n w)
  (VecMaxOp  WordVec 2 W64)
    | not allowIntWord64X2MinMax -> opCallish MO_W64X2_Max
  (VecMaxOp  WordVec n w) -> opTranslate (MO_VU_Max  n w)

  -- Vector bitwise instructions
  -- On floats, ANDPS-like
  (VecAndOp  FloatVec n w) -> opTranslate (MO_VF_And n w)
  (VecOrOp   FloatVec n w) -> opTranslate (MO_VF_Or  n w)
  (VecXorOp  FloatVec n w) -> opTranslate (MO_VF_Xor n w)
  -- On integer, PAND-like
  (VecAndOp  _ n w) -> opTranslate (MO_V_And n w)
  (VecOrOp   _ n w) -> opTranslate (MO_V_Or  n w)
  (VecXorOp  _ n w) -> opTranslate (MO_V_Xor n w)

  -- Vector FMA instructions
  VecFMAdd  _ n w -> fmaOp FMAdd  n w
  VecFMSub  _ n w -> fmaOp FMSub  n w
  VecFNMAdd _ n w -> fmaOp FNMAdd n w
  VecFNMSub _ n w -> fmaOp FNMSub n w

-- Conversions

  IntToDoubleOp   -> opTranslate (MO_SF_Round (wordWidth platform) W64)
  DoubleToIntOp   -> opTranslate (MO_FS_Truncate W64 (wordWidth platform))

  IntToFloatOp    -> opTranslate (MO_SF_Round (wordWidth platform) W32)
  FloatToIntOp    -> opTranslate (MO_FS_Truncate W32 (wordWidth platform))

  FloatToDoubleOp -> opTranslate (MO_FF_Conv W32 W64)
  DoubleToFloatOp -> opTranslate (MO_FF_Conv W64 W32)

  CastFloatToWord32Op  -> translateBitcasts (MO_FW_Bitcast W32)
  CastWord32ToFloatOp  -> translateBitcasts (MO_WF_Bitcast W32)
  CastDoubleToWord64Op -> translateBitcasts (MO_FW_Bitcast W64)
  CastWord64ToDoubleOp -> translateBitcasts (MO_WF_Bitcast W64)

  IntQuotRemOp -> \args -> flip opCallishHandledLater args $
    if allowQuotRem && not (quotRemCanBeOptimized args)
    then Left (MO_S_QuotRem  (wordWidth platform))
    else Right (genericIntQuotRemOp (wordWidth platform))

  Int8QuotRemOp -> \args -> flip opCallishHandledLater args $
    if allowQuotRem && not (quotRemCanBeOptimized args)
    then Left (MO_S_QuotRem W8)
    else Right (genericIntQuotRemOp W8)

  Int16QuotRemOp -> \args -> flip opCallishHandledLater args $
    if allowQuotRem && not (quotRemCanBeOptimized args)
    then Left (MO_S_QuotRem W16)
    else Right (genericIntQuotRemOp W16)

  Int32QuotRemOp -> \args -> flip opCallishHandledLater args $
    if allowQuotRem && not (quotRemCanBeOptimized args)
    then Left (MO_S_QuotRem W32)
    else Right (genericIntQuotRemOp W32)

  WordQuotRemOp -> \args -> flip opCallishHandledLater args $
    if allowQuotRem && not (quotRemCanBeOptimized args)
    then Left (MO_U_QuotRem  (wordWidth platform))
    else Right (genericWordQuotRemOp (wordWidth platform))

  WordQuotRem2Op -> opCallishHandledLater $
    if allowQuotRem2
    then Left (MO_U_QuotRem2 (wordWidth platform))
    else Right (genericWordQuotRem2Op platform)

  Word8QuotRemOp -> \args -> flip opCallishHandledLater args $
    if allowQuotRem && not (quotRemCanBeOptimized args)
    then Left (MO_U_QuotRem W8)
    else Right (genericWordQuotRemOp W8)

  Word16QuotRemOp -> \args -> flip opCallishHandledLater args $
    if allowQuotRem && not (quotRemCanBeOptimized args)
    then Left (MO_U_QuotRem W16)
    else Right (genericWordQuotRemOp W16)

  Word32QuotRemOp -> \args -> flip opCallishHandledLater args $
    if allowQuotRem && not (quotRemCanBeOptimized args)
    then Left (MO_U_QuotRem W32)
    else Right (genericWordQuotRemOp W32)

  WordAdd2Op -> opCallishHandledLater $
    if allowExtAdd
    then Left (MO_Add2       (wordWidth platform))
    else Right genericWordAdd2Op

  WordAddCOp -> opCallishHandledLater $
    if allowExtAdd
    then Left (MO_AddWordC   (wordWidth platform))
    else Right genericWordAddCOp

  WordSubCOp -> opCallishHandledLater $
    if allowExtAdd
    then Left (MO_SubWordC   (wordWidth platform))
    else Right genericWordSubCOp

  IntAddCOp -> opCallishHandledLater $
    if allowExtAdd
    then Left (MO_AddIntC    (wordWidth platform))
    else Right genericIntAddCOp

  IntSubCOp -> opCallishHandledLater $
    if allowExtAdd
    then Left (MO_SubIntC    (wordWidth platform))
    else Right genericIntSubCOp

  WordMul2Op -> opCallishHandledLater $
    if allowWord2Mul
    then Left (MO_U_Mul2     (wordWidth platform))
    else Right genericWordMul2Op

  IntMul2Op  -> opCallishHandledLater $
    if allowInt2Mul
    then Left (MO_S_Mul2     (wordWidth platform))
    else Right genericIntMul2Op

  -- tagToEnum# is special: we need to pull the constructor
  -- out of the table, and perform an appropriate return.
  TagToEnumOp -> \[amode] -> PrimopCmmEmit True $ \res_ty -> do
    -- If you're reading this code in the attempt to figure
    -- out why the compiler panic'ed here, it is probably because
    -- you used tagToEnum# in a non-monomorphic setting, e.g.,
    --         intToTg :: Enum a => Int -> a ; intToTg (I# x#) = tagToEnum# x#
    -- That won't work.
    let tycon = fromMaybe (pprPanic "tagToEnum#: Applied to non-concrete type" (ppr res_ty)) (tyConAppTyCon_maybe res_ty)
    massert (isEnumerationTyCon tycon)
    platform <- getPlatform
    emitReturn [tagToClosure platform tycon amode]

-- Out of line primops.
-- TODO compiler need not know about these

  UnsafeThawArrayOp -> alwaysExternal
  CasArrayOp -> externalIndexPrimop doPtrArrayBoundsCheck
  UnsafeThawSmallArrayOp -> alwaysExternal
  CasSmallArrayOp -> externalIndexPrimop doSmallPtrArrayBoundsCheck
  NewPinnedByteArrayOp_Char -> alwaysExternal
  NewAlignedPinnedByteArrayOp_Char -> alwaysExternal
  MutableByteArrayIsPinnedOp -> alwaysExternal
  MutableByteArrayIsWeaklyPinnedOp -> alwaysExternal
  DoubleDecode_2IntOp -> alwaysExternal
  DoubleDecode_Int64Op -> alwaysExternal
  FloatDecode_IntOp -> alwaysExternal
  ByteArrayIsPinnedOp -> alwaysExternal
  ByteArrayIsWeaklyPinnedOp -> alwaysExternal
  ShrinkMutableByteArrayOp_Char -> alwaysExternal
  ResizeMutableByteArrayOp_Char -> alwaysExternal
  ResizeMutableByteArrayKeepPinnednessOp_Char -> alwaysExternal
  ResizeMutableByteArrayPreferUnpinnedOp_Char -> alwaysExternal
  ResizeMutableByteArrayPreferPinnedOp_Char -> alwaysExternal
  ResizeMutableByteArrayPreferAlignedPinnedOp_Char -> alwaysExternal
  ResizeMutableByteArrayMakeAlignedPinnedOp_Char -> alwaysExternal
  ShrinkSmallMutableArrayOp_Char -> alwaysExternal
  NewMutVarOp -> alwaysExternal
  AtomicModifyMutVar2Op -> alwaysExternal
  AtomicModifyMutVar_Op -> alwaysExternal
  CasMutVarOp -> alwaysExternal
  CatchOp -> alwaysExternal
  RaiseOp -> alwaysExternal
  RaiseUnderflowOp -> alwaysExternal
  RaiseOverflowOp -> alwaysExternal
  RaiseDivZeroOp -> alwaysExternal
  RaiseIOOp -> alwaysExternal
  MaskAsyncExceptionsOp -> alwaysExternal
  MaskUninterruptibleOp -> alwaysExternal
  UnmaskAsyncExceptionsOp -> alwaysExternal
  MaskStatus -> alwaysExternal
  NewPromptTagOp -> alwaysExternal
  PromptOp -> alwaysExternal
  Control0Op -> alwaysExternal
  AtomicallyOp -> alwaysExternal
  RetryOp -> alwaysExternal
  CatchRetryOp -> alwaysExternal
  CatchSTMOp -> alwaysExternal
  NewTVarOp -> alwaysExternal
  ReadTVarOp -> alwaysExternal
  ReadTVarIOOp -> alwaysExternal
  WriteTVarOp -> alwaysExternal
  NewMVarOp -> alwaysExternal
  TakeMVarOp -> alwaysExternal
  TryTakeMVarOp -> alwaysExternal
  PutMVarOp -> alwaysExternal
  ReadMVarOp -> alwaysExternal
  TryReadMVarOp -> alwaysExternal
  IsEmptyMVarOp -> alwaysExternal
  DelayOp -> alwaysExternal
  WaitReadOp -> alwaysExternal
  WaitWriteOp -> alwaysExternal
  ForkOp -> alwaysExternal
  ForkOnOp -> alwaysExternal
  KillThreadOp -> alwaysExternal
  YieldOp -> alwaysExternal
  LabelThreadOp -> alwaysExternal
  IsCurrentThreadBoundOp -> alwaysExternal
  NoDuplicateOp -> alwaysExternal
  GetThreadLabelOp -> alwaysExternal
  ThreadStatusOp -> alwaysExternal
  MkWeakOp -> alwaysExternal
  MkWeakNoFinalizerOp -> alwaysExternal
  AddCFinalizerToWeakOp -> alwaysExternal
  DeRefWeakOp -> alwaysExternal
  FinalizeWeakOp -> alwaysExternal
  MakeStablePtrOp -> alwaysExternal
  DeRefStablePtrOp -> alwaysExternal
  MakeStableNameOp -> alwaysExternal
  CompactNewOp -> alwaysExternal
  CompactResizeOp -> alwaysExternal
  CompactContainsOp -> alwaysExternal
  CompactContainsAnyOp -> alwaysExternal
  CompactGetFirstBlockOp -> alwaysExternal
  CompactGetNextBlockOp -> alwaysExternal
  CompactAllocateBlockOp -> alwaysExternal
  CompactFixupPointersOp -> alwaysExternal
  CompactAdd -> alwaysExternal
  CompactAddWithSharing -> alwaysExternal
  CompactSize -> alwaysExternal
  GetSparkOp -> alwaysExternal
  NumSparks -> alwaysExternal
  DataToTagSmallOp -> alwaysExternal
  DataToTagLargeOp -> alwaysExternal
  MkApUpd0_Op -> alwaysExternal
  NewBCOOp -> alwaysExternal
  NewConAppObjOp -> alwaysExternal
  UnpackClosureOp -> alwaysExternal
  ListThreadsOp -> alwaysExternal
  ClosureSizeOp -> alwaysExternal
  WhereFromOp   -> alwaysExternal
  GetApStackValOp -> alwaysExternal
  ClearCCSOp -> alwaysExternal
  AnnotateStackOp -> alwaysExternal
  TraceEventOp -> alwaysExternal
  TraceEventBinaryOp -> alwaysExternal
  TraceMarkerOp -> alwaysExternal
  SetThreadAllocationCounter -> alwaysExternal
  SetOtherThreadAllocationCounter -> alwaysExternal
  KeepAliveOp -> alwaysExternal

 where
  profile  = stgToCmmProfile  cfg
  platform = stgToCmmPlatform cfg
  result_info = getPrimOpResultInfo primop

  opNop :: [CmmExpr] -> PrimopCmmEmit
  opNop args = inlinePrimop $ \[res] -> emitAssign (CmmLocal res) arg
    where [arg] = args

  opNarrow
    :: [CmmExpr]
    -> (Width -> Width -> MachOp, Width)
    -> PrimopCmmEmit
  opNarrow args (mop, rep) = inlinePrimop $ \[res] -> emitAssign (CmmLocal res) $
    CmmMachOp (mop rep (wordWidth platform)) [CmmMachOp (mop (wordWidth platform) rep) [arg]]
    where [arg] = args

  -- These primops are implemented by CallishMachOps, because they sometimes
  -- turn into foreign calls depending on the backend.
  opCallish :: CallishMachOp -> [CmmExpr] -> PrimopCmmEmit
  opCallish prim args = inlinePrimop $ \[res] -> emitPrimCall [res] prim args

  opTranslate :: MachOp -> [CmmExpr] -> PrimopCmmEmit
  opTranslate mop args = inlinePrimop $ \[res] -> do
    let stmt = mkAssign (CmmLocal res) (CmmMachOp mop args)
    emit stmt

  opTranslate64
    :: MachOp
    -> CallishMachOp
    -> [CmmExpr]
    -> PrimopCmmEmit
  opTranslate64 mop callish
    | allowArith64 = opTranslate mop
    | otherwise    = opCallish callish
      -- backends not supporting 64-bit arithmetic primops: use callish machine
      -- ops

  -- Basically a "manual" case, rather than one of the common repetitive forms
  -- above. The results are a parameter to the returned function so we know the
  -- choice of variant never depends on them.
  opCallishHandledLater
    :: Either CallishMachOp GenericOp
    -> [CmmExpr]
    -> PrimopCmmEmit
  opCallishHandledLater callOrNot args = inlinePrimop $ \res0 -> case callOrNot of
    Left op   -> emit $ mkUnsafeCall (PrimTarget op) res0 args
    Right gen -> gen res0 args

  inlinePrimopWithReturnType
    :: (Type          -- return type
        -> [LocalReg] -- where to put the results
        -> FCode ())
    -> PrimopCmmEmit
  inlinePrimopWithReturnType f = PrimopCmmEmit
    { primopCmmInline = True
    , primopCmmCode = \res_ty -> do
        regs <- case result_info of
          ReturnsVoid -> pure []
          ReturnsPrim rep
            -> do reg <- newTemp (primRepCmmType platform rep)
                  pure [reg]

          ReturnsTuple
            -> do (regs, _hints) <- newUnboxedTupleRegs res_ty
                  pure regs
        f res_ty regs
        emitReturn (map (CmmReg . CmmLocal) regs)
    }

  inlinePrimop :: ([LocalReg] -> FCode ()) -> PrimopCmmEmit
  inlinePrimop f = inlinePrimopWithReturnType (const f)

  alwaysExternal = externalPrimop primop

  -- | An out-of-line primop whose first two arguments are an array and an
  -- index into it.
  externalIndexPrimop
    :: (PrimOp -> CmmExpr -> CmmExpr -> FCode ())  -- ^ bounds check
    -> [CmmExpr] -> PrimopCmmEmit
  externalIndexPrimop boundsCheck = \case
    args@(arr : idx : _) -> outOfLinePrimop $ do
      boundsCheck primop idx arr
      callExternalPrimop primop args
    _ -> panic "externalIndexPrimop"

  -- | An out-of-line primop whose arguments are an array, an offset into it
  -- and the number of elements to read from there.
  externalRangePrimop
    :: (CmmExpr -> CmmExpr)  -- ^ array size (in elements)
    -> [CmmExpr] -> PrimopCmmEmit
  externalRangePrimop arrSize = \case
    args@[src, src_off, n] -> outOfLinePrimop $ do
      whenCheckBounds $ ifNonZero n $
        emitRangeBoundsCheck primop src_off n (arrSize src)
      callExternalPrimop primop args
    _ -> panic "externalRangePrimop"

  -- Note [QuotRem optimization]
  -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
  -- `quot` and `rem` with constant divisor can be implemented with fast bit-ops
  -- (shift, .&.).
  --
  -- Currently we only support optimization (performed in GHC.Cmm.Opt) when the
  -- constant is a power of 2. #9041 tracks the implementation of the general
  -- optimization.
  --
  -- `quotRem` can be optimized in the same way. However as it returns two values,
  -- it is implemented as a "callish" primop which is harder to match and
  -- to transform later on. For simplicity, the current implementation detects cases
  -- that can be optimized (see `quotRemCanBeOptimized`) and converts STG quotRem
  -- primop into two CMM quot and rem primops.
  quotRemCanBeOptimized = \case
    [_, CmmLit (CmmInt n _) ] -> isJust (exactLog2 n)
    _                         -> False

  allowQuotRem  = stgToCmmAllowQuotRemInstr         cfg
  allowQuotRem2 = stgToCmmAllowQuotRem2             cfg
  allowExtAdd   = stgToCmmAllowExtendedAddSubInstrs cfg
  allowInt2Mul  = stgToCmmAllowIntMul2Instr         cfg
  allowWord2Mul = stgToCmmAllowWordMul2Instr        cfg
  allowArith64  = stgToCmmAllowArith64              cfg
  allowQuot64   = stgToCmmAllowQuot64               cfg
  allowIntWord64X2MinMax = stgToCmmAllowIntWord64X2MinMax cfg

  -- a bit of a hack, for certain code generaters, e.g. PPC, and i386 we
  -- continue to use the cmm versions of these functions instead of inline
  -- assembly. Tracked in #24841.
  ppc  = isPPC $ platformArch platform
  i386 = target32Bit platform
  translateBitcasts mop | ppc || i386 = alwaysExternal
                        | otherwise   = opTranslate mop

  allowFMA = stgToCmmAllowFMAInstr cfg

  fmaOp :: FMASign -> Length -> Width -> [CmmActual] -> PrimopCmmEmit
  fmaOp signs l w args@[arg_x, arg_y, arg_z]
    |  allowFMA signs
    || l > 1 -- (always use the MachOp for vector FMA)
    = opTranslate (MO_FMA signs l w) args
    | otherwise
    = case signs of

        -- For fused multiply-add x * y + z, we fall back to the C implementation.
        FMAdd -> inlinePrimop $ \ [res] -> fmaCCall w res arg_x arg_y arg_z

        -- Other fused multiply-add operations are implemented in terms of fmadd
        -- This is sound: it does not lose any precision.
        FMSub  -> fmaOp FMAdd l w [arg_x, arg_y, neg arg_z]
        FNMAdd -> fmaOp FMAdd l w [neg arg_x, arg_y, arg_z]
        FNMSub -> fmaOp FMAdd l w [neg arg_x, arg_y, neg arg_z]
    where
      neg x
        | l == 1
        = CmmMachOp (MO_F_Neg w) [x]
        | otherwise
        = CmmMachOp (MO_VF_Neg l w) [x]
  fmaOp _ _ _ _ = panic "fmaOp: wrong number of arguments (expected 3)"

data PrimopCmmEmit = PrimopCmmEmit
  { primopCmmInline :: !Bool
      -- ^ Is the primop code fully inline
      -- See Note [Inlining out-of-line primops and heap checks]
      -- in GHC.StgToCmm.Expr
  , primopCmmCode :: Type -> FCode ReturnKind
      -- ^ Code for the primop.
      -- May call external C-- functions if inline=false above.
      -- The return type is passed, some primops are specialized to it (just
      -- TagToEnum for now)
  }

type GenericOp = [CmmFormal] -> [CmmActual] -> FCode ()

genericIntQuotRemOp :: Width -> GenericOp
genericIntQuotRemOp width [res_q, res_r] [arg_x, arg_y]
   = emit $ mkAssign (CmmLocal res_q)
              (CmmMachOp (MO_S_Quot width) [arg_x, arg_y]) <*>
            mkAssign (CmmLocal res_r)
              (CmmMachOp (MO_S_Rem  width) [arg_x, arg_y])
genericIntQuotRemOp _ _ _ = panic "genericIntQuotRemOp"

genericWordQuotRemOp :: Width -> GenericOp
genericWordQuotRemOp width [res_q, res_r] [arg_x, arg_y]
    = emit $ mkAssign (CmmLocal res_q)
               (CmmMachOp (MO_U_Quot width) [arg_x, arg_y]) <*>
             mkAssign (CmmLocal res_r)
               (CmmMachOp (MO_U_Rem  width) [arg_x, arg_y])
genericWordQuotRemOp _ _ _ = panic "genericWordQuotRemOp"

-- Based on the algorithm from LLVM's compiler-rt:
-- https://github.com/llvm/llvm-project/blob/7339f7ba3053db7595ece1ca5f49bd2e4c3c8305/compiler-rt/lib/builtins/udivmodti4.c#L23
-- See that file for licensing and copyright.
genericWordQuotRem2Op :: Platform -> GenericOp
genericWordQuotRem2Op platform [res_q, res_r] [arg_u1, arg_u0, arg_v]
    = do
      -- v gets modified below based on clz v
      v <- newTemp ty
      emit $ mkAssign (CmmLocal v) arg_v
      go arg_u1 arg_u0 v
  where   ty = cmmExprType platform arg_u1
          shl   x i = CmmMachOp (MO_Shl    (wordWidth platform)) [x, i]
          shr   x i = CmmMachOp (MO_U_Shr  (wordWidth platform)) [x, i]
          or    x y = CmmMachOp (MO_Or     (wordWidth platform)) [x, y]
          ge    x y = CmmMachOp (MO_U_Ge   (wordWidth platform)) [x, y]
          le    x y = CmmMachOp (MO_U_Le   (wordWidth platform)) [x, y]
          eq    x y = CmmMachOp (MO_Eq     (wordWidth platform)) [x, y]
          plus  x y = CmmMachOp (MO_Add    (wordWidth platform)) [x, y]
          minus x y = CmmMachOp (MO_Sub    (wordWidth platform)) [x, y]
          times x y = CmmMachOp (MO_Mul    (wordWidth platform)) [x, y]
          udiv  x y = CmmMachOp (MO_U_Quot (wordWidth platform)) [x, y]
          and   x y = CmmMachOp (MO_And    (wordWidth platform)) [x, y]
          lit i     = CmmLit (CmmInt i (wordWidth platform))
          one       = lit 1
          zero      = lit 0
          masklow   = lit ((1 `shiftL` (platformWordSizeInBits platform `div` 2)) - 1)
          gotoIf pred target = emit =<< mkCmmIfGoto pred target
          mkTmp ty = do
            t <- newTemp ty
            pure (t, CmmReg (CmmLocal t))
          infixr 8 .=
          r .= e = emit $ mkAssign (CmmLocal r) e

          go :: CmmActual -> CmmActual -> LocalReg -> FCode ()
          go u1 u0 v = do
            -- Computes (ret,r) = (u1<<WORDSIZE*8+u0) `divMod` v
            -- du_int udiv128by64to64default(du_int u1, du_int u0, du_int v, du_int *r)
            -- const unsigned n_udword_bits = sizeof(du_int) * CHAR_BIT;
            let n_udword_bits' = widthInBits (wordWidth platform)
                n_udword_bits = fromIntegral n_udword_bits'
            -- const du_int b = (1ULL << (n_udword_bits / 2)); // Number base (32 bits)
                b = 1 `shiftL` (n_udword_bits' `div` 2)
                v' = CmmReg (CmmLocal v)
            -- du_int un1, un0;                                // Norm. dividend LSD's
            (un1, un1')   <- mkTmp ty
            (un0, un0')   <- mkTmp ty
            -- du_int vn1, vn0;                                // Norm. divisor digits
            (vn1, vn1')   <- mkTmp ty
            (vn0, vn0')   <- mkTmp ty
            -- du_int q1, q0;                                  // Quotient digits
            (q1, q1')     <- mkTmp ty
            (q0, q0')     <- mkTmp ty
            -- du_int un64, un21, un10;                        // Dividend digit pairs
            (un64, un64') <- mkTmp ty
            (un21, un21') <- mkTmp ty
            (un10, un10') <- mkTmp ty

            -- du_int rhat;                                    // A remainder
            (rhat, rhat') <- mkTmp ty
            -- si_int s;                                       // Shift amount for normalization
            (s, s')       <- mkTmp ty

            -- s = __builtin_clzll(v);
            -- clz(0) in GHC returns N on N bit systems, whereas
            -- __builtin_clzll returns 0 (or is undefined)
            emitClzCall s v' (wordWidth platform)

            if_else <- newBlockId
            if_done <- newBlockId
            -- if (s > 0) {
            -- actually if (s > 0 && s /= wordSizeInBits) {
            gotoIf (s' `eq` zero) if_else
            gotoIf (s' `eq` lit n_udword_bits) if_else
            do
              --   // Normalize the divisor.
              --   v = v << s;
              v .= shl v' s'
              --   un64 = (u1 << s) | (u0 >> (n_udword_bits - s));
              un64 .= (u1 `shl` s') `or` (u0 `shr` (lit n_udword_bits `minus` s'))
              --   un10 = u0 << s; // Shift dividend left
              un10 .= shl u0 s'
              emit $ mkBranch if_done
            -- } else {
            do
              --   // Avoid undefined behavior of (u0 >> 64).
              emitLabel if_else
              --   un64 = u1;
              un64 .= u1
              --   un10 = u0;
              un10 .= u0
              s .= lit 0 -- Otherwise leads to >>/<< 64
              -- }
            emitLabel if_done

            -- // Break divisor up into two 32-bit digits.
            -- vn1 = v >> (n_udword_bits / 2);
            vn1 .= v' `shr` lit (n_udword_bits `div` 2)
            -- vn0 = v & 0xFFFFFFFF;
            vn0 .= v' `and` masklow

            -- // Break right half of dividend into two digits.
            -- un1 = un10 >> (n_udword_bits / 2);
            un1 .= un10' `shr`  lit (n_udword_bits `div` 2)
            -- un0 = un10 & 0xFFFFFFFF;
            un0 .= un10' `and` masklow

            -- // Compute the first quotient digit, q1.
            -- q1 = un64 / vn1;
            q1 .= un64' `udiv` vn1'
            -- rhat = un64 - q1 * vn1;
            rhat .= un64' `minus` times q1' vn1'

            while_1_entry <- newBlockId
            while_1_body  <- newBlockId
            while_1_done  <- newBlockId
            -- // q1 has at most error 2. No more than 2 iterations.
            -- while (q1 >= b || q1 * vn0 > b * rhat + un1) {
            emitLabel while_1_entry
            gotoIf (q1' `ge` lit b) while_1_body
            gotoIf (le (times q1' vn0')
                       (times (lit b) rhat' `plus` un1'))
                  while_1_done
            do
              emitLabel while_1_body
              --   q1 = q1 - 1;
              q1 .= q1' `minus` one
              --   rhat = rhat + vn1;
              rhat .= rhat' `plus` vn1'
              --   if (rhat >= b)
              --     break;
              gotoIf (rhat' `ge` lit b)
                      while_1_done
              emit $ mkBranch while_1_entry
            -- }
            emitLabel while_1_done

            -- un21 = un64 * b + un1 - q1 * v;
            un21 .= (times un64' (lit b) `plus` un1') `minus` times q1' v'

            -- // Compute the second quotient digit.
            -- q0 = un21 / vn1;
            q0 .= un21' `udiv` vn1'
            -- rhat = un21 - q0 * vn1;
            rhat .= un21' `minus` times q0' vn1'

            -- // q0 has at most error 2. No more than 2 iterations.
            while_2_entry <- newBlockId
            while_2_body  <- newBlockId
            while_2_done  <- newBlockId
            emitLabel while_2_entry
            -- while (q0 >= b || q0 * vn0 > b * rhat + un0) {
            gotoIf (q0' `ge` lit b)
                   while_2_body
            gotoIf (le (times q0' vn0')
                       (times (lit b) rhat' `plus` un0'))
                   while_2_done
            do
              emitLabel while_2_body
              --   q0 = q0 - 1;
              q0 .= q0' `minus` one
              --   rhat = rhat + vn1;
              rhat .= rhat' `plus` vn1'
              --   if (rhat >= b)
              --     break;
              gotoIf (rhat' `ge` lit b) while_2_done
              emit $ mkBranch while_2_entry
            -- }
            emitLabel while_2_done

            --   r = (un21 * b + un0 - q0 * v) >> s;
            res_r .= ((times un21' (lit b) `plus` un0') `minus` times q0' v') `shr` s'
            -- return q1 * b + q0;
            res_q .= times q1' (lit b) `plus` q0'
genericWordQuotRem2Op _ _ _ = panic "genericWordQuotRem2Op"

genericWordAdd2Op :: GenericOp
genericWordAdd2Op [res_h, res_l] [arg_x, arg_y]
  = do platform <- getPlatform
       r1 <- newTemp (cmmExprType platform arg_x)
       r2 <- newTemp (cmmExprType platform arg_x)
       let topHalf x = CmmMachOp (MO_U_Shr (wordWidth platform)) [x, hww]
           toTopHalf x = CmmMachOp (MO_Shl (wordWidth platform)) [x, hww]
           bottomHalf x = CmmMachOp (MO_And (wordWidth platform)) [x, hwm]
           add x y = CmmMachOp (MO_Add (wordWidth platform)) [x, y]
           or x y = CmmMachOp (MO_Or (wordWidth platform)) [x, y]
           hww = CmmLit (CmmInt (fromIntegral (widthInBits (halfWordWidth platform)))
                                (wordWidth platform))
           hwm = CmmLit (CmmInt (halfWordMask platform) (wordWidth platform))
       emit $ catAGraphs
          [mkAssign (CmmLocal r1)
               (add (bottomHalf arg_x) (bottomHalf arg_y)),
           mkAssign (CmmLocal r2)
               (add (topHalf (CmmReg (CmmLocal r1)))
                    (add (topHalf arg_x) (topHalf arg_y))),
           mkAssign (CmmLocal res_h)
               (topHalf (CmmReg (CmmLocal r2))),
           mkAssign (CmmLocal res_l)
               (or (toTopHalf (CmmReg (CmmLocal r2)))
                   (bottomHalf (CmmReg (CmmLocal r1))))]
genericWordAdd2Op _ _ = panic "genericWordAdd2Op"

-- | Implements branchless recovery of the carry flag @c@ by checking the
-- leftmost bits of both inputs @a@ and @b@ and result @r = a + b@:
--
-- @
--    c = a&b | (a|b)&~r
-- @
--
-- https://brodowsky.it-sky.net/2015/04/02/how-to-recover-the-carry-bit/
genericWordAddCOp :: GenericOp
genericWordAddCOp [res_r, res_c] [aa, bb]
 = do platform <- getPlatform
      emit $ catAGraphs [
        mkAssign (CmmLocal res_r) (CmmMachOp (mo_wordAdd platform) [aa,bb]),
        mkAssign (CmmLocal res_c) $
          CmmMachOp (mo_wordUShr platform) [
            CmmMachOp (mo_wordOr platform) [
              CmmMachOp (mo_wordAnd platform) [aa,bb],
              CmmMachOp (mo_wordAnd platform) [
                CmmMachOp (mo_wordOr platform) [aa,bb],
                CmmMachOp (mo_wordNot platform) [CmmReg (CmmLocal res_r)]
              ]
            ],
            mkIntExpr platform (toTargetInt (platformWordSizeInBits platform - 1))
          ]
        ]
genericWordAddCOp _ _ = panic "genericWordAddCOp"

-- | Implements branchless recovery of the carry flag @c@ by checking the
-- leftmost bits of both inputs @a@ and @b@ and result @r = a - b@:
--
-- @
--    c = ~a&b | (~a|b)&r
-- @
--
-- https://brodowsky.it-sky.net/2015/04/02/how-to-recover-the-carry-bit/
genericWordSubCOp :: GenericOp
genericWordSubCOp [res_r, res_c] [aa, bb]
 = do platform <- getPlatform
      emit $ catAGraphs [
        mkAssign (CmmLocal res_r) (CmmMachOp (mo_wordSub platform) [aa,bb]),
        mkAssign (CmmLocal res_c) $
          CmmMachOp (mo_wordUShr platform) [
            CmmMachOp (mo_wordOr platform) [
              CmmMachOp (mo_wordAnd platform) [
                CmmMachOp (mo_wordNot platform) [aa],
                bb
              ],
              CmmMachOp (mo_wordAnd platform) [
                CmmMachOp (mo_wordOr platform) [
                  CmmMachOp (mo_wordNot platform) [aa],
                  bb
                ],
                CmmReg (CmmLocal res_r)
              ]
            ],
            mkIntExpr platform (toTargetInt (platformWordSizeInBits platform - 1))
          ]
        ]
genericWordSubCOp _ _ = panic "genericWordSubCOp"

genericIntAddCOp :: GenericOp
genericIntAddCOp [res_r, res_c] [aa, bb]
{-
   With some bit-twiddling, we can define int{Add,Sub}Czh portably in
   C, and without needing any comparisons.  This may not be the
   fastest way to do it - if you have better code, please send it! --SDM

   Return : r = a + b,  c = 0 if no overflow, 1 on overflow.

   We currently don't make use of the r value if c is != 0 (i.e.
   overflow), we just convert to big integers and try again.  This
   could be improved by making r and c the correct values for
   plugging into a new J#.

   { r = ((I_)(a)) + ((I_)(b));                                 \
     c = ((StgWord)(~(((I_)(a))^((I_)(b))) & (((I_)(a))^r)))    \
         >> (BITS_IN (I_) - 1);                                 \
   }
   Wading through the mass of bracketry, it seems to reduce to:
   c = ( (~(a^b)) & (a^r) ) >>unsigned (BITS_IN(I_)-1)

-}
 = do platform <- getPlatform
      emit $ catAGraphs [
        mkAssign (CmmLocal res_r) (CmmMachOp (mo_wordAdd platform) [aa,bb]),
        mkAssign (CmmLocal res_c) $
          CmmMachOp (mo_wordUShr platform) [
                CmmMachOp (mo_wordAnd platform) [
                    CmmMachOp (mo_wordNot platform) [CmmMachOp (mo_wordXor platform) [aa,bb]],
                    CmmMachOp (mo_wordXor platform) [aa, CmmReg (CmmLocal res_r)]
                ],
                mkIntExpr platform (toTargetInt (platformWordSizeInBits platform - 1))
          ]
        ]
genericIntAddCOp _ _ = panic "genericIntAddCOp"

genericIntSubCOp :: GenericOp
genericIntSubCOp [res_r, res_c] [aa, bb]
{- Similarly:
   #define subIntCzh(r,c,a,b)                                   \
   { r = ((I_)(a)) - ((I_)(b));                                 \
     c = ((StgWord)((((I_)(a))^((I_)(b))) & (((I_)(a))^r)))     \
         >> (BITS_IN (I_) - 1);                                 \
   }

   c =  ((a^b) & (a^r)) >>unsigned (BITS_IN(I_)-1)
-}
 = do platform <- getPlatform
      emit $ catAGraphs [
        mkAssign (CmmLocal res_r) (CmmMachOp (mo_wordSub platform) [aa,bb]),
        mkAssign (CmmLocal res_c) $
          CmmMachOp (mo_wordUShr platform) [
                CmmMachOp (mo_wordAnd platform) [
                    CmmMachOp (mo_wordXor platform) [aa,bb],
                    CmmMachOp (mo_wordXor platform) [aa, CmmReg (CmmLocal res_r)]
                ],
                mkIntExpr platform (toTargetInt (platformWordSizeInBits platform - 1))
          ]
        ]
genericIntSubCOp _ _ = panic "genericIntSubCOp"

genericWordMul2Op :: GenericOp
genericWordMul2Op [res_h, res_l] [arg_x, arg_y]
 = do platform <- getPlatform
      let t = cmmExprType platform arg_x
      xlyl <- liftM CmmLocal $ newTemp t
      xlyh <- liftM CmmLocal $ newTemp t
      xhyl <- liftM CmmLocal $ newTemp t
      r    <- liftM CmmLocal $ newTemp t
      -- This generic implementation is very simple and slow. We might
      -- well be able to do better, but for now this at least works.
      let topHalf x = CmmMachOp (MO_U_Shr (wordWidth platform)) [x, hww]
          toTopHalf x = CmmMachOp (MO_Shl (wordWidth platform)) [x, hww]
          bottomHalf x = CmmMachOp (MO_And (wordWidth platform)) [x, hwm]
          add x y = CmmMachOp (MO_Add (wordWidth platform)) [x, y]
          sum = foldl1 add
          mul x y = CmmMachOp (MO_Mul (wordWidth platform)) [x, y]
          or x y = CmmMachOp (MO_Or (wordWidth platform)) [x, y]
          hww = CmmLit (CmmInt (fromIntegral (widthInBits (halfWordWidth platform)))
                               (wordWidth platform))
          hwm = CmmLit (CmmInt (halfWordMask platform) (wordWidth platform))
      emit $ catAGraphs
             [mkAssign xlyl
                  (mul (bottomHalf arg_x) (bottomHalf arg_y)),
              mkAssign xlyh
                  (mul (bottomHalf arg_x) (topHalf arg_y)),
              mkAssign xhyl
                  (mul (topHalf arg_x) (bottomHalf arg_y)),
              mkAssign r
                  (sum $
                   topHalf    (CmmReg xlyl) :|
                   bottomHalf (CmmReg xhyl) :
                   bottomHalf (CmmReg xlyh) :
                   []),
              mkAssign (CmmLocal res_l)
                  (or (bottomHalf (CmmReg xlyl))
                      (toTopHalf (CmmReg r))),
              mkAssign (CmmLocal res_h)
                  (sum $
                   mul (topHalf arg_x) (topHalf arg_y) :|
                   topHalf (CmmReg xhyl) :
                   topHalf (CmmReg xlyh) :
                   topHalf (CmmReg r) :
                   [])]
genericWordMul2Op _ _ = panic "genericWordMul2Op"

genericIntMul2Op :: GenericOp
genericIntMul2Op [res_c, res_h, res_l] both_args@[arg_x, arg_y]
 = do cfg <- getStgToCmmConfig
      -- Implement algorithm from Hacker's Delight, 2nd edition, p.174
      let t        = cmmExprType platform arg_x
          platform = stgToCmmPlatform cfg
      p   <- newTemp t
      -- 1) compute the multiplication as if numbers were unsigned
      _ <- withSequel (AssignTo [p, res_l] False) $
             cmmPrimOpApp cfg WordMul2Op both_args Nothing
      -- 2) correct the high bits of the unsigned result
      let carryFill x = CmmMachOp (MO_S_Shr ww) [x, wwm1]
          sub x y     = CmmMachOp (MO_Sub   ww) [x, y]
          and x y     = CmmMachOp (MO_And   ww) [x, y]
          neq x y     = CmmMachOp (MO_Ne    ww) [x, y]
          f   x y     = (carryFill x) `and` y
          wwm1        = CmmLit (CmmInt (fromIntegral (widthInBits ww - 1)) ww)
          rl x        = CmmReg (CmmLocal x)
          ww          = wordWidth platform
      emit $ catAGraphs
             [ mkAssign (CmmLocal res_h) (rl p `sub` f arg_x arg_y `sub` f arg_y arg_x)
             , mkAssign (CmmLocal res_c) (rl res_h `neq` carryFill (rl res_l))
             ]
genericIntMul2Op _ _ = panic "genericIntMul2Op"

fmaCCall :: Width -> CmmFormal -> CmmActual -> CmmActual -> CmmActual -> FCode ()
fmaCCall width res arg_x arg_y arg_z =
  emitCCall
    [(res,NoHint)]
    (CmmLit (CmmLabel fma_lbl))
    [(arg_x,NoHint), (arg_y,NoHint), (arg_z,NoHint)]
  where
    fma_lbl = mkForeignLabel fma_op ForeignLabelInExternalPackage IsFunction
    fma_op = case width of
      W32 -> fsLit "fmaf"
      W64 -> fsLit "fma"
      _   -> panic ("fmaCall: " ++ show width)

------------------------------------------------------------------------------
-- Helpers for translating various minor variants of array indexing.

alignmentFromTypes :: CmmType  -- ^ element type
                   -> CmmType  -- ^ index type
                   -> AlignmentSpec
alignmentFromTypes ty idx_ty
  | typeWidth ty <= typeWidth idx_ty = NaturallyAligned
  | otherwise                        = Unaligned

doIndexOffAddrOp :: Maybe MachOp
                 -> CmmType
                 -> [LocalReg]
                 -> [CmmExpr]
                 -> FCode ()
doIndexOffAddrOp maybe_post_read_cast rep [res] [addr,idx]
   = mkBasicIndexedRead False NaturallyAligned 0 maybe_post_read_cast rep res addr rep idx
doIndexOffAddrOp _ _ _ _
   = panic "GHC.StgToCmm.Prim: doIndexOffAddrOp"

doIndexOffAddrOpAs :: Maybe MachOp
                   -> CmmType
                   -> CmmType
                   -> [LocalReg]
                   -> [CmmExpr]
                   -> FCode ()
doIndexOffAddrOpAs maybe_post_read_cast rep idx_rep [res] [addr,idx]
   = let alignment = alignmentFromTypes rep idx_rep
     in mkBasicIndexedRead False alignment 0 maybe_post_read_cast rep res addr idx_rep idx
doIndexOffAddrOpAs _ _ _ _ _
   = panic "GHC.StgToCmm.Prim: doIndexOffAddrOpAs"

doIndexByteArrayOp :: PrimOp
                   -> Maybe MachOp
                   -> CmmType
                   -> [LocalReg]
                   -> [CmmExpr]
                   -> FCode ()
doIndexByteArrayOp primop maybe_post_read_cast rep [res] [addr,idx]
   = do profile <- getProfile
        doByteArrayBoundsCheck primop idx addr rep rep
        mkBasicIndexedRead False NaturallyAligned (arrWordsHdrSize profile) maybe_post_read_cast rep res addr rep idx
doIndexByteArrayOp _ _ _ _ _
   = panic "GHC.StgToCmm.Prim: doIndexByteArrayOp"

doIndexByteArrayOpAs :: PrimOp
                    -> Maybe MachOp
                    -> CmmType
                    -> CmmType
                    -> [LocalReg]
                    -> [CmmExpr]
                    -> FCode ()
doIndexByteArrayOpAs primop maybe_post_read_cast rep idx_rep [res] [addr,idx]
   = do profile <- getProfile
        doByteArrayBoundsCheck primop idx addr idx_rep rep
        let alignment = alignmentFromTypes rep idx_rep
        mkBasicIndexedRead False alignment (arrWordsHdrSize profile) maybe_post_read_cast rep res addr idx_rep idx
doIndexByteArrayOpAs _ _ _ _ _ _
   = panic "GHC.StgToCmm.Prim: doIndexByteArrayOpAs"

doReadPtrArrayOp :: PrimOp
                 -> LocalReg
                 -> CmmExpr
                 -> CmmExpr
                 -> FCode ()
doReadPtrArrayOp primop res addr idx
   = do profile <- getProfile
        platform <- getPlatform
        doPtrArrayBoundsCheck primop idx addr
        mkBasicIndexedRead True NaturallyAligned (arrPtrsHdrSize profile) Nothing (gcWord platform) res addr (gcWord platform) idx

doWriteOffAddrOp :: Maybe MachOp
                 -> CmmType
                 -> [LocalReg]
                 -> [CmmExpr]
                 -> FCode ()
doWriteOffAddrOp castOp idx_ty [] [addr,idx, val]
   = mkBasicIndexedWrite False 0 addr idx_ty idx (maybeCast castOp val)
doWriteOffAddrOp _ _ _ _
   = panic "GHC.StgToCmm.Prim: doWriteOffAddrOp"

doWriteByteArrayOp :: PrimOp
                   -> Maybe MachOp
                   -> CmmType
                   -> [LocalReg]
                   -> [CmmExpr]
                   -> FCode ()
doWriteByteArrayOp primop castOp idx_ty [] [addr,idx, rawVal]
   = do profile <- getProfile
        platform <- getPlatform
        let val = maybeCast castOp rawVal
        doByteArrayBoundsCheck primop idx addr idx_ty (cmmExprType platform val)
        mkBasicIndexedWrite False (arrWordsHdrSize profile) addr idx_ty idx val
doWriteByteArrayOp _ _ _ _ _
   = panic "GHC.StgToCmm.Prim: doWriteByteArrayOp"

doWritePtrArrayOp :: PrimOp
                  -> CmmExpr
                  -> CmmExpr
                  -> CmmExpr
                  -> FCode ()
doWritePtrArrayOp primop addr idx val
  = do profile  <- getProfile
       platform <- getPlatform
       let ty = cmmExprType platform val
           hdr_size = arrPtrsHdrSize profile

       doPtrArrayBoundsCheck primop idx addr

       -- Update remembered set for non-moving collector
       whenUpdRemSetEnabled
           $ emitUpdRemSetPush (cmmLoadIndexOffExpr platform NaturallyAligned hdr_size ty addr ty idx)
       -- This write barrier is to ensure that the heap writes to the object
       -- referred to by val have happened before we write val into the array.
       -- See #12469 for details.
       mkBasicIndexedWrite True hdr_size addr ty idx val

       emit (setInfo addr (CmmLit (CmmLabel mkMAP_DIRTY_infoLabel)))
       -- the write barrier.  We must write a byte into the mark table:
       -- bits8[a + header_size + StgMutArrPtrs_size(a) + x >> N]
       emit $ mkStore (
         cmmOffsetExpr platform
          (cmmOffsetExprW platform (cmmOffsetB platform addr hdr_size)
                         (ptrArraySize platform profile addr))
          (CmmMachOp (mo_wordUShr platform) [idx, mkIntExpr platform (toTargetInt (pc_MUT_ARR_PTRS_CARD_BITS (platformConstants platform)))])
         ) (CmmLit (CmmInt 1 W8))

mkBasicIndexedRead :: Bool         -- Should this imply an acquire barrier
                   -> AlignmentSpec
                   -> ByteOff      -- Initial offset in bytes
                   -> Maybe MachOp -- Optional result cast
                   -> CmmType      -- Type of element we are accessing
                   -> LocalReg     -- Destination
                   -> CmmExpr      -- Base address
                   -> CmmType      -- Type of element by which we are indexing
                   -> CmmExpr      -- Index
                   -> FCode ()
mkBasicIndexedRead barrier alignment off mb_cast ty res base idx_ty idx
   = do platform <- getPlatform
        let addr = cmmIndexOffExpr platform off (typeWidth idx_ty) base idx
        result <-
          if barrier
          then do
            res <- newTemp ty
            emitPrimCall [res] (MO_AtomicRead (typeWidth ty) MemOrderAcquire) [addr]
            return $ CmmReg (CmmLocal res)
          else
            return $ CmmLoad addr ty alignment

        let casted =
              case mb_cast of
                Just cast -> CmmMachOp cast [result]
                Nothing   -> result
        emitAssign (CmmLocal res) casted

mkBasicIndexedWrite :: Bool         -- Should this imply a release barrier
                    -> ByteOff      -- Initial offset in bytes
                    -> CmmExpr      -- Base address
                    -> CmmType      -- Type of element by which we are indexing
                    -> CmmExpr      -- Index
                    -> CmmExpr      -- Value to write
                    -> FCode ()
mkBasicIndexedWrite barrier off base idx_ty idx val
   = do platform <- getPlatform
        let alignment = alignmentFromTypes (cmmExprType platform val) idx_ty
            addr = cmmIndexOffExpr platform off (typeWidth idx_ty) base idx
        if barrier
          then let w = typeWidth idx_ty
                   op = MO_AtomicWrite w MemOrderRelease
               in emitPrimCall [] op [addr, val]
          else emitStore' alignment addr val

-- ----------------------------------------------------------------------------
-- Misc utils

cmmIndexOffExpr :: Platform
                -> ByteOff  -- Initial offset in bytes
                -> Width    -- Width of element by which we are indexing
                -> CmmExpr  -- Base address
                -> CmmExpr  -- Index
                -> CmmExpr
cmmIndexOffExpr platform off width base idx
   = cmmIndexExpr platform width (cmmOffsetB platform base off) idx

cmmLoadIndexOffExpr :: Platform
                    -> AlignmentSpec
                    -> ByteOff  -- Initial offset in bytes
                    -> CmmType  -- Type of element we are accessing
                    -> CmmExpr  -- Base address
                    -> CmmType  -- Type of element by which we are indexing
                    -> CmmExpr  -- Index
                    -> CmmExpr
cmmLoadIndexOffExpr platform alignment off ty base idx_ty idx
   = CmmLoad (cmmIndexOffExpr platform off (typeWidth idx_ty) base idx) ty alignment

setInfo :: CmmExpr -> CmmExpr -> CmmAGraph
setInfo closure_ptr info_ptr = mkStore closure_ptr info_ptr

maybeCast :: Maybe MachOp -> CmmExpr -> CmmExpr
maybeCast Nothing val = val
maybeCast (Just cast) val = CmmMachOp cast [val]

ptrArraySize :: Platform -> Profile -> CmmExpr -> CmmExpr
ptrArraySize platform profile arr =
  cmmLoadBWord platform (cmmOffsetB platform arr sz_off)
  where sz_off = fixedHdrSize profile
               + pc_OFFSET_StgMutArrPtrs_ptrs (platformConstants platform)

smallPtrArraySize :: Platform -> Profile -> CmmExpr -> CmmExpr
smallPtrArraySize platform profile arr =
  cmmLoadBWord platform (cmmOffsetB platform arr sz_off)
  where sz_off = fixedHdrSize profile
               + pc_OFFSET_StgSmallMutArrPtrs_ptrs (platformConstants platform)

byteArraySize :: Platform -> Profile -> CmmExpr -> CmmExpr
byteArraySize platform profile arr =
  cmmLoadBWord platform (cmmOffsetB platform arr sz_off)
  where sz_off = fixedHdrSize profile
               + pc_OFFSET_StgArrBytes_bytes (platformConstants platform)



------------------------------------------------------------------------------
-- Helpers for translating vector primops.

vecCmmType :: PrimOpVecCat -> Length -> Width -> CmmType
vecCmmType pocat n w = vec n (vecCmmCat pocat w)

vecCmmCat :: PrimOpVecCat -> Width -> CmmType
vecCmmCat IntVec   = cmmBits
vecCmmCat WordVec  = cmmBits
vecCmmCat FloatVec = cmmFloat

-- Note [SIMD Design for the future]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Check to make sure that we can generate code for the specified vector type
-- given the current set of dynamic flags.
-- Currently these checks are specific to x86, x86_64 and AArch64 architectures.
-- This should be fixed!
-- In particular,
-- 1) Add better support for other architectures! (this may require a redesign)
-- 2) Decouple design choices from LLVM's pseudo SIMD model!
--   The high level LLVM naive rep makes per CPU family SIMD generation is own
--   optimization problem, and hides important differences in eg ARM vs x86_64 simd
-- 3) Depending on the architecture, the SIMD registers may also support general
--    computations on Float/Double/Word/Int scalars, but currently on
--    for example x86_64, we always put Word/Int (or sized) in GPR
--    (general purpose) registers. Would relaxing that allow for
--    useful optimization opportunities?
--      Phrased differently, it is worth experimenting with supporting
--    different register mapping strategies than we currently have, especially if
--    someday we want SIMD to be a first class denizen in GHC along with scalar
--    values!
--      The current design with respect to register mapping of scalars could
--    very well be the best,but exploring the  design space and doing careful
--    measurements is the only way to validate that.
--      In some next generation CPU ISAs, notably RISC V, the SIMD extension
--    includes  support for a sort of run time CPU dependent vectorization parameter,
--    where a loop may act upon a single scalar each iteration OR some 2,4,8 ...
--    element chunk! Time will tell if that direction sees wide adoption,
--    but it is from that context that unifying our handling of simd and scalars
--    may benefit. It is not likely to benefit current architectures, though
--    it may very well be a design perspective that helps guide improving the NCG.


-- | Give up if the backend or the enabled CPU features do not support
-- operations on vectors of the given category, length and element width.
checkVecCompatibility :: StgToCmmConfig -> PrimOpVecCat -> Length -> Width -> FCode ()
checkVecCompatibility cfg vcat l w =
  case unsupported of
    Nothing     -> return ()
    Just reason -> sorry reason
  where
    unsupported :: Maybe String
    unsupported
      -- The backend does not support vector instructions at all.
      | Just err <- stgToCmmVecInstrsErr cfg
      = Just err
      | otherwise
      = case stgToCmmCpuFeatures cfg of
          X86CpuFeatures feats
            | x86SseAvx feats `sseAvxVersionIncludes` required
            -> Nothing
            | otherwise
            -> Just $ bits ++ "-bit wide " ++ category ++ " SIMD vector instructions require at least "
                   ++ unwords (sseAvxVersionFlags required) ++ "."
            where required = sseAvxVectorRequirement floatElems (widthInBits vecWidth)
          _ | platformArch (stgToCmmPlatform cfg) == ArchAArch64
            -> case vecWidth of
                 W128 -> Nothing
                 _    -> Just $ bits ++ "-bit wide SIMD vector instructions are not supported."
            | otherwise
            -> Just "SIMD vector instructions are not supported on this architecture."

    vecWidth = typeWidth (vecCmmType vcat l w)
    bits = show (widthInBits vecWidth)
    floatElems = case vcat of
      FloatVec -> True
      IntVec   -> False
      WordVec  -> False
    category
      | floatElems = "floating-point"
      | otherwise  = "integer"

------------------------------------------------------------------------------
-- Helpers for translating vector packing and unpacking.

doVecBroadcastOp :: CmmType       -- Type of vector
                 -> CmmExpr       -- Element
                 -> CmmFormal     -- Destination for result
                 -> FCode ()
doVecBroadcastOp ty e dst
  | isFloatType (vecElemType ty)
  = emitAssign (CmmLocal dst) (CmmMachOp (MO_VF_Broadcast len wid) [e])
  | otherwise
  = emitAssign (CmmLocal dst) (CmmMachOp (MO_V_Broadcast len wid) [e])
  where
    len :: Length
    len = vecLength ty
    wid :: Width
    wid = typeWidth (vecElemType ty)

doVecPackOp :: CmmType       -- Type of vector
            -> [CmmExpr]     -- Elements
            -> CmmFormal     -- Destination for result
            -> FCode ()
doVecPackOp ty es dst = do
  emitAssign (CmmLocal dst) (CmmLit $ CmmVec (replicate l zero))
  zipWithM_ vecPack es [0..]
  where
    -- SIMD NCG TODO: it should be possible to emit better code
    -- for "pack" than doing a bunch of vector insertions in a row.
    vecPack :: CmmExpr -> Int -> FCode ()
    vecPack e i
      | isFloatType (vecElemType ty)
      = emitAssign (CmmLocal dst) (CmmMachOp (MO_VF_Insert l w)
                                             [CmmReg (CmmLocal dst), e, iLit])
      | otherwise
      = emitAssign (CmmLocal dst) (CmmMachOp (MO_V_Insert l w)
                                             [CmmReg (CmmLocal dst), e, iLit])
      where
        -- vector indices are always 32-bits
        iLit = CmmLit (CmmInt (toInteger i) W32)

    l :: Length
    l = vecLength ty
    w :: Width
    w = typeWidth (vecElemType ty)

    zero :: CmmLit
    zero
      | isFloatType (vecElemType ty)
      = let fty = case w of
                    W32 -> LitFloat
                    W64 -> LitDouble
                    _ -> pprPanic "doVecPackOp FloatVec" (ppr w)
        in CmmFloat (rationalToLitFloating 0) fty
      | otherwise
      = CmmInt 0 w

doVecUnpackOp :: CmmType       -- Type of vector
              -> CmmExpr       -- Vector
              -> [CmmFormal]   -- Element results
              -> FCode ()
doVecUnpackOp ty e res = zipWithM_ vecUnpack res [0..]
  where
    vecUnpack :: CmmFormal -> Int -> FCode ()
    vecUnpack r i
      | isFloatType (vecElemType ty)
      = emitAssign (CmmLocal r) (CmmMachOp (MO_VF_Extract len wid) [e, iLit])
      | otherwise
      = emitAssign (CmmLocal r) (CmmMachOp (MO_V_Extract len wid) [e, iLit])
      where
        -- vector indices are always 32-bits
        iLit = CmmLit (CmmInt (toInteger i) W32)

    len :: Length
    len = vecLength ty

    wid :: Width
    wid = typeWidth (vecElemType ty)

doVecInsertOp :: CmmType       -- Vector type
              -> CmmExpr       -- Source vector
              -> CmmExpr       -- Element
              -> CmmExpr       -- Index at which to insert element
              -> CmmFormal     -- Destination for result
              -> FCode ()
doVecInsertOp ty src e idx res = do
    platform <- getPlatform
    -- vector indices are always 32-bits
    let idx' :: CmmExpr
        idx' = CmmMachOp (MO_SS_Conv (wordWidth platform) W32) [idx]
    if isFloatType (vecElemType ty)
    then emitAssign (CmmLocal res) (CmmMachOp (MO_VF_Insert len wid) [src, e, idx'])
    else emitAssign (CmmLocal res) (CmmMachOp (MO_V_Insert len wid) [src, e, idx'])
  where

    len :: Length
    len = vecLength ty

    wid :: Width
    wid = typeWidth (vecElemType ty)

------------------------------------------------------------------------------
-- Shuffles

doShuffleOp :: CmmType -> [CmmExpr] -> LocalReg -> FCode ()
doShuffleOp ty (v1:v2:idxs) res
  | isVecType ty
  -- The type checker ensures that the indices have the correct length,
  -- so we only need to check whether the indices are constants and within the valid range.
  = case mapMaybe idx_maybe idxs of
      is
        | length is == len
        -> emitAssign (CmmLocal res) (CmmMachOp (mo is) [v1,v2])
        | otherwise
        -> pgmErrorDoc "Vector shuffle:" $
             vcat [ text "shuffle indices must be literals, 0 <= i <" <+> ppr (2 * len) ]
  | otherwise
  = pprPanic "doShuffleOp" $
        vcat [ text "non-vector argument type:" <+> ppr ty ]
  where
    len = vecLength ty
    wid = typeWidth $ vecElemType ty
    mo = if isFloatType (vecElemType ty)
         then MO_VF_Shuffle len wid
         else MO_V_Shuffle  len wid
    idx_maybe (CmmLit (CmmInt i _))
      | let j :: Int; j = fromInteger i
      , j >= 0, j < 2 * len
      = Just j
    idx_maybe _ = Nothing
doShuffleOp _ _ _ =
  panic "doShuffleOp: wrong number of arguments"

------------------------------------------------------------------------------
-- Helpers for translating prefetching.


-- | Translate byte array prefetch operations into proper primcalls.
doPrefetchByteArrayOp :: Int
                      -> [CmmExpr]
                      -> FCode ()
doPrefetchByteArrayOp locality  [addr,idx]
   = do profile <- getProfile
        mkBasicPrefetch locality (arrWordsHdrSize profile)  addr idx
doPrefetchByteArrayOp _ _
   = panic "GHC.StgToCmm.Prim: doPrefetchByteArrayOp"

-- | Translate mutable byte array prefetch operations into proper primcalls.
doPrefetchMutableByteArrayOp :: Int
                      -> [CmmExpr]
                      -> FCode ()
doPrefetchMutableByteArrayOp locality  [addr,idx]
   = do profile <- getProfile
        mkBasicPrefetch locality (arrWordsHdrSize profile)  addr idx
doPrefetchMutableByteArrayOp _ _
   = panic "GHC.StgToCmm.Prim: doPrefetchByteArrayOp"

-- | Translate address prefetch operations into proper primcalls.
doPrefetchAddrOp ::Int
                 -> [CmmExpr]
                 -> FCode ()
doPrefetchAddrOp locality   [addr,idx]
   = mkBasicPrefetch locality 0  addr idx
doPrefetchAddrOp _ _
   = panic "GHC.StgToCmm.Prim: doPrefetchAddrOp"

-- | Translate value prefetch operations into proper primcalls.
doPrefetchValueOp :: Int
                 -> [CmmExpr]
                 -> FCode ()
doPrefetchValueOp  locality   [addr]
  =  do platform <- getPlatform
        mkBasicPrefetch locality 0 addr  (CmmLit (CmmInt 0 (wordWidth platform)))
doPrefetchValueOp _ _
  = panic "GHC.StgToCmm.Prim: doPrefetchValueOp"

-- | helper to generate prefetch primcalls
mkBasicPrefetch :: Int          -- Locality level 0-3
                -> ByteOff      -- Initial offset in bytes
                -> CmmExpr      -- Base address
                -> CmmExpr      -- Index
                -> FCode ()
mkBasicPrefetch locality off base idx
   = do platform <- getPlatform
        emitPrimCall [] (MO_Prefetch_Data locality) [cmmIndexExpr platform W8 (cmmOffsetB platform base off) idx]
        return ()

-- ----------------------------------------------------------------------------
-- Allocating byte arrays

-- | Takes a register to return the newly allocated array in and the
-- size of the new array in bytes. Allocates a new
-- 'MutableByteArray#'.
doNewByteArrayOp :: CmmFormal -> ByteOff -> FCode ()
doNewByteArrayOp res_r n = do
    profile <- getProfile
    platform <- getPlatform

    let info_ptr = mkLblExpr mkArrWords_infoLabel
        rep = arrWordsRep platform n

    tickyAllocPrim (mkIntExpr platform (toTargetInt (arrWordsHdrSize profile)))
        (mkIntExpr platform (toTargetInt (nonHdrSize platform rep)))
        (zeroExpr platform)

    let hdr_size = fixedHdrSize profile

    base <- allocHeapClosure rep info_ptr (cccsExpr platform)
                     [ (mkIntExpr platform (toTargetInt n),
                        hdr_size + pc_OFFSET_StgArrBytes_bytes (platformConstants platform))
                     ]

    emit $ mkAssign (CmmLocal res_r) base

-- ----------------------------------------------------------------------------
-- Comparing byte arrays

doCompareByteArraysOp :: PrimOp
                     -> LocalReg -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr
                     -> FCode ()
doCompareByteArraysOp primop res ba1 ba1_off ba2 ba2_off n = do
    profile <- getProfile
    platform <- getPlatform

    whenCheckBounds $ ifNonZero n $ do
        emitRangeBoundsCheck primop ba1_off n (byteArraySize platform profile ba1)
        emitRangeBoundsCheck primop ba2_off n (byteArraySize platform profile ba2)

    ba1_p <- assignTempE $ cmmOffsetExpr platform (cmmOffsetB platform ba1 (arrWordsHdrSize profile)) ba1_off
    ba2_p <- assignTempE $ cmmOffsetExpr platform (cmmOffsetB platform ba2 (arrWordsHdrSize profile)) ba2_off

    -- short-cut in case of equal pointers avoiding a costly
    -- subroutine call to the memcmp(3) routine; the Cmm logic below
    -- results in assembly code being generated for
    --
    --   cmpPrefix10 :: ByteArray# -> ByteArray# -> Int#
    --   cmpPrefix10 ba1 ba2 = compareByteArrays# ba1 0# ba2 0# 10#
    --
    -- that looks like
    --
    --          leaq 16(%r14),%rax
    --          leaq 16(%rsi),%rbx
    --          xorl %ecx,%ecx
    --          cmpq %rbx,%rax
    --          je l_ptr_eq
    --
    --          ; NB: the common case (unequal pointers) falls-through
    --          ; the conditional jump, and therefore matches the
    --          ; usual static branch prediction convention of modern cpus
    --
    --          subq $8,%rsp
    --          movq %rbx,%rsi
    --          movq %rax,%rdi
    --          movl $10,%edx
    --          xorl %eax,%eax
    --          call memcmp
    --          addq $8,%rsp
    --          movslq %eax,%rax
    --          movq %rax,%rcx
    --  l_ptr_eq:
    --          movq %rcx,%rbx
    --          jmp *(%rbp)

    l_ptr_eq <- newBlockId
    l_ptr_ne <- newBlockId

    emit (mkAssign (CmmLocal res) (zeroExpr platform))
    emit (mkCbranch (cmmEqWord platform ba1_p ba2_p)
                    l_ptr_eq l_ptr_ne (Just False))

    emitLabel l_ptr_ne
    emitMemcmpCall res ba1_p ba2_p n 1

    emitLabel l_ptr_eq

-- ----------------------------------------------------------------------------
-- Copying byte arrays

-- | Takes a source 'ByteArray#', an offset in the source array, a
-- destination 'MutableByteArray#', an offset into the destination
-- array, and the number of bytes to copy.  Copies the given number of
-- bytes from the source array to the destination array.
doCopyByteArrayOp :: PrimOp
                  -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr
                  -> FCode ()
doCopyByteArrayOp primop = emitCopyByteArray primop copy
  where
    -- Copy data (we assume the arrays aren't overlapping since
    -- they're of different types)
    copy _src _dst dst_p src_p bytes align =
        emitCheckedMemcpyCall primop dst_p src_p bytes align

-- | Takes a source 'MutableByteArray#', an offset in the source
-- array, a destination 'MutableByteArray#', an offset into the
-- destination array, and the number of bytes to copy.  Copies the
-- given number of bytes from the source array to the destination
-- array.
doCopyMutableByteArrayOp :: PrimOp
                         -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr
                         -> FCode ()
doCopyMutableByteArrayOp primop = emitCopyByteArray primop copy
  where
    -- The only time the memory might overlap is when the two arrays
    -- we were provided are the same array!
    -- TODO: Optimize branch for common case of no aliasing.
    copy src dst dst_p src_p bytes align = do
        platform <- getPlatform
        (moveCall, cpyCall) <- forkAltPair
            (getCode $ emitMemmoveCall dst_p src_p bytes align)
            (getCode $ emitMemcpyCall  dst_p src_p bytes align)
        emit =<< mkCmmIfThenElse (cmmEqWord platform src dst) moveCall cpyCall

-- | Takes a source 'MutableByteArray#', an offset in the source
-- array, a destination 'MutableByteArray#', an offset into the
-- destination array, and the number of bytes to copy.  Copies the
-- given number of bytes from the source array to the destination
-- array.  Assumes the two ranges are disjoint
doCopyMutableByteArrayNonOverlappingOp :: PrimOp
                         -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr
                         -> FCode ()
doCopyMutableByteArrayNonOverlappingOp primop = emitCopyByteArray primop copy
  where
    copy _src _dst dst_p src_p bytes align = do
        emitCheckedMemcpyCall primop dst_p src_p bytes align


emitCopyByteArray :: PrimOp
                  -> (CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr
                      -> Alignment -> FCode ())
                  -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr
                  -> FCode ()
emitCopyByteArray primop copy src src_off dst dst_off n = do
    profile <- getProfile
    platform <- getPlatform

    whenCheckBounds $ ifNonZero n $ do
        emitRangeBoundsCheck primop src_off n (byteArraySize platform profile src)
        emitRangeBoundsCheck primop dst_off n (byteArraySize platform profile dst)

    let byteArrayAlignment = wordAlignment platform
        srcOffAlignment = cmmExprAlignment src_off
        dstOffAlignment = cmmExprAlignment dst_off
        align = minimum (byteArrayAlignment :| srcOffAlignment : dstOffAlignment : [])
    dst_p <- assignTempE $ cmmOffsetExpr platform (cmmOffsetB platform dst (arrWordsHdrSize profile)) dst_off
    src_p <- assignTempE $ cmmOffsetExpr platform (cmmOffsetB platform src (arrWordsHdrSize profile)) src_off
    copy src dst dst_p src_p n align

-- | Takes a source 'ByteArray#', an offset in the source array, a
-- destination 'Addr#', and the number of bytes to copy.  Copies the given
-- number of bytes from the source array to the destination memory region.
doCopyByteArrayToAddrOp :: PrimOp -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> FCode ()
doCopyByteArrayToAddrOp primop src src_off dst_p bytes = do
    -- Use memcpy (we are allowed to assume the arrays aren't overlapping)
    profile <- getProfile
    platform <- getPlatform
    whenCheckBounds $ ifNonZero bytes $ do
        emitRangeBoundsCheck primop src_off bytes (byteArraySize platform profile src)
    src_p <- assignTempE $ cmmOffsetExpr platform (cmmOffsetB platform src (arrWordsHdrSize profile)) src_off
    emitCheckedMemcpyCall primop dst_p src_p bytes (mkAlignment 1)

-- | Takes a source 'MutableByteArray#', an offset in the source array, a
-- destination 'Addr#', and the number of bytes to copy.  Copies the given
-- number of bytes from the source array to the destination memory region.
doCopyMutableByteArrayToAddrOp :: PrimOp -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr
                               -> FCode ()
doCopyMutableByteArrayToAddrOp = doCopyByteArrayToAddrOp

-- | Takes a source 'Addr#', a destination 'MutableByteArray#', an offset into
-- the destination array, and the number of bytes to copy.  Copies the given
-- number of bytes from the source memory region to the destination array.
doCopyAddrToByteArrayOp :: PrimOp -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> FCode ()
doCopyAddrToByteArrayOp primop src_p dst dst_off bytes = do
    -- Use memcpy (we are allowed to assume the arrays aren't overlapping)
    profile <- getProfile
    platform <- getPlatform
    whenCheckBounds $ ifNonZero bytes $ do
        emitRangeBoundsCheck primop dst_off bytes (byteArraySize platform profile dst)
    dst_p <- assignTempE $ cmmOffsetExpr platform (cmmOffsetB platform dst (arrWordsHdrSize profile)) dst_off
    emitCheckedMemcpyCall primop dst_p src_p bytes (mkAlignment 1)

-- | Takes a source 'Addr#', a destination 'Addr#', and the number of
-- bytes to copy.  Copies the given number of bytes from the source
-- memory region to the destination array.
doCopyAddrToAddrOp :: CmmExpr -> CmmExpr -> CmmExpr -> FCode ()
doCopyAddrToAddrOp src_p dst_p bytes = do
    -- Use memmove; the ranges may overlap
    emitMemmoveCall dst_p src_p bytes (mkAlignment 1)

-- | Takes a source 'Addr#', a destination 'Addr#', and the number of
-- bytes to copy.  Copies the given number of bytes from the source
-- memory region to the destination region.  The regions may not overlap.
doCopyAddrToAddrNonOverlappingOp :: PrimOp -> CmmExpr -> CmmExpr -> CmmExpr -> FCode ()
doCopyAddrToAddrNonOverlappingOp primop src_p dst_p bytes = do
    -- Use memcpy; the ranges may not overlap
    emitCheckedMemcpyCall primop dst_p src_p bytes (mkAlignment 1)

ifNonZero :: CmmExpr -> FCode () -> FCode ()
ifNonZero e it = do
    platform <- getPlatform
    let pred = cmmNeWord platform e (zeroExpr platform)
    code <- getCode it
    emit =<< mkCmmIfThen' pred code (Just True)
      -- This function is used for range operation bounds-checks;
      -- Most calls to those ops will not have range length zero.


-- ----------------------------------------------------------------------------
-- Setting byte arrays

-- | Takes a 'MutableByteArray#', an offset into the array, a length,
-- and a byte, and sets each of the selected bytes in the array to the
-- given byte.
doSetByteArrayOp :: PrimOp -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr
                 -> FCode ()
doSetByteArrayOp primop ba off len c = do
    profile <- getProfile
    platform <- getPlatform

    whenCheckBounds $ ifNonZero len $
      emitRangeBoundsCheck primop off len (byteArraySize platform profile ba)

    let byteArrayAlignment = wordAlignment platform -- known since BA is allocated on heap
        offsetAlignment = cmmExprAlignment off
        align = min byteArrayAlignment offsetAlignment

    p <- assignTempE $ cmmOffsetExpr platform (cmmOffsetB platform ba (arrWordsHdrSize profile)) off
    emitMemsetCall p c len align

-- | Takes an 'Addr#', a length, and a byte, and sets each of the
-- selected bytes in memory to the given byte.
doSetAddrRangeOp :: CmmExpr -> CmmExpr -> CmmExpr
                 -> FCode ()
doSetAddrRangeOp dst len c = do
    emitMemsetCall dst c len (mkAlignment 1)


-- ----------------------------------------------------------------------------
-- Allocating arrays

-- | Allocate a new array.
doNewArrayOp :: CmmFormal             -- ^ return register
             -> SMRep                 -- ^ representation of the array
             -> CLabel                -- ^ info pointer
             -> [(CmmExpr, ByteOff)]  -- ^ header payload
             -> WordOff               -- ^ array size
             -> CmmExpr               -- ^ initial element
             -> FCode ()
doNewArrayOp res_r rep info payload n init = do
    profile <- getProfile
    platform <- getPlatform

    let info_ptr = mkLblExpr info

    tickyAllocPrim (mkIntExpr platform (toTargetInt (hdrSize profile rep)))
        (mkIntExpr platform (toTargetInt (nonHdrSize platform rep)))
        (zeroExpr platform)

    base <- allocHeapClosure rep info_ptr (cccsExpr platform) payload

    arr <- CmmLocal `fmap` newTemp (bWord platform)
    emit $ mkAssign arr base

    -- Initialise all elements of the array
    let mkOff off = cmmOffsetW platform (CmmReg arr) (hdrSizeW profile rep + off)
        initialization = [ mkStore (mkOff off) init | off <- [0.. n - 1] ]
    emit (catAGraphs initialization)

    emit $ mkAssign (CmmLocal res_r) (CmmReg arr)

-- ----------------------------------------------------------------------------
-- Copying pointer arrays

-- EZY: This code has an unusually high amount of assignTemp calls, seen
-- nowhere else in the code generator.  This is mostly because these
-- "primitive" ops result in a surprisingly large amount of code.  It
-- will likely be worthwhile to optimize what is emitted here, so that
-- our optimization passes don't waste time repeatedly optimizing the
-- same bits of code.

-- More closely imitates 'assignTemp' from the old code generator, which
-- returns a CmmExpr rather than a LocalReg.
assignTempE :: CmmExpr -> FCode CmmExpr
assignTempE e = do
    t <- assignTemp e
    return (CmmReg (CmmLocal t))

-- | Takes a source 'Array#', an offset in the source array, a
-- destination 'MutableArray#', an offset into the destination array,
-- and the number of elements to copy.  Copies the given number of
-- elements from the source array to the destination array.
doCopyArrayOp :: PrimOp -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> WordOff
              -> FCode ()
doCopyArrayOp primop = emitCopyArray primop copy
  where
    -- Copy data (we assume the arrays aren't overlapping since
    -- they're of different types)
    copy _src _dst dst_p src_p bytes =
        do platform <- getPlatform
           emitCheckedMemcpyCall primop dst_p src_p (mkIntExpr platform (toTargetInt bytes))
               (wordAlignment platform)


-- | Takes a source 'MutableArray#', an offset in the source array, a
-- destination 'MutableArray#', an offset into the destination array,
-- and the number of elements to copy.  Copies the given number of
-- elements from the source array to the destination array.
doCopyMutableArrayOp :: PrimOp -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> WordOff
                     -> FCode ()
doCopyMutableArrayOp primop = emitCopyArray primop copy
  where
    -- The only time the memory might overlap is when the two arrays
    -- we were provided are the same array!
    -- TODO: Optimize branch for common case of no aliasing.
    copy src dst dst_p src_p bytes = do
        platform <- getPlatform
        (moveCall, cpyCall) <- forkAltPair
            (getCode $ emitMemmoveCall dst_p src_p (mkIntExpr platform (toTargetInt bytes))
             (wordAlignment platform))
            (getCode $ emitMemcpyCall  dst_p src_p (mkIntExpr platform (toTargetInt bytes))
             (wordAlignment platform))
        emit =<< mkCmmIfThenElse (cmmEqWord platform src dst) moveCall cpyCall

emitCopyArray :: PrimOp         -- ^ primop, for the error message
              -> (CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> ByteOff
                  -> FCode ())  -- ^ copy function
              -> CmmExpr        -- ^ source array
              -> CmmExpr        -- ^ offset in source array
              -> CmmExpr        -- ^ destination array
              -> CmmExpr        -- ^ offset in destination array
              -> WordOff        -- ^ number of elements to copy
              -> FCode ()
emitCopyArray primop copy src0 src_off dst0 dst_off0 n =
    when (n /= 0) $ do
        profile <- getProfile
        platform <- getPlatform

        -- Passed as arguments (be careful)
        src     <- assignTempE src0
        dst     <- assignTempE dst0
        dst_off <- assignTempE dst_off0

        whenCheckBounds $ do
          emitRangeBoundsCheck primop src_off (mkIntExpr platform (toTargetInt n))
                                       (ptrArraySize platform profile src)
          emitRangeBoundsCheck primop dst_off (mkIntExpr platform (toTargetInt n))
                                       (ptrArraySize platform profile dst)

        -- Nonmoving collector write barrier
        emitCopyUpdRemSetPush platform (arrPtrsHdrSize profile) dst dst_off n

        -- Set the dirty bit in the header.
        emit (setInfo dst (CmmLit (CmmLabel mkMAP_DIRTY_infoLabel)))

        dst_elems_p <- assignTempE $ cmmOffsetB platform dst
                       (arrPtrsHdrSize profile)
        dst_p <- assignTempE $ cmmOffsetExprW platform dst_elems_p dst_off
        src_p <- assignTempE $ cmmOffsetExprW platform
                 (cmmOffsetB platform src (arrPtrsHdrSize profile)) src_off
        let bytes = wordsToBytes platform n

        copy src dst dst_p src_p bytes

        -- The base address of the destination card table
        dst_cards_p <- assignTempE $ cmmOffsetExprW platform dst_elems_p
                       (ptrArraySize platform profile dst)

        emitSetCards dst_off dst_cards_p n

doCopySmallArrayOp :: PrimOp -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> WordOff
                   -> FCode ()
doCopySmallArrayOp primop = emitCopySmallArray primop copy
  where
    -- Copy data (we assume the arrays aren't overlapping since
    -- they're of different types)
    copy _src _dst dst_p src_p bytes =
        do platform <- getPlatform
           emitCheckedMemcpyCall primop dst_p src_p (mkIntExpr platform (toTargetInt bytes))
               (wordAlignment platform)


doCopySmallMutableArrayOp :: PrimOp -> CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> WordOff
                          -> FCode ()
doCopySmallMutableArrayOp primop = emitCopySmallArray primop copy
  where
    -- The only time the memory might overlap is when the two arrays
    -- we were provided are the same array!
    -- TODO: Optimize branch for common case of no aliasing.
    copy src dst dst_p src_p bytes = do
        platform <- getPlatform
        (moveCall, cpyCall) <- forkAltPair
            (getCode $ emitMemmoveCall dst_p src_p (mkIntExpr platform (toTargetInt bytes))
             (wordAlignment platform))
            (getCode $ emitMemcpyCall  dst_p src_p (mkIntExpr platform (toTargetInt bytes))
             (wordAlignment platform))
        emit =<< mkCmmIfThenElse (cmmEqWord platform src dst) moveCall cpyCall

emitCopySmallArray :: PrimOp         -- ^ primop, for the error message
                   -> (CmmExpr -> CmmExpr -> CmmExpr -> CmmExpr -> ByteOff
                       -> FCode ())  -- ^ copy function
                   -> CmmExpr        -- ^ source array
                   -> CmmExpr        -- ^ offset in source array
                   -> CmmExpr        -- ^ destination array
                   -> CmmExpr        -- ^ offset in destination array
                   -> WordOff        -- ^ number of elements to copy
                   -> FCode ()
emitCopySmallArray primop copy src0 src_off dst0 dst_off n =
    when (n /= 0) $ do
        profile <- getProfile
        platform <- getPlatform

        -- Passed as arguments (be careful)
        src     <- assignTempE src0
        dst     <- assignTempE dst0

        whenCheckBounds $ do
          emitRangeBoundsCheck primop src_off (mkIntExpr platform (toTargetInt n))
                                       (smallPtrArraySize platform profile src)
          emitRangeBoundsCheck primop dst_off (mkIntExpr platform (toTargetInt n))
                                       (smallPtrArraySize platform profile dst)

        -- Nonmoving collector write barrier
        emitCopyUpdRemSetPush platform (smallArrPtrsHdrSize profile) dst dst_off n

        -- Set the dirty bit in the header.
        emit (setInfo dst (CmmLit (CmmLabel mkSMAP_DIRTY_infoLabel)))

        dst_p <- assignTempE $ cmmOffsetExprW platform
                 (cmmOffsetB platform dst (smallArrPtrsHdrSize profile)) dst_off
        src_p <- assignTempE $ cmmOffsetExprW platform
                 (cmmOffsetB platform src (smallArrPtrsHdrSize profile)) src_off
        let bytes = wordsToBytes platform n

        copy src dst dst_p src_p bytes

-- | Takes the primop (for the error message), an info table label, a
-- register to return the newly allocated array in, a source array, an
-- offset in the source array, and the number of elements to copy.
-- Allocates a new array and initializes it from the source array.
emitCloneArray :: PrimOp -> CLabel -> CmmFormal -> CmmExpr -> CmmExpr -> WordOff
               -> FCode ()
emitCloneArray primop info_p res_r src src_off n = do
    profile <- getProfile
    platform <- getPlatform

    whenCheckBounds $ when (n /= 0) $
      emitRangeBoundsCheck primop src_off (mkIntExpr platform (toTargetInt n))
                                   (ptrArraySize platform profile src)

    let info_ptr = mkLblExpr info_p
        rep = arrPtrsRep platform n

    tickyAllocPrim (mkIntExpr platform (toTargetInt (arrPtrsHdrSize profile)))
        (mkIntExpr platform (toTargetInt (nonHdrSize platform rep)))
        (zeroExpr platform)

    let hdr_size = fixedHdrSize profile
        constants = platformConstants platform

    base <- allocHeapClosure rep info_ptr (cccsExpr platform)
                     [ (mkIntExpr platform (toTargetInt n),
                        hdr_size + pc_OFFSET_StgMutArrPtrs_ptrs constants)
                     , (mkIntExpr platform (toTargetInt (nonHdrSizeW rep)),
                        hdr_size + pc_OFFSET_StgMutArrPtrs_size constants)
                     ]

    arr <- CmmLocal `fmap` newTemp (bWord platform)
    emit $ mkAssign arr base

    dst_p <- assignTempE $ cmmOffsetB platform (CmmReg arr)
             (arrPtrsHdrSize profile)
    src_p <- assignTempE $ cmmOffsetExprW platform src
             (cmmAddWord platform
              (mkIntExpr platform (toTargetInt (arrPtrsHdrSizeW profile))) src_off)

    emitMemcpyCall dst_p src_p (mkIntExpr platform (toTargetInt (wordsToBytes platform n)))
        (wordAlignment platform)

    emit $ mkAssign (CmmLocal res_r) (CmmReg arr)

-- | Takes the primop (for the error message), an info table label, a
-- register to return the newly allocated array in, a source array, an
-- offset in the source array, and the number of elements to copy.
-- Allocates a new array and initializes it from the source array.
emitCloneSmallArray :: PrimOp -> CLabel -> CmmFormal -> CmmExpr -> CmmExpr -> WordOff
                    -> FCode ()
emitCloneSmallArray primop info_p res_r src src_off n = do
    profile  <- getProfile
    platform <- getPlatform

    whenCheckBounds $ when (n /= 0) $
      emitRangeBoundsCheck primop src_off (mkIntExpr platform (toTargetInt n))
                                   (smallPtrArraySize platform profile src)

    let info_ptr = mkLblExpr info_p
        rep = smallArrPtrsRep n

    tickyAllocPrim (mkIntExpr platform (toTargetInt (smallArrPtrsHdrSize profile)))
        (mkIntExpr platform (toTargetInt (nonHdrSize platform rep)))
        (zeroExpr platform)

    let hdr_size = fixedHdrSize profile

    base <- allocHeapClosure rep info_ptr (cccsExpr platform)
                     [ (mkIntExpr platform (toTargetInt n),
                        hdr_size + pc_OFFSET_StgSmallMutArrPtrs_ptrs (platformConstants platform))
                     ]

    arr <- CmmLocal `fmap` newTemp (bWord platform)
    emit $ mkAssign arr base

    dst_p <- assignTempE $ cmmOffsetB platform (CmmReg arr)
             (smallArrPtrsHdrSize profile)
    src_p <- assignTempE $ cmmOffsetExprW platform src
             (cmmAddWord platform
              (mkIntExpr platform (toTargetInt (smallArrPtrsHdrSizeW profile))) src_off)

    emitMemcpyCall dst_p src_p (mkIntExpr platform (toTargetInt (wordsToBytes platform n)))
        (wordAlignment platform)

    emit $ mkAssign (CmmLocal res_r) (CmmReg arr)

-- | Takes an offset in the destination array, the base address of
-- the card table, and the number of elements affected (*not* the
-- number of cards). The number of elements may not be zero.
-- Marks the relevant cards as dirty.
emitSetCards :: CmmExpr -> CmmExpr -> WordOff -> FCode ()
emitSetCards dst_start dst_cards_start n = do
    platform <- getPlatform
    start_card <- assignTempE $ cardCmm platform dst_start
    let end_card = cardCmm platform
                   (cmmSubWord platform
                    (cmmAddWord platform dst_start (mkIntExpr platform (toTargetInt n)))
                    (mkIntExpr platform 1))
    emitMemsetCall (cmmAddWord platform dst_cards_start start_card)
        (mkIntExpr platform 1)
        (cmmAddWord platform (cmmSubWord platform end_card start_card) (mkIntExpr platform 1))
        (mkAlignment 1) -- no alignment (1 byte)

-- Convert an element index to a card index
cardCmm :: Platform -> CmmExpr -> CmmExpr
cardCmm platform i =
    cmmUShrWord platform i (mkIntExpr platform (toTargetInt (pc_MUT_ARR_PTRS_CARD_BITS (platformConstants platform))))

------------------------------------------------------------------------------
-- SmallArray PrimOp implementations

doReadSmallPtrArrayOp :: PrimOp
                      -> LocalReg
                      -> CmmExpr
                      -> CmmExpr
                      -> FCode ()
doReadSmallPtrArrayOp primop res addr idx = do
    profile <- getProfile
    platform <- getPlatform
    doSmallPtrArrayBoundsCheck primop idx addr
    mkBasicIndexedRead True NaturallyAligned (smallArrPtrsHdrSize profile) Nothing (gcWord platform) res addr
        (gcWord platform) idx

doWriteSmallPtrArrayOp :: PrimOp
                       -> CmmExpr
                       -> CmmExpr
                       -> CmmExpr
                       -> FCode ()
doWriteSmallPtrArrayOp primop addr idx val = do
    profile <- getProfile
    platform <- getPlatform
    let ty = cmmExprType platform val

    doSmallPtrArrayBoundsCheck primop idx addr

    -- Update remembered set for non-moving collector
    tmp <- newTemp ty
    mkBasicIndexedRead False NaturallyAligned (smallArrPtrsHdrSize profile) Nothing ty tmp addr ty idx
    whenUpdRemSetEnabled $ emitUpdRemSetPush (CmmReg (CmmLocal tmp))

    -- Write barrier needed due to #12469
    mkBasicIndexedWrite True (smallArrPtrsHdrSize profile) addr ty idx val
    emit (setInfo addr (CmmLit (CmmLabel mkSMAP_DIRTY_infoLabel)))

------------------------------------------------------------------------------
-- Atomic read-modify-write

-- | Emit an atomic modification to a byte array element. The result
-- reg contains that previous value of the element. Implies a full
-- memory barrier.
doAtomicByteArrayRMW
            :: PrimOp        -- ^ primop, for the error message
            -> LocalReg      -- ^ Result reg
            -> AtomicMachOp  -- ^ Atomic op (e.g. add)
            -> CmmExpr       -- ^ MutableByteArray#
            -> CmmExpr       -- ^ Index
            -> CmmType       -- ^ Type of element by which we are indexing
            -> CmmExpr       -- ^ Op argument (e.g. amount to add)
            -> FCode ()
doAtomicByteArrayRMW primop res amop mba idx idx_ty n = do
    profile <- getProfile
    platform <- getPlatform
    doByteArrayBoundsCheck primop idx mba idx_ty idx_ty
    let width = typeWidth idx_ty
        addr  = cmmIndexOffExpr platform (arrWordsHdrSize profile)
                width mba idx
    doAtomicAddrRMW res amop addr idx_ty n

doAtomicAddrRMW
            :: LocalReg      -- ^ Result reg
            -> AtomicMachOp  -- ^ Atomic op (e.g. add)
            -> CmmExpr       -- ^ Addr#
            -> CmmType       -- ^ Pointed value type
            -> CmmExpr       -- ^ Op argument (e.g. amount to add)
            -> FCode ()
doAtomicAddrRMW res amop addr ty n =
    emitPrimCall
        [ res ]
        (MO_AtomicRMW (typeWidth ty) amop)
        [ addr, n ]

-- | Emit an atomic read to a byte array that acts as a memory barrier.
doAtomicReadByteArray
    :: PrimOp  -- ^ primop, for the error message
    -> LocalReg  -- ^ Result reg
    -> CmmExpr   -- ^ MutableByteArray#
    -> CmmExpr   -- ^ Index
    -> CmmType   -- ^ Type of element by which we are indexing
    -> FCode ()
doAtomicReadByteArray primop res mba idx idx_ty = do
    profile <- getProfile
    platform <- getPlatform
    doByteArrayBoundsCheck primop idx mba idx_ty idx_ty
    let width = typeWidth idx_ty
        addr  = cmmIndexOffExpr platform (arrWordsHdrSize profile)
                width mba idx
    doAtomicReadAddr res addr idx_ty

-- | Emit an atomic read to an address that acts as a memory barrier.
doAtomicReadAddr
    :: LocalReg  -- ^ Result reg
    -> CmmExpr   -- ^ Addr#
    -> CmmType   -- ^ Type of element by which we are indexing
    -> FCode ()
doAtomicReadAddr res addr ty =
    emitPrimCall
        [ res ]
        (MO_AtomicRead (typeWidth ty) MemOrderSeqCst)
        [ addr ]

-- | Emit an atomic write to a byte array that acts as a memory barrier.
doAtomicWriteByteArray
    :: PrimOp  -- ^ primop, for the error message
    -> CmmExpr   -- ^ MutableByteArray#
    -> CmmExpr   -- ^ Index
    -> CmmType   -- ^ Type of element by which we are indexing
    -> CmmExpr   -- ^ Value to write
    -> FCode ()
doAtomicWriteByteArray primop mba idx idx_ty val = do
    profile <- getProfile
    platform <- getPlatform
    doByteArrayBoundsCheck primop idx mba idx_ty idx_ty
    let width = typeWidth idx_ty
        addr  = cmmIndexOffExpr platform (arrWordsHdrSize profile)
                width mba idx
    doAtomicWriteAddr addr idx_ty val

-- | Emit an atomic write to an address that acts as a memory barrier.
doAtomicWriteAddr
    :: CmmExpr   -- ^ Addr#
    -> CmmType   -- ^ Type of element by which we are indexing
    -> CmmExpr   -- ^ Value to write
    -> FCode ()
doAtomicWriteAddr addr ty val =
    emitPrimCall
        [ {- no results -} ]
        (MO_AtomicWrite (typeWidth ty) MemOrderSeqCst)
        [ addr, val ]

doCasByteArray
    :: PrimOp  -- ^ primop, for the error message
    -> LocalReg  -- ^ Result reg
    -> CmmExpr   -- ^ MutableByteArray#
    -> CmmExpr   -- ^ Index
    -> CmmType   -- ^ Type of element by which we are indexing
    -> CmmExpr   -- ^ Old value
    -> CmmExpr   -- ^ New value
    -> FCode ()
doCasByteArray primop res mba idx idx_ty old new = do
    profile <- getProfile
    platform <- getPlatform
    doByteArrayBoundsCheck primop idx mba idx_ty idx_ty
    let width = typeWidth idx_ty
        addr = cmmIndexOffExpr platform (arrWordsHdrSize profile)
               width mba idx
    emitPrimCall
        [ res ]
        (MO_Cmpxchg width)
        [ addr, old, new ]

------------------------------------------------------------------------------
-- Helpers for emitting function calls

-- | Emit a call to @memcpy@.
emitMemcpyCall :: CmmExpr -> CmmExpr -> CmmExpr -> Alignment -> FCode ()
emitMemcpyCall dst src n align =
    emitPrimCall
        [ {-no results-} ]
        (MO_Memcpy (alignmentBytes align))
        [ dst, src, n ]

-- | Emit a call to @memcpy@, but check for range
-- overlap when -fcheck-prim-bounds is on.
emitCheckedMemcpyCall :: PrimOp -> CmmExpr -> CmmExpr -> CmmExpr -> Alignment -> FCode ()
emitCheckedMemcpyCall primop dst src n align = do
    whenCheckBounds (getPlatform >>= doCheck)
    emitMemcpyCall dst src n align
  where
    doCheck platform = do
        nameLbl <- primOpNameCLit primop
        modLbl <- getModuleNameCLit
        overlapCheckFailed <- getCode $
          emitCCallNeverReturns []
            (mkLblExpr mkMemcpyRangeOverlapLabel)
            [ (CmmLit nameLbl, AddrHint)
            , (CmmLit modLbl,  AddrHint) ]
        emit =<< mkCmmIfThen' rangesOverlap overlapCheckFailed (Just False)
      where
        rangesOverlap = (checkDiff dst src `or` checkDiff src dst) `ne` zero
        checkDiff p q = (p `minus` q) `uLT` n
        or = cmmOrWord platform
        minus = cmmSubWord platform
        uLT  = cmmULtWord platform
        ne   = cmmNeWord platform
        zero = zeroExpr platform

-- | Emit a call to @memmove@.
emitMemmoveCall :: CmmExpr -> CmmExpr -> CmmExpr -> Alignment -> FCode ()
emitMemmoveCall dst src n align =
    emitPrimCall
        [ {- no results -} ]
        (MO_Memmove (alignmentBytes align))
        [ dst, src, n ]

-- | Emit a call to @memset@.  The second argument must fit inside an
-- unsigned char.
emitMemsetCall :: CmmExpr -> CmmExpr -> CmmExpr -> Alignment -> FCode ()
emitMemsetCall dst c n align =
    emitPrimCall
        [ {- no results -} ]
        (MO_Memset (alignmentBytes align))
        [ dst, c, n ]

emitMemcmpCall :: LocalReg -> CmmExpr -> CmmExpr -> CmmExpr -> Int -> FCode ()
emitMemcmpCall res ptr1 ptr2 n align = do
    -- 'MO_Memcmp' is assumed to return an 32bit 'CInt' because all
    -- code-gens currently call out to the @memcmp(3)@ C function.
    -- This was easier than moving the sign-extensions into
    -- all the code-gens.
    platform <- getPlatform
    let is32Bit = typeWidth (localRegType res) == W32

    cres <- if is32Bit
              then return res
              else newTemp b32

    emitPrimCall
        [ cres ]
        (MO_Memcmp align)
        [ ptr1, ptr2, n ]

    unless is32Bit $
      emit $ mkAssign (CmmLocal res)
                      (CmmMachOp
                         (mo_s_32ToWord platform)
                         [(CmmReg (CmmLocal cres))])

emitBSwapCall :: LocalReg -> CmmExpr -> Width -> FCode ()
emitBSwapCall res x width =
    emitPrimCall
        [ res ]
        (MO_BSwap width)
        [ x ]

emitBRevCall :: LocalReg -> CmmExpr -> Width -> FCode ()
emitBRevCall res x width =
    emitPrimCall
        [ res ]
        (MO_BRev width)
        [ x ]

emitPopCntCall :: LocalReg -> CmmExpr -> Width -> FCode ()
emitPopCntCall res x width =
    emitPrimCall
        [ res ]
        (MO_PopCnt width)
        [ x ]

emitPdepCall :: LocalReg -> CmmExpr -> CmmExpr -> Width -> FCode ()
emitPdepCall res x y width =
    emitPrimCall
        [ res ]
        (MO_Pdep width)
        [ x, y ]

emitPextCall :: LocalReg -> CmmExpr -> CmmExpr -> Width -> FCode ()
emitPextCall res x y width =
    emitPrimCall
        [ res ]
        (MO_Pext width)
        [ x, y ]

emitClzCall :: LocalReg -> CmmExpr -> Width -> FCode ()
emitClzCall res x width =
    emitPrimCall
        [ res ]
        (MO_Clz width)
        [ x ]

emitCtzCall :: LocalReg -> CmmExpr -> Width -> FCode ()
emitCtzCall res x width =
    emitPrimCall
        [ res ]
        (MO_Ctz width)
        [ x ]

---------------------------------------------------------------------------
-- Array bounds checking
---------------------------------------------------------------------------

whenCheckBounds :: FCode () -> FCode ()
whenCheckBounds a = do
  config <- getStgToCmmConfig
  case stgToCmmDoBoundsCheck config of
    False -> pure ()
    True  -> a

-- | The source name of a primop as a string literal, for @-fcheck-prim-bounds@
-- error messages.
primOpNameCLit :: PrimOp -> FCode CmmLit
primOpNameCLit = newByteStringCLit . bytesFS . occNameFS . primOpOcc

-- | Emit a call to the RTS @rtsOutOfBoundsAccess@ bounds-check failure
-- handler, passing the failing primop, the offending index, element count,
-- array size, and the module being compiled.
emitBoundsCheckFailed :: PrimOp  -- ^ primop, for the error message
                      -> CmmExpr  -- ^ accessed index
                      -> CmmExpr  -- ^ number of accessed elements
                      -> CmmExpr  -- ^ array size (in elements)
                      -> FCode ()
emitBoundsCheckFailed primop idx count sz = do
    nameLbl <- primOpNameCLit primop
    modLbl <- getModuleNameCLit
    emitCCallNeverReturns []
      (mkLblExpr mkOutOfBoundsAccessLabel)
      [ (CmmLit nameLbl, AddrHint)
      , (idx,            NoHint)
      , (count,          NoHint)
      , (sz,             NoHint)
      , (CmmLit modLbl,  AddrHint) ]

emitBoundsCheck :: PrimOp  -- ^ primop, for the error message
                -> CmmExpr  -- ^ accessed index
                -> CmmExpr  -- ^ array size (in elements)
                -> FCode ()
emitBoundsCheck primop idx sz = do
    assertM (stgToCmmDoBoundsCheck <$> getStgToCmmConfig)
    platform <- getPlatform
    boundsCheckFailed <- getCode $
      emitBoundsCheckFailed primop idx (mkIntExpr platform 1) sz
    let isOutOfBounds = cmmUGeWord platform idx sz
    emit =<< mkCmmIfThen' isOutOfBounds boundsCheckFailed (Just False)

emitRangeBoundsCheck :: PrimOp  -- ^ primop, for the error message
                     -> CmmExpr  -- ^ first accessed index
                     -> CmmExpr  -- ^ number of accessed indices (non-zero)
                     -> CmmExpr  -- ^ array size (in elements)
                     -> FCode ()
emitRangeBoundsCheck primop idx len arrSizeExpr = do
    assertM (stgToCmmDoBoundsCheck <$> getStgToCmmConfig)
    config <- getStgToCmmConfig
    platform <- getPlatform
    arrSize <- assignTempE arrSizeExpr
    -- arrSizeExpr is probably a load we don't want to duplicate
    rangeTooLargeReg <- newTemp (bWord platform)
    lastSafeIndexReg <- newTemp (bWord platform)
    _ <- withSequel (AssignTo [lastSafeIndexReg, rangeTooLargeReg] False) $
      cmmPrimOpApp config WordSubCOp [arrSize, len] Nothing
    boundsCheckFailed <- getCode $
      emitBoundsCheckFailed primop idx len arrSize
    let
      rangeTooLarge = CmmReg (CmmLocal rangeTooLargeReg)
      lastSafeIndex = CmmReg (CmmLocal lastSafeIndexReg)
      badStartIndex = (idx `uGT` lastSafeIndex)
      isOutOfBounds = (rangeTooLarge `or` badStartIndex) `neq` zero
      uGT = cmmUGtWord platform
      or = cmmOrWord platform
      neq = cmmNeWord platform
      zero = zeroExpr platform
    emit =<< mkCmmIfThen' isOutOfBounds boundsCheckFailed (Just False)

doPtrArrayBoundsCheck
    :: PrimOp  -- ^ primop, for the error message
    -> CmmExpr  -- ^ accessed index (in bytes)
    -> CmmExpr  -- ^ pointer to @StgMutArrPtrs@
    -> FCode ()
doPtrArrayBoundsCheck primop idx arr = whenCheckBounds $ do
    profile <- getProfile
    platform <- getPlatform
    emitBoundsCheck primop idx (ptrArraySize platform profile arr)

doSmallPtrArrayBoundsCheck
    :: PrimOp  -- ^ primop, for the error message
    -> CmmExpr  -- ^ accessed index (in bytes)
    -> CmmExpr  -- ^ pointer to @StgMutArrPtrs@
    -> FCode ()
doSmallPtrArrayBoundsCheck primop idx arr = whenCheckBounds $ do
    profile <- getProfile
    platform <- getPlatform
    emitBoundsCheck primop idx (smallPtrArraySize platform profile arr)

doByteArrayBoundsCheck
    :: PrimOp  -- ^ primop, for the error message
    -> CmmExpr  -- ^ accessed index (in elements)
    -> CmmExpr  -- ^ pointer to @StgArrBytes@
    -> CmmType  -- ^ indexing type
    -> CmmType  -- ^ element type
    -> FCode ()
doByteArrayBoundsCheck primop idx arr idx_ty elem_ty = whenCheckBounds $ do
    profile <- getProfile
    platform <- getPlatform
    let elem_w = typeWidth elem_ty
        idx_w = typeWidth idx_ty
        elem_sz = mkIntExpr platform $ toTargetInt (widthInBytes elem_w)
        arr_sz = byteArraySize platform profile arr
        effective_arr_sz =
          cmmUShrWord platform arr_sz (mkIntExpr platform (toTargetInt (widthInLog idx_w)))
    if elem_w == idx_w
      then emitBoundsCheck primop idx effective_arr_sz  -- aligned => simpler check
      else assert (idx_w == W8) (emitRangeBoundsCheck primop idx elem_sz arr_sz)

-- | Write barrier for @MUT_VAR@ modification.
emitDirtyMutVar :: CmmExpr -> CmmExpr -> FCode ()
emitDirtyMutVar mutvar old_val = do
    cfg <- getStgToCmmConfig
    platform <- getPlatform
    mkdirtyMutVarCCall <- getCode $! emitCCall
      [{-no results-}]
      (CmmLit (CmmLabel mkDirty_MUT_VAR_Label))
      [(baseExpr platform, AddrHint), (mutvar, AddrHint), (old_val, AddrHint)]

    emit =<< mkCmmIfThen
      (cmmEqWord platform (mkLblExpr mkMUT_VAR_CLEAN_infoLabel)
       (closureInfoPtr platform (stgToCmmAlignCheck cfg) mutvar))
      mkdirtyMutVarCCall

---------------------------------------------------------------------------
-- Pushing to the update remembered set
---------------------------------------------------------------------------

-- | Push a range of pointer-array elements that are about to be copied over to
-- the update remembered set.
--
-- See Note [Update remembered set] in rts/sm/NonMovingMark.c
emitCopyUpdRemSetPush :: Platform
                      -> ByteOff    -- ^ array header size (in bytes)
                      -> CmmExpr    -- ^ destination array
                      -> CmmExpr    -- ^ offset in destination array (in words)
                      -> Int        -- ^ number of elements to copy
                      -> FCode ()
emitCopyUpdRemSetPush _platform _hdr_size _dst _dst_off 0 = return ()
emitCopyUpdRemSetPush platform hdr_size dst dst_off n =
    whenUpdRemSetEnabled $ do
        updfr_off <- getUpdFrameOff
        graph <- mkCall lbl (NativeNodeCall,NativeReturn) [] args updfr_off []
        emit graph
  where
    lbl = mkLblExpr $ mkPrimCallLabel
          $ PrimCall (fastStringToShortText (fsLit "stg_copyArray_barrier")) rtsUnit
    args =
      [ mkIntExpr platform (toTargetInt hdr_size)
      , dst
      , dst_off
      , mkIntExpr platform (toTargetInt n)
      ]
