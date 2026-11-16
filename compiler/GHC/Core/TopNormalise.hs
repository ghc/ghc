-- | Normalising the top level of a type.
module GHC.Core.TopNormalise
  ( TopNormaliser(..), topNormaliseTypeX
  , topNormaliseNewType_maybe
  )
  where

import GHC.Prelude

import GHC.Core.Coercion
  ( instNewTyCon_maybe, mkTransCo )
import GHC.Core.DataCon
  ( dataConInstArgTys )
import GHC.Core.TyCo.Rep
import GHC.Core.TyCon
import GHC.Core.TyCon.RecWalk
import GHC.Core.Type
  ( coreFullView )

import GHC.Types.Var

import GHC.Utils.Misc
import GHC.Utils.Outputable
import GHC.Utils.Panic

--------------------------------------------------------------------------------

-- | Which steps 'topNormaliseTypeX' may take, e.g. looking through newtypes,
-- foralls, casts etc.
data TopNormaliser ev
  = TopNormaliser
  { tn_cast :: Maybe (KindCoercion -> ev)
      -- ^ Peel off a cast.
  , tn_forAll :: Maybe (TyVarBinder -> ev)
      -- ^ Unwrap a forall over a type variable.
      --
      -- The bound variable is then free in the result: the caller is
      -- responsible for it (e.g. by instantiating it).
      --
      -- (Foralls over coercion variables are not erased at runtime, so can't
      -- be unwrapped.)
  , tn_newtype :: Maybe (TyCon -> [Type] -> Type -> Coercion -> ev)
      -- ^ Unwrap a newtype, given @N@, @tys@, @rep_ty@ and
      -- @co :: N tys ~R# rep_ty@.
  , tn_unaryClass :: Maybe (TyCon -> [Type] -> Type -> ev)
      -- ^ Unwrap a unary class, given @C@, @tys@ and the type of the
      -- dictionary's field.
      --
      -- Only valid from CoreToStg onwards: see Note [Unary class magic]
      -- in GHC.Core.TyCon.
  , tn_family :: Maybe (TyCon -> [Type] -> Maybe (Type, ev))
      -- ^ Reduce a type family or data family application.
  }

-- | Normalise the top level of a type, using the steps enabled by the
-- 'TopNormaliser'.
--
-- Returns 'Nothing' if no step applies, or if some newtype or unary class would
-- be unwrapped more than 'defaultRecTcMaxBound' times (e.g. @newtype T = MkT T@),
-- in which case any steps already taken are discarded.
--
-- Does not look through filled metavariables; if you need that, zonk first.
topNormaliseTypeX :: TopNormaliser ev
                  -> (ev -> ev -> ev)
                       -- ^ combine evidence, outermost first
                  -> Type -> Maybe (ev, Type)
topNormaliseTypeX tn plus ty
  = case topNormaliseStep tn initRecTc ty of
      NS_Step rec_nts ty' ev -> go rec_nts ev ty'
      NS_Done                -> Nothing
      NS_Abort               -> Nothing
  where
    go rec_nts ev ty
      = case topNormaliseStep tn rec_nts ty of
          NS_Step rec_nts' ty' ev' -> go rec_nts' (ev `plus` ev') ty'
          NS_Done                  -> Just (ev, ty)
          NS_Abort                 -> Nothing

-- | The result of 'topNormaliseStep'.
data NormaliseStepResult ev
  -- | No step applies.
  = NS_Done
  -- | A newtype or unary class was unwrapped too many times.
  | NS_Abort
  -- | A step was taken, yielding a new type and its evidence.
  | NS_Step RecTcChecker Type ev

-- | Take a single step, as allowed by the 'TopNormaliser',
-- for 'topNormaliseTypeX'.
topNormaliseStep :: TopNormaliser ev -> RecTcChecker -> Type
                 -> NormaliseStepResult ev
topNormaliseStep tn rec_nts ty
  = case coreFullView ty of
      CastTy ty' kco
        | Just mk_ev <- tn_cast tn
        -> NS_Step rec_nts ty' (mk_ev kco)
        | otherwise
        -> NS_Done
      ForAllTy bndr@(Bndr tv _) ty'
        | isTyVar tv
        , Just mk_ev <- tn_forAll tn
        -> NS_Step rec_nts ty' (mk_ev bndr)
        | otherwise
        -> NS_Done
      TyConApp tc tys
        | Just mk_ev <- tn_newtype tn
        , Just (rep_ty, co) <- instNewTyCon_maybe tc tys
        -> rec_step tc rep_ty (mk_ev tc tys rep_ty co)
        | Just mk_ev <- tn_unaryClass tn
        , Just (_cls, dc) <- isUnaryClassTyCon_maybe tc
        , tys `lengthIs` tyConArity tc
        -> case dataConInstArgTys dc tys of
             [Scaled _ fld_ty] -> rec_step tc fld_ty (mk_ev tc tys fld_ty)
             fld_tys -> pprPanic "topNormaliseStep: unary class with /= 1 field"
                          (ppr tc <+> ppr tys $$ ppr fld_tys)
        | Just reduce <- tn_family tn
        , isFamilyTyCon tc
        , Just (rhs, ev) <- reduce tc tys
        -> NS_Step rec_nts rhs ev
        | otherwise
        -> NS_Done
      TyVarTy {}    -> NS_Done
      AppTy {}      -> NS_Done
      FunTy {}      -> NS_Done
      LitTy {}      -> NS_Done
      CoercionTy {} -> NS_Done
  where
    rec_step tc ty' ev
      = case checkRecTc rec_nts tc of
          Just rec_nts' -> NS_Step rec_nts' ty' ev
          Nothing       -> NS_Abort

-- | Look through newtypes at the top of a type.
--
-- If @topNormaliseNewType_maybe ty = Just (co, ty')@, then @co :: ty ~R# ty'@
-- and @ty'@ is not a saturated newtype application.
--
-- Returns 'Nothing' if @ty@ is not a saturated newtype application, or if some
-- newtype would be unwrapped more than 'defaultRecTcMaxBound' times (e.g.
-- recursive newtypes).
--
-- Does not look through type families. If you have family instance environments
-- to hand and want that, use 'GHC.Core.FamInstEnv.topNormaliseType_maybe' instead.
topNormaliseNewType_maybe :: Type -> Maybe (Coercion, Type)
topNormaliseNewType_maybe ty
  = topNormaliseTypeX normaliser mkTransCo ty
  where
    normaliser = TopNormaliser
      { tn_cast       = Nothing
      , tn_forAll     = Nothing
      , tn_newtype    = Just (\ _ _ _ co -> co)
      , tn_unaryClass = Nothing
      , tn_family     = Nothing
      }
