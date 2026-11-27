{-
(c) The AQUA Project, Glasgow University, 1993-1998

The simplifier utilities
-}



module GHC.Core.Opt.Simplify.Utils (
        -- Rebuilding
        rebuildLam, mkCase, prepareAlts,
        tryEtaExpandRhs, wantEtaExpansion,

        -- Inlining,
        preInlineLetUnconditionally, preInlineBetaUnconditionally,
        postInlineUnconditionally,
        activeRule,
        getUnfoldingInRuleMatch,
        updModeForStableUnfoldings, updModeForRuleLHS, updModeForRuleRHS,

        -- The BindContext type
        BindContext(..), bindContextLevel,

        -- The continuation type
        SimplCont(..), DupFlag(..), FromWhat(..),
        StaticEnv(..),
        isSimplified, contIsStop,
        contIsDupable, contResultType, contHoleType, contHoleScaling,
        contIsTrivial, contArgs, contIsRhs, contStop, mkBottomCont, mkEmptyCaseCont,
        hasArgs, countArgs, contOutArgs, dropContArgs,
        mkBoringStop, mkRhsStop, mkLazyArgStop,
        interestingCallContext,
        pushCast, pushCastMCo, addCastMCo, optOutCoercion,

        -- ArgInfo
        ArgInfo(..), ArgSpec(..), RemainingArgDmds, mkArgInfo, dataConArgInfo,
        contHasRules, typeArgCbvInfos,
        addValArgTo, addTyArgTo,
        argInfoExpr, argSpecArg,
        pushOutArgs, pushArgSpecs,
        lazyArgContext, lazyArgCallCtxt,

        abstractFloats,

        -- Join points
        isExitJoinId, joinPointAdjuster
    ) where

import GHC.Prelude hiding (head, init, last, tail)

import GHC.Core
import GHC.Types.Literal ( isLitRubbish )
import GHC.Core.Opt.Simplify.Env
import GHC.Core.Opt.Simplify.Inline( smallEnoughToInline )
import GHC.Core.Opt.Stats ( Tick(..) )
import qualified GHC.Core.Subst
import GHC.Core.Ppr
import GHC.Core.TyCo.Ppr ( pprParendType )
import GHC.Core.FVs
import GHC.Core.Utils
import GHC.Core.Make( mkWildValBinder )
import GHC.Core.Opt.Arity
import GHC.Core.Unfold
import GHC.Core.Unfold.Make
import GHC.Core.Opt.Simplify.Monad
import GHC.Core.Type     hiding( substTy )
import GHC.Core.Coercion hiding( substCo )
import GHC.Core.Coercion.Opt    ( optCoercion )
import GHC.Core.DataCon ( DataCon, ArgCbvInfo(..), dataConWorkId, dataConRepArity
                        , isNullaryRepDataCon, dataConRepArgCbvInfos
                        , dataConRepIsLazy )
import GHC.Core.Multiplicity
import GHC.Core.TyCo.Compare ( eqTypeIgnoringMultiplicity )
import GHC.Core.Opt.ConstantFold

import GHC.Types.Name
import GHC.Types.Id
import GHC.Types.Id.Info
import GHC.Types.InlinePragma
import GHC.Types.Tickish
import GHC.Types.Demand
import GHC.Types.Cpr( topCprSig )
import GHC.Types.Var
import GHC.Types.Var.Set
import GHC.Types.Var.Env ( InScopeSet, extendInScopeSetList )
import GHC.Types.Basic
import GHC.Types.Name.Env

import GHC.Data.List.Infinite ( Infinite(..) )
import qualified GHC.Data.List.Infinite as Inf
import GHC.Data.OrdList ( isNilOL )
import GHC.Data.FastString ( fsLit )

import GHC.Utils.Misc
import GHC.Utils.Monad
import GHC.Utils.Outputable
import GHC.Utils.Panic

import Control.Monad    ( guard, when )
import Data.List        ( sortBy )
import Data.Maybe
import Data.Graph

{- *********************************************************************
*                                                                      *
                The BindContext type
*                                                                      *
********************************************************************* -}

-- What sort of binding is this? A let-binding or a join-binding?
data BindContext
  = BC_Let                 -- A regular let-binding
      TopLevelFlag RecFlag

  | BC_Join                -- A join point with continuation k
      RecFlag              -- See Note [Rules and unfolding for join points]
      SimplCont            -- in GHC.Core.Opt.Simplify

bindContextLevel :: BindContext -> TopLevelFlag
bindContextLevel (BC_Let top_lvl _) = top_lvl
bindContextLevel (BC_Join {})       = NotTopLevel

bindContextRec :: BindContext -> RecFlag
bindContextRec (BC_Let _ rec_flag)  = rec_flag
bindContextRec (BC_Join rec_flag _) = rec_flag

isJoinBC :: BindContext -> Bool
isJoinBC (BC_Let {})  = False
isJoinBC (BC_Join {}) = True


{- *********************************************************************
*                                                                      *
                The SimplCont and DupFlag types
*                                                                      *
************************************************************************

A SimplCont allows the simplifier to traverse the expression in a
zipper-like fashion.  The SimplCont represents the rest of the expression,
"above" the point of interest.

You can also think of a SimplCont as an "evaluation context", using
that term in the way it is used for operational semantics. This is the
way I usually think of it, For example you'll often see a syntax for
evaluation context looking like
        C ::= []  |  C e   |  case C of alts  |  C `cast` co
That's the kind of thing we are doing here, and I use that syntax in
the comments.


Key points:
  * A SimplCont describes a *strict* context (just like
    evaluation contexts do).  E.g. Just [] is not a SimplCont

  * A SimplCont describes a context that *does not* bind
    any variables.  E.g. \x. [] is not a SimplCont
-}

data SimplCont
  = Stop                -- ^ Stop[e] = e
        OutType         -- ^ Type of the <hole>
        !CallCtxt       -- ^ Tells if there is something interesting about
                        --          the syntactic context, and hence the inliner
                        --          should be a bit keener (see interestingCallContext)
                        -- Specifically:
                        --     This is an argument of a function that has RULES
                        --     Inlining the call might allow the rule to fire
                        -- Never ValAppCxt (use ApplyToVal instead)
                        -- or CaseCtxt (use Select instead)
        !SubDemand      -- ^ The evaluation context of e. Tells how e is evaluated.
                        -- This fuels eta-expansion or eta-reduction without looking
                        -- at lambda bodies, for example.
                        --
                        -- See Note [Eta reduction based on evaluation context]
                        -- The evaluation context for other SimplConts can be
                        -- reconstructed with 'contEvalContext'


  | CastIt              -- (CastIt co K)[e] = K[ e `cast` co ]
      { sc_co   :: OutCoercion  -- The coercion simplified
                                -- Invariant: never an identity coercion
      , sc_opt  :: Bool         -- True <=> sc_co has had optCoercion applied to it
                                --      See Note [Avoid re-simplifying coercions]
      , sc_cont :: SimplCont }

  | ApplyToVal         -- (ApplyToVal arg K)[e] = K[ e arg ]
      { sc_hole_ty :: OutType    -- Type of the function, presumably (forall a. blah)
                                 -- See Note [The hole type in ApplyToTy]
      , sc_dup  :: DupFlag       -- See Note [The argument of ApplyToVal]
      , sc_arg  :: SimplClo      -- The argument
                                 -- Invariant: if sc_arg is a ContEx, then sc_dup = NoDup
      , sc_cont :: SimplCont }

  | ApplyToTy          -- (ApplyToTy ty K)[e] = K[ e ty ]
      { sc_arg_ty  :: OutType     -- Argument type
      , sc_hole_ty :: OutType     -- Type of the function, presumably (forall a. blah)
                                  -- See Note [The hole type in ApplyToTy]
      , sc_cont    :: SimplCont }

  | Select             -- (Select alts K)[e] = K[ case e of alts ]
      { sc_env  :: StaticEnv      -- See Note [StaticEnv]
      , sc_bndr :: Id             -- Case binder
      , sc_alts :: [CoreAlt]      -- Alternatives
      , sc_cont :: SimplCont }
      -- INVARIANT: if sc_alts is empty, then sc_cont is a Stop
      -- See (TC4) in Note [Trimming the continuation for bottoming functions]
      --     in GHC.Core.Opt.Simplify.Iteration

  -- The two strict forms have no DupFlag, because we never duplicate them
  | StrictBind          -- (StrictBind x b K)[e] = let x = e in K[b]
                        --       or, equivalently,  = K[ (\x.b) e ]
                        -- See Note [StrictBind] in GHC.Core.Opt.Simplify.Iteration
      { sc_from  :: FromWhat
      , sc_env   :: StaticEnv  -- See Note [StaticEnv]
                               -- The sc_env in StrictBind is never (Simplified NoDup)
      , sc_bndr  :: Id         -- See (SB3) in Note [StrictBind]
      , sc_body  :: CoreExpr

      , sc_cont  :: SimplCont }

  | StrictArg           -- (StrictArg (f e1 ..en) K)[e] = K[ f e1 .. en e ]
      { sc_dup :: DupFlag
      , sc_fun  :: ArgInfo     -- Specifies f, e1..en, whether f has rules, etc
                               --     plus demands and discount flags for *this* arg
                               --          and further args
                               --     Invariant: (splitArgDmd ai_dmds) is never Nothing
      , sc_fun_ty :: OutType   -- Type of the function (f e1 .. en),
                               -- presumably (arg_ty -> res_ty)
                               -- where res_ty is expected by sc_cont
      , sc_cont :: SimplCont }

  | TickIt              -- (TickIt t K)[e] = K[ tick t e ]
        CoreTickish     -- Tick tickish <hole>
        SimplCont

data StaticEnv  -- See Note [StaticEnv]
  = Simplified DupFlag       -- No static env needed
  | UnSimplified SimplEnv    -- Just the static part is relevant

data FromWhat = FromLet | FromBeta Levity

data DupFlag = NoDup     -- Too big (or unknown) to dup
             | OkDup     -- Small enough to dup

okToDup :: DupFlag -> Bool
okToDup NoDup = False
okToDup OkDup = True

okToDupSE :: StaticEnv -> Bool
okToDupSE (Simplified dup)  = okToDup dup
okToDupSE (UnSimplified {}) = False

isSimplified :: StaticEnv -> Bool
isSimplified (Simplified {})   = True
isSimplified (UnSimplified {}) = False

perhapsSubstTy :: StaticEnv -> Type -> Type
perhapsSubstTy (Simplified {})    ty = ty
perhapsSubstTy (UnSimplified env) ty = substTy env ty


{- Note [StaticEnv]
~~~~~~~~~~~~~~~~~~~
Consider Select, which has
    sc_env  :: StaticEnv
    sc_bndr :: Id
    sc_alts :: [CoreAlt]
Initially, `sc_bndr` and `sc_alts` are un-simplified InThings, and `sc_env` is
(UnSimplified env), where `env` gives meaning to their free variables; in
particular, `env` may have substitutions that must apply to them.

But sometimes (notably in `mkDupableCont`) we simplify them, and in that case
`sc_bndr` and `sc_alts` are OutThings, and `sc_env` is (Simplified dup).

When we finally simplify the alternatives (see `mkAltEnv`)
  * If sc_env is Simplified, there is nothing to do
  * If sc_env is (UnSimplified alt_env) we simplify them with
     - Their captured envt `alt_env`
     - but overriding its InScopeSet with the larger one at the
       simplification point.
    Why override the InScopeSet?  Example:
          case (let y = ey in f) of alts
    By the time we simplify alts, 'y' will be in scope.

Note that:

* In the Simplified case there is no environment, because the substitution has
  already been applied.

* We say sc_alts :: [CoreAlt], rather than [InAlt] or [OutAlt],
  because whether they are InAlts or OutAlts depends on `sc_env`

* Same deal for StrictBind, where the StaticEnv scopes over sc_bndr and sc_body.

* ApplyToVal is similar, but simpler: it uses a SimplClo instead.
  See Note [The argument of ApplyToVal].

* Even though the InScopeSet of an (UnSimplified se) is overridden, that
  InScopeSet is not irrelevant: it should include all the free vars of
  applying the substitution to the InThing. Reason: contHoleType uses
  perhapsSubstTy to apply the substitution to the binder, and that
  (rightly) gives ASSERT failures if the InScopeSet isn't big enough.

(SE1) If dup = OkToDup, then continuation k is also ok-to-dup

Note [The argument of ApplyToVal]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
ApplyToVal has
    sc_dup :: DupFlag
    sc_arg :: SimplClo

Initially, `sc_arg` is (ContEx env arg MRefl), where `arg` is the un-simplified
InExpr, and `env` gives meaning to the free variables of `arg`; in particular,
`env` may have substitutions that must apply to the argument.

But sometimes we simplify the argument, and in that case, `sc_arg` is
(DoneEx arg' NotJoinPoint), where `arg'` is the simplified argument.

The `sc_dup` flag says whether the continuation can be duplicated.  NoDup is
the safe, conservative option, but in `mkDupableCont` we want to make the
continuation duplicable, so we make the argument small (and hence a DoneEx)
and set `sc_dup` to OkDup.  Invariants:

  (AV1) If `sc_arg` is a ContEx, then `sc_dup` is NoDup.

  (AV2) If `sc_dup` is OkDup then `sc_cont` is also ok-to-dup; see (SE1)
        in Note [StaticEnv].

We later simplify the argument, in `simplArg`.  Then
  * If `sc_arg` is a DoneEx (or DoneId), it's a no-op
  * If `sc_arg` is (ContEx arg_env arg mco) we simplify `arg` with
     - Its captured envt `arg_env`
     - but overriding its InScopeSet with the larger one at the
       simplification point.
    Why override the InScopeSet?  Example:
          (let y = ey in f) ex
    By the time we simplify ex, 'y' will be in scope.
    Then we wrap the cast `mco` around the result.
    See Note [The MOutCoercion field of ContEx].

Using a SimplClo for the argument means that it can be substituted for a lambda
binder, in `preInlineBetaUnconditionally`, without further ado.
-}

instance Outputable DupFlag where
  ppr OkDup = text "okdup"
  ppr NoDup = text "nodup"

instance Outputable SimplCont where
  ppr (Stop ty interesting eval_sd)
    = text "Stop" <> brackets (sep $ punctuate comma pps) <+> ppr ty
    where
      pps = [ppr interesting] ++ [ppr eval_sd | eval_sd /= topSubDmd]
  ppr (CastIt { sc_co = co, sc_cont = cont })
    = (text "CastIt" <+> pprOptCo co) $$ ppr cont
  ppr (TickIt t cont)
    = (text "TickIt" <+> ppr t) $$ ppr cont
  ppr (ApplyToTy  { sc_arg_ty = ty, sc_cont = cont })
    = (text "ApplyToTy" <+> pprParendType ty) $$ ppr cont
  ppr (ApplyToVal { sc_arg = arg, sc_dup = dup, sc_cont = cont, sc_hole_ty = hole_ty })
    = (hang (text "ApplyToVal" <> braces (ppr dup) <+> text "hole-ty:" <+> pprParendType hole_ty)
          2 (ppr arg))
      $$ ppr cont
  ppr (StrictBind { sc_bndr = b, sc_cont = cont })
    = (text "StrictBind" <+> ppr b) $$ ppr cont
  ppr (StrictArg { sc_fun = ai, sc_cont = cont })
    = (text "StrictArg" <+> ppr (ai_fun_id ai)) $$ ppr cont
  ppr (Select { sc_env = env, sc_bndr = bndr, sc_alts = alts, sc_cont = cont })
    = (text "Select" <> braces (ppr env) <+> ppr bndr) $$
      whenPprDebug (nest 2 $ ppr alts) $$ ppr cont

instance Outputable StaticEnv where
  ppr (Simplified dup)    = ppr dup
  ppr (UnSimplified _env) = text "in"  -- For InExpr etc

{- Note [The hole type in ApplyToTy]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The sc_hole_ty field of ApplyToTy records the type of the "hole" in the
continuation.  It is absolutely necessary to compute contHoleType, but it is
not used for anything else (and hence may not be evaluated).

Why is it necessary for contHoleType?  Consider the continuation
     ApplyToType Int (Stop Int)
corresponding to
     (<hole> @Int) :: Int
What is the type of <hole>?  It could be (forall a. Int) or (forall a. a),
and there is no way to know which, so we must record it.

In a chain of applications  (f @t1 @t2 @t3) we'll lazily compute exprType
for (f @t1) and (f @t1 @t2), which is potentially non-linear; but it probably
doesn't matter because we'll never compute them all.

************************************************************************
*                                                                      *
                ArgInfo and ArgSpec
*                                                                      *
************************************************************************
-}

data ArgInfo
  = ArgInfo {
        ai_fun_id :: OutId,       -- ^ The function
        ai_args   :: [ArgSpec],   -- ^ ...applied to these args (which are in *reverse* order)
                                  -- NB: all these argumennts are already simplified

        ai_rules :: [CoreRule], -- ^ Rules for this function
        ai_encl  :: Bool,
          -- ^ Flag saying whether this function or an enclosing one has rules
          -- (recursively)
          --
          -- @True@ means: be keener to inline in all args

        ai_dmds :: RemainingArgDmds,
          -- ^ Demands on remaining value arguments (beyond 'ai_args')
          --   Take it apart with 'splitArgDmd'
          --   These come from the function's demand signature alone, and
          --   are used only if the call is saturated.  They do /not/ record
          --   that an unlifted argument is evaluated; that is in 'ai_arg_cbvs'

        ai_arg_cbvs :: Infinite ArgCbvInfo,
          -- ^ Says which of the remaining value arguments (beyond 'ai_args')
          --   are evaluated before the call, regardless of 'ai_dmds'.
          --   See Note [Strict arguments in ArgInfo]

        ai_discs :: Infinite Int
          -- ^ Discounts for remaining value arguments (beyond 'ai_args')
          --
          -- A non-zero value means: be keener to inline
    }

  -- | A specialised, much smaller, ArgInfo, used /only/ for data constructor
  -- workers and wrappers.  They have no rules, no unfolding discounts, never
  -- diverge, and their argument strictness is completely described by
  -- 'ai_arg_cbvs'.
  -- See Note [Simplifying data constructor applications]
  -- and Note [Data constructor wrappers are treated as lazy], both in
  -- GHC.Core.Opt.Simplify.Iteration.
  | ConArgInfo {
        ai_fun_id   :: OutId,        -- ^ The function
        ai_app      :: OutExpr,      -- ^ The function applied to
                                     --   the (simplified) arguments so far
        ai_encl     :: Bool,         -- ^ An enclosing function has rules;
                                     --   just as for 'ArgInfo'
        ai_arg_cbvs :: Infinite ArgCbvInfo
                                     -- ^ Says which of the remaining value arguments
                                     --   are evaluated before the call
                                     --   See Note [Strict arguments in ArgInfo]
    }

{- Note [Strict arguments in ArgInfo]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
`rebuildCall` gives an argument the StrictArg treatment if the argument
is sure to be evaluated by the call.  For example
     f (case x of (a,b) -> e)   -->   case x of (a,b) -> f e
There are two quite different reasons that an argument might be evaluated:

(SA1) The argument has an /unlifted type/.  Then it is evaluated before
  the call, come what may.  This is a property of the function's type, and
  holds /even if/ the call is unsaturated: with  f :: Int# -> Int -> Int,
  the partial application (f e) evaluates `e`.

(SA2) The function /body/ evaluates the argument: the function's demand
  signature is strict in that argument; or (for a data constructor) the
  field has a bang.  This holds only if the call is saturated.  With
      data T = MkT !Int Int
  the partial application (MkT e) is a value, and does not evaluate `e`.

These two are recorded separately:

* `ai_arg_cbvs :: Infinite ArgCbvInfo` says ArgCbv for each remaining value
  argument that is evaluated before the call.  It is `typeArgCbvInfos`
  of the function's type, which deals with (SA1).  It is infinite: when the
  argument types run out (e.g. the result type is a type variable) further
  arguments are lazy, ArgCbn.

* `ai_dmds`, in a general `ArgInfo`, deals with (SA2).  It is the demand type
  from the function's demand signature if the call is saturated, and
  `nopDmdType` otherwise.  (Once upon a time we strictified the demands for
  unlifted arguments instead, but that was messy, was repeated for every call,
  and was not done at all for unsaturated calls.)

* A `ConArgInfo` has no `ai_dmds`, so for (SA2) we fold the bangs of a
  /saturated/ data constructor worker application into `ai_arg_cbvs`: see
  `dataConArgInfo`.

* A data constructor /wrapper/ is special: we treat all its arguments as lazy.
  See Note [Data constructor wrappers are treated as lazy] in GHC.Core.Opt.Simplify.Iteration.

`rebuildCall` gives an argument the StrictArg treatment if either says so.

The `Demand` that we record for an argument, in `as_dmd`, is the one from
`ai_dmds` alone; it is not strictified for an unlifted argument.  It is used
only to decorate a let-binding made by `makeTrivialArg`; and `makeTrivial`
itself strictifies the demand on a binding of unlifted type, which matters:
see (KD1) in Note [Keeping demand info in StrictArg Plan A] in
GHC.Core.Opt.Simplify.Iteration.  Similarly `argInfoNextSubDmd` looks only
at `ai_dmds`.
-}

-- | 'RemainingArgDmds' gives the demands on any remaining value arguments.
--
-- Take it apart with 'splitArgDmd'.  When its 'dt_args' run out, the
-- Divergence in its 'dt_env' says what happens next:
--   * if 'isDeadEndDiv', the function diverges after being applied to that
--     number of arguments; 'splitArgDmd' returns Nothing.
--   * otherwise all further arguments have demand 'topDmd'
-- See Note [Trimming the continuation for bottoming functions]
-- in GHC.Core.Opt.Simplify.Iteration
type RemainingArgDmds = DmdType

data ArgSpec
  -- | A value argument
  = ValArg { as_dmd  :: Demand        -- ^ Demand placed on this argument
           , as_arg  :: OutExpr       -- ^ Apply to this (coercion or value); c.f. 'ApplyToVal'
           , as_hole_ty :: OutType }  -- ^ Type of the function (presumably @t1 -> t2@ for 'ValArg' or @forall a. blah@ for 'TyArg')
  -- | A type argument
  | TyArg { as_arg_ty  :: OutType     -- ^ Apply to this type; c.f. 'ApplyToTy'
          , as_hole_ty :: OutType }   -- ^ Type of the function (presumably @t1 -> t2@ for 'ValArg' or @forall a. blah@ for 'TyArg')

instance Outputable ArgInfo where
  ppr (ArgInfo { ai_fun_id = fun, ai_args = args, ai_dmds = dmds, ai_rules = rules })
    = text "ArgInfo" <+> braces
         (sep [ text "fun =" <+> ppr fun
              , text "dmds =" <+> ppr dmds
              , text "args =" <+> ppr args
              , text "rewrite =" <+> ppr rules ])
  ppr (ConArgInfo { ai_app = app, ai_arg_cbvs = cbvs, ai_encl = encl })
    = text "ConArgInfo" <+> braces
         (sep [ text "app =" <+> ppr app
              , text "encl =" <+> ppr encl
              , text "arg_cbvs =" <+> ppr (take 6 (Inf.toList cbvs)) <> text "..." ])

instance Outputable ArgSpec where
  ppr (ValArg { as_arg = arg })  = text "ValArg" <+> ppr arg
  ppr (TyArg { as_arg_ty = ty }) = text "TyArg" <+> ppr ty

addValArgTo :: ArgInfo ->  OutExpr -> OutType -> ArgInfo
addValArgTo ai@(ConArgInfo { ai_app = app, ai_arg_cbvs = cbvs }) arg _hole_ty
  = ai { ai_app = App app arg, ai_arg_cbvs = Inf.tail cbvs }

addValArgTo ai arg hole_ty
  | ArgInfo { ai_dmds = dmds0, ai_discs = Inf _ discs, ai_arg_cbvs = Inf _ cbvs } <- ai
  , Just (dmd, dmds) <- splitArgDmd dmds0
      -- Pop the top demand, cbv-info, and discount off
  , let arg_spec = ValArg { as_arg = arg, as_hole_ty = hole_ty, as_dmd = dmd }
  = ai { ai_args     = arg_spec : ai_args ai
       , ai_dmds     = dmds
       , ai_arg_cbvs = cbvs
       , ai_discs    = discs }
  | otherwise
  = pprPanic "addValArgTo" (ppr ai $$ ppr arg)
    -- There should always be enough demands and discounts

addTyArgTo :: ArgInfo -> OutType -> OutType -> ArgInfo
addTyArgTo ai@(ConArgInfo { ai_app = app }) arg_ty _hole_ty
  = ai { ai_app = App app (Type arg_ty) }
addTyArgTo ai arg_ty hole_ty
  = ai { ai_args   = TyArg { as_arg_ty = arg_ty, as_hole_ty = hole_ty } : ai_args ai }

argInfoNextSubDmd :: ArgInfo -> SubDemand
-- The sub-demand on the next argument, assuming that the argument is evaluated
-- at all; c.f. `subDemandIfEvaluated`.  The call should not be bottoming.
argInfoNextSubDmd (ConArgInfo {})
  = topSubDmd   -- A data constructor
                -- puts no interesting demand on its arguments
argInfoNextSubDmd ai@(ArgInfo { ai_dmds = dmds })
  | Just (dmd,_) <- splitArgDmd dmds = subDemandIfEvaluated dmd
  | otherwise                        = pprPanic "argInfoNextSubDmd" (ppr ai)

argInfoHasRules :: ArgInfo -> Bool
-- True <=> this function, or an enclosing one, has rules; see ai_encl
argInfoHasRules ai = ai_encl ai

pushOutArgs :: Type -> [OutExpr] -> SimplCont -> SimplCont
pushOutArgs _fun_ty [] cont
  = cont
pushOutArgs fun_ty (arg:args) cont
  | Type ty <- arg
  = ApplyToTy { sc_hole_ty = fun_ty, sc_arg_ty = ty
              , sc_cont = pushOutArgs (piResultTy fun_ty ty) args cont }
  | otherwise
  = ApplyToVal { sc_hole_ty = fun_ty
               , sc_arg = DoneEx arg NotJoinPoint, sc_dup = NoDup
               , sc_cont = pushOutArgs (funResultTy fun_ty) args  cont}

pushArgSpecs :: [ArgSpec]   -- In normal, forward order
             -> SimplCont -> SimplCont
pushArgSpecs args cont = foldr pushArgSpec cont args

pushArgSpec :: ArgSpec -> SimplCont -> SimplCont
pushArgSpec (TyArg { as_arg_ty = arg_ty, as_hole_ty = hole_ty }) cont
  = ApplyToTy  { sc_arg_ty = arg_ty, sc_hole_ty = hole_ty, sc_cont = cont }
pushArgSpec (ValArg { as_arg = arg, as_hole_ty = hole_ty }) cont
  = ApplyToVal { sc_arg = DoneEx arg NotJoinPoint, sc_dup = NoDup
               , sc_hole_ty = hole_ty, sc_cont = cont }

argSpecArg :: ArgSpec -> OutExpr
argSpecArg (ValArg { as_arg = arg })   = arg
argSpecArg (TyArg  { as_arg_ty = ty }) = Type ty

argInfoExpr :: OutId -> [ArgSpec] -> OutExpr
-- NB: the [ArgSpec] is reversed so that the first arg
-- in the list is the last one in the application
argInfoExpr fun rev_args
  = go rev_args
  where
    go []                              = Var fun
    go (ValArg { as_arg = arg }  : as) = go as `App` arg
    go (TyArg { as_arg_ty = ty } : as) = go as `App` Type ty

{-
************************************************************************
*                                                                      *
                Functions on SimplCont
*                                                                      *
************************************************************************
-}

mkBoringStop :: OutType -> SimplCont
mkBoringStop ty = Stop ty BoringCtxt topSubDmd

mkRhsStop :: OutType -> RecFlag -> Demand -> SimplCont
-- See Note [RHS of lets] in GHC.Core.Opt.Simplify.Inline
-- and (CC1) in Note [Call contexts for strict positions]
mkRhsStop ty is_rec bndr_dmd = Stop ty (RhsCtxt is_rec) (subDemandIfEvaluated bndr_dmd)

mkLazyArgStop :: OutType -> ArgInfo -> SimplCont
mkLazyArgStop ty fun_info = Stop ty (lazyArgContext fun_info) arg_sd
  where
    arg_sd = argInfoNextSubDmd fun_info

-------------------
contIsRhs :: SimplCont -> Maybe RecFlag
contIsRhs (Stop _ (RhsCtxt is_rec) _) = Just is_rec
contIsRhs (CastIt { sc_cont = k })    = contIsRhs k   -- For f = e |> co, treat e as Rhs context
contIsRhs _                           = Nothing

-------------------
contIsStop :: SimplCont -> Bool
contIsStop (Stop {}) = True
contIsStop _         = False

contIsDupable :: SimplCont -> Bool
contIsDupable (Stop {})                    = True
contIsDupable (ApplyToTy  { sc_cont = k }) = contIsDupable k
contIsDupable (ApplyToVal { sc_dup = dup, sc_arg = arg })
  = assertPpr (not (okToDup dup && is_cont_ex arg)) (ppr arg) $
    okToDup dup -- See (AV1,AV2) in Note [The argument of ApplyToVal]
  where
    is_cont_ex (ContEx {}) = True
    is_cont_ex _           = False
contIsDupable (Select { sc_alts = [] })    = True  -- Nothing to duplicate; its sc_cont
                                                   -- is a Stop (invariant on Select)
contIsDupable (Select { sc_env = se })     = okToDupSE se -- ...ditto...
contIsDupable (StrictBind { sc_env = se }) = okToDupSE se -- ...ditto...
contIsDupable (StrictArg { sc_dup = dup }) = okToDup dup  -- ...ditto...
contIsDupable (CastIt { sc_cont = k })     = contIsDupable k
contIsDupable (TickIt _ k)                 = contIsDupable k

-------------------
contIsTrivial :: SimplCont -> Bool
contIsTrivial (Stop {})                   = True
contIsTrivial (Select { sc_alts = [], sc_cont = k })
  = assertPpr (contIsStop k) (ppr k) True
    -- See the invariant on Select
contIsTrivial (ApplyToTy { sc_cont = k }) = contIsTrivial k
contIsTrivial (CastIt { sc_cont = k })    = contIsTrivial k
contIsTrivial _                           = False

-------------------
contStop :: SimplCont -> SimplCont
-- ^ Get the 'Stop' at the tail of the continuation
--
-- Always returns a continuation of form @(Stop ...)@.
contStop stop@(Stop {})               = stop
contStop (CastIt { sc_cont = k })     = contStop k
contStop (StrictBind { sc_cont = k }) = contStop k
contStop (StrictArg { sc_cont = k })  = contStop k
contStop (Select { sc_cont = k })     = contStop k
contStop (ApplyToTy  { sc_cont = k }) = contStop k
contStop (ApplyToVal { sc_cont = k }) = contStop k
contStop (TickIt _ k)                 = contStop k

contResultType :: SimplCont -> OutType
contResultType (Stop ty _ _)                = ty
contResultType (CastIt { sc_cont = k })     = contResultType k
contResultType (StrictBind { sc_cont = k }) = contResultType k
contResultType (StrictArg { sc_cont = k })  = contResultType k
contResultType (Select { sc_cont = k })     = contResultType k
contResultType (ApplyToTy  { sc_cont = k }) = contResultType k
contResultType (ApplyToVal { sc_cont = k }) = contResultType k
contResultType (TickIt _ k)                 = contResultType k

contHoleType :: SimplCont -> OutType
contHoleType (Stop ty _ _)                    = ty
contHoleType (TickIt _ k)                     = contHoleType k
contHoleType (CastIt { sc_co = co })          = coercionLKind co
contHoleType (StrictBind { sc_bndr = b, sc_env = se }) = perhapsSubstTy se (idType b)
contHoleType (StrictArg  { sc_fun_ty = ty })  = funArgTy ty
contHoleType (ApplyToTy  { sc_hole_ty = ty }) = ty  -- See Note [The hole type in ApplyToTy]
contHoleType (ApplyToVal { sc_hole_ty = ty }) = ty  -- See Note [The hole type in ApplyToTy]
contHoleType (Select { sc_bndr =  b, sc_env = se }) = perhapsSubstTy se (idType b)


-- Computes the multiplicity scaling factor at the hole. That is, in (case [] of
-- x ::(p) _ { … }) (respectively for arguments of functions), the scaling
-- factor is p. And in E[G[]], the scaling factor is the product of the scaling
-- factor of E and that of G.
--
-- The scaling factor at the hole of E[] is used to determine how a binder
-- should be scaled if it commutes with E. This appears, in particular, in the
-- case-of-case transformation.
contHoleScaling :: SimplCont -> Mult
contHoleScaling (Stop _ _ _) = OneTy
contHoleScaling (CastIt { sc_cont = k })
  = contHoleScaling k
contHoleScaling (StrictBind { sc_bndr = id, sc_cont = k })
  = idMult id `mkMultMul` contHoleScaling k
contHoleScaling (Select { sc_bndr = id, sc_cont = k })
  = idMult id `mkMultMul` contHoleScaling k
contHoleScaling (StrictArg { sc_fun_ty = fun_ty, sc_cont = k })
  = w `mkMultMul` contHoleScaling k
  where
    (w, _, _) = splitFunTy fun_ty
contHoleScaling (ApplyToTy { sc_cont = k }) = contHoleScaling k
contHoleScaling (ApplyToVal { sc_cont = k }) = contHoleScaling k
contHoleScaling (TickIt _ k) = contHoleScaling k

-------------------
hasArgs :: SimplCont -> Bool
-- True <=> some leading arguments
hasArgs (ApplyToTy {})  = True
hasArgs (ApplyToVal {}) = True
hasArgs _               = False

countArgs :: SimplCont -> Int
-- Count all arguments, including types, coercions,
-- and other values; skipping over casts.
countArgs (ApplyToTy  { sc_cont = cont }) = 1 + countArgs cont
countArgs (ApplyToVal { sc_cont = cont }) = 1 + countArgs cont
countArgs (CastIt     { sc_cont = cont }) = countArgs cont
countArgs _                               = 0

saturatedCont :: Arity -> SimplCont -> Bool
-- (saturatedCont n cont) is True iff `cont` supplies at least n value arguments
-- A tight, non-allocating loop
saturatedCont n cont
  | n <= 0 = True
  | otherwise
  = case cont of
      ApplyToTy  { sc_cont = cont' } -> saturatedCont n     cont'
      ApplyToVal { sc_cont = cont' } -> saturatedCont (n-1) cont'
      CastIt     { sc_cont = cont' } -> saturatedCont n     cont'
      _                              -> False


-------------------
contArgs :: SimplEnv -> SimplCont -> (Bool, [ArgSummary], SimplCont)
-- Summarises value args, discards type args and coercions
-- The returned continuation of the call is only used to
-- answer questions like "are you interesting?"
contArgs env cont
  | lone cont = (True, [], cont)
  | otherwise = go [] cont
  where
    lone (ApplyToTy  {}) = False  -- See Note [Lone variables] in GHC.Core.Unfold
    lone (ApplyToVal {}) = False  -- NB: even a type application or cast
    lone (CastIt {})     = False  --     stops it being "lone"
    lone _               = True

    go args (ApplyToVal { sc_arg = arg, sc_cont = k })
                                        = go (interestingArg env arg : args) k
    go args (ApplyToTy { sc_cont = k }) = go args k
    go args (CastIt { sc_cont = k })    = go args k
    go args k                           = (False, reverse args, k)

contOutArgs :: SimplEnv -> SimplCont -> [OutExpr]
-- Get the leading arguments from the `SimplCont`, as /OutExprs/
contOutArgs env cont
  = go cont
  where
    in_scope = seInScope env

    go (ApplyToTy { sc_arg_ty = ty, sc_cont = cont })
      = Type ty : go cont

    go (ApplyToVal { sc_arg = arg, sc_cont = cont })
      = simplCloExpr in_scope arg : go cont
        -- Make sure we apply the static environment of a ContEx as a substitution
        --   to get an OutExpr.  See (BF1) in Note [tryRules: plan (BEFORE)]
        --   in GHC.Core.Opt.Simplify.Iteration
        -- simplCloExpr also wraps the pending cast (if any) around the argument;
        --   omitting it can make a rule fail to match (#27963)

    -- No more arguments
    go _ = []

dropContArgs :: FullArgCount -> SimplCont -> SimplCont
dropContArgs 0 cont = cont
dropContArgs n (ApplyToTy  { sc_cont = cont }) = dropContArgs (n-1) cont
dropContArgs n (ApplyToVal { sc_cont = cont }) = dropContArgs (n-1) cont
dropContArgs n cont = pprPanic "dropContArgs" (ppr n $$ ppr cont)

-- | Describes how the 'SimplCont' will evaluate the hole as a 'SubDemand'.
-- This can be more insightful than the limited syntactic context that
-- 'SimplCont' provides, because the 'Stop' constructor might carry a useful
-- 'SubDemand'.
-- For example, when simplifying the argument `e` in `f e` and `f` has the
-- demand signature `<MP(S,A)>`, this function will give you back `P(S,A)` when
-- simplifying `e`.
contEvalContext :: SimplEnv -> [Var] -> SimplCont -> SubDemand
contEvalContext env bndrs cont = go cont
  where
    go (Stop _ _ sd)              = sd
    go (TickIt _ k)               = go k
    go (CastIt   { sc_cont = k }) = go k
    go (ApplyToTy{ sc_cont = k }) = go k

    -- The ApplyToVal case can actually happen, if we have
    --     (CastIt co (ApplyToVal ..))
    -- Possible code:
    --    go (ApplyToVal{sc_cont=k}) = mkCalledOnceDmd $ contEvalContext k
    -- Not 100% sure that's correct, . Here's an example:
    --   f (e x) and f :: <SC(S,C(1,L))>
    -- then what is the evaluation context of 'e' when we simplify it? E.g.,
    --   simpl e (ApplyToVal x $ Stop "C(S,C(1,L))")
    -- then it *should* be "C(1,C(S,C(1,L))", so perhaps correct after all.
    -- But for now we just return topDmd.
    go (ApplyToVal{ sc_arg = arg }) = simplWarnPprTrace env True "contEvalContext"
                                        (vcat [ text "arg:"   <+> ppr arg
                                              , text "bndrs:" <+> ppr bndrs
                                              , text "cont:"  <+> ppr cont ])
                                      topSubDmd

    go (StrictArg{sc_fun=fun_info}) = argInfoNextSubDmd fun_info
    go (StrictBind{sc_bndr=bndr})   = subDemandIfEvaluated (idDemandInfo bndr)
    go (Select{})                   = topSubDmd
    -- Perhaps reconstruct the demand on the scrutinee by looking at field
    -- and case binder dmds, see addCaseBndrDmd. No priority right now.

-------------------
mkBottomCont ::SimplCont -> SimplCont
-- ^ Given a continuation `cont`, return a `cont` /of the same type/,
-- looking like `(case \<hole\> of {})`.
--
-- This is used when we are going to fill in the @<hole>@ with bottom.
-- See Note [Trimming the continuation for bottoming functions]
mkBottomCont cont
  -- Don't bother to trim, making a @case <hole> of {}@, if we have only
  -- an essentially-trivial continuation; e.g. @(<hole> \@ty |> co)@.
  | contIsTrivial cont
  = cont

  | otherwise
  = mkEmptyCaseCont (contHoleType cont) cont

mkEmptyCaseCont :: OutType -> SimplCont -> SimplCont
-- ^ @mkEmptyCaseCont hole_ty cont@ returns a continuation looking like
-- `(case \<hole\> of {})`, whose hole has type `hole_ty`, and whose
-- result type is that of `cont`.
--
-- This is used when we are going to fill in the @<hole>@ with bottom.
mkEmptyCaseCont hole_ty cont
  -- If the ultimate return type happens to be the same as the type of
  -- the hole, we avoid adding a (case <> of {}).
  -- It's a cheap test, and avoids a `case` that persists for ever.
  -- Perf test T15304 shows it up
  | Stop res_ty _ _ <- stop_cont
  , hole_ty `eqTypeIgnoringMultiplicity` res_ty
  = stop_cont

   -- OK, make the (case <> of {}) continuation
  | otherwise
  = Select { sc_alts = []
           , sc_bndr = mkWildValBinder OneTy hole_ty
           , sc_env  = Simplified OkDup
           , sc_cont = stop_cont }
  where
    stop_cont = contStop cont

-------------------
dataConArgInfo :: DataCon -> SimplCont -> Maybe ArgInfo
-- Like mkArgInfo, but specialised for a data constructor worker
-- See Note [Simplifying data constructor applications]
--     in GHC.Core.Opt.Simplify.Iteration
-- Returns Nothing if there is nothing useful for `rebuildCall` to do,
--   so the caller can go straight to `rebuild`
{-# INLINE dataConArgInfo #-}  -- One call site (simplInId); inlining
                               -- avoids allocating the Just
dataConArgInfo dc cont
  | arity == 0                     -- Nullary: no arguments to simplify
  = Nothing
  | dataConRepIsLazy dc, not encl  -- (SDC1): lazy, and no rules context
  = Nothing
  | saturatedCont arity cont       -- (SDC2)
  = mk_info (listToInfCbvs (dataConRepArgCbvInfos dc))
  | otherwise                      -- (SDC3): ignore the bangs, but not unlifted-ness
  = mk_info (typeArgCbvInfos (idType wkr))
  where
    arity = dataConRepArity dc
    encl  = contHasRules cont
    wkr   = dataConWorkId dc

    -- Choose the ArgCbvInfos before building the record, so that
    -- we don't allocate a thunk for the ai_arg_cbvs field
    mk_info !cbvs = Just (ConArgInfo { ai_fun_id   = wkr
                                     , ai_app      = Var wkr
                                     , ai_encl     = encl
                                     , ai_arg_cbvs = cbvs })

dataConWrapArgInfo :: Id -> SimplCont -> ArgInfo
-- Like dataConArgInfo, but for a data constructor /wrapper/ that has not
-- been inlined.  A wrapper has no rules, its unfolding has no discounts, and
-- it does not diverge, so we use a ConArgInfo.
--
-- We treat /all/ its arguments as lazy, even banged and unlifted ones:
-- see Note [Data constructor wrappers are treated as lazy] in GHC.Core.Opt.Simplify.Iteration
dataConWrapArgInfo wrap_id cont
  = ConArgInfo { ai_fun_id   = wrap_id
               , ai_app      = Var wrap_id
               , ai_encl     = contHasRules cont
               , ai_arg_cbvs = lazyArgCbvs }

typeArgCbvInfos :: Type -> Infinite ArgCbvInfo
-- One ArgCbvInfo for each value argument of a function of this type:
-- ArgCbv if it is definitely unlifted, etc.  We don't instantiate; so
-- a representation-polymorphic argument gets ArgRepPoly (treated as lazy).
-- The list is produced lazily.  When the argument types run out (e.g. the
-- result type is a type variable), further arguments are treated as lazy.
-- See (SA1) in Note [Strict arguments in ArgInfo]
typeArgCbvInfos ty
  | Just (tcv, res_ty) <- splitForAllTyCoVar_maybe ty
  = if isCoVar tcv then Inf ArgCbv (typeArgCbvInfos res_ty)  -- Coercion args are values
                   else             typeArgCbvInfos res_ty   -- Type args are not
  | Just (_, _, arg_ty, res_ty) <- splitFunTy_maybe ty
  = Inf (arg_cbv arg_ty) (typeArgCbvInfos res_ty)
  | otherwise
  = lazyArgCbvs
  where
    arg_cbv arg_ty
      | definitelyLiftedType   arg_ty = ArgCbn
      | definitelyUnliftedType arg_ty = ArgCbv
      | otherwise                     = ArgRepPoly

lazyArgCbvs :: Infinite ArgCbvInfo
-- All arguments are lazy
lazyArgCbvs = Inf.repeat ArgCbn

listToInfCbvs :: [ArgCbvInfo] -> Infinite ArgCbvInfo
-- Extend the list with ArgCbn.  Strict, so that we allocate
-- no thunks; the lists are short
listToInfCbvs []         = lazyArgCbvs
listToInfCbvs (cbv:cbvs) = Inf cbv cbvs'
  where
    !cbvs' = listToInfCbvs cbvs

mkArgInfo :: SimplEnv -> Id -> [CoreRule] -> SimplCont -> ArgInfo
mkArgInfo env fun rules_for_fun cont
  | isDataConWrapId fun           -- See Note [Data constructor wrappers are treated as lazy]
  = dataConWrapArgInfo fun cont   -- in GHC.Core.Opt.Simplify.Iteration

  | not (saturatedCont (idArity fun) cont)   -- Note [Unsaturated functions]
  = ArgInfo { ai_fun_id   = fun
            , ai_args     = []
            , ai_rules    = rules_for_fun
            , ai_encl     = encl
            , ai_dmds     = nopDmdType
            , ai_arg_cbvs = arg_cbvs
            , ai_discs    = vanilla_discounts }
  | otherwise
  = ArgInfo { ai_fun_id   = fun
            , ai_args     = []
            , ai_rules    = rules_for_fun
            , ai_encl     = encl
            , ai_dmds     = arg_dmd_ty
            , ai_arg_cbvs = arg_cbvs
            , ai_discs    = arg_discounts }
  where
    -- Unlifted arguments are evaluated even if the call is unsaturated
    -- See (SA1) in Note [Strict arguments in ArgInfo]
    arg_cbvs :: Infinite ArgCbvInfo
    arg_cbvs = typeArgCbvInfos (idType fun)

    -- The rules context does not depend on saturation
    -- See Note [Unsaturated functions]
    encl = not (null rules_for_fun) || contHasRules cont

    vanilla_discounts, arg_discounts :: Infinite Int
    vanilla_discounts = Inf.repeat 0
    arg_discounts = case idUnfolding fun of
                        CoreUnfolding {uf_guidance = UnfIfGoodArgs {ug_args = discounts}}
                              -> discounts Inf.++ vanilla_discounts
                        _     -> vanilla_discounts

    arg_dmd_ty :: RemainingArgDmds  -- Used only for saturated calls
    arg_dmd_ty
      | not (seInline env)
      = nopDmdType -- See Note [Do not expose strictness if sm_inline=False]
      | DmdSig dmd_ty@(DmdType { dt_args = demands }) <- idDmdSig fun
      = if saturatedCont (length demands) cont
        then dmd_ty   -- Enough args, use the strictness given.
                      -- If the divergence isDeadEndDiv, the result is bottom
                      -- after (length demands) args; see (TC1) in
                      -- Note [Trimming the continuation for bottoming functions]
        else nopDmdType
                      -- length demands > number of value args >= arity
                      -- This can legitimately happen;
                      -- see Note [idArity varies independently of dmdTypeDepth]
                      -- in GHC.Core.Opt.Arity

{- Note [Unsaturated functions]
  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider (test eyeball/inline4)
        x = a:as
        y = f x
where f has arity 2.  Then we do not want to inline 'x', because
it'll just be floated out again.  Even if f has lots of discounts
on its first argument -- it must be saturated for these to kick in

Similarly the demands in f's demand signature apply only to a saturated
call.  But an argument of /unlifted type/ is evaluated even if the call is
unsaturated; see (SA1) in Note [Strict arguments in ArgInfo].

In contrast, `ai_encl` (which says that this function, or an enclosing one,
has rules) does /not/ depend on saturation.  A rule has its own arity,
unrelated to the arity of the function: if `f` has arity 2 and
     RULE  forall x. f (g x) = ...
then in the unsaturated call (f (k y)) we want to be keen to inline `k`, in
case that exposes a match.  Similarly, if an enclosing function has rules,
it makes no difference whether this call is saturated.

Note [Do not expose strictness if sm_inline=False]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#15163 showed a case in which we had

  {-# INLINE [1] zip #-}
  zip = undefined

  {-# RULES "foo" forall as bs. stream (zip as bs) = ..blah... #-}

If we expose zip's bottoming nature when simplifying the LHS of the
RULE we get
  {-# RULES "foo" forall as bs.
                   stream (case zip of {}) = ..blah... #-}
discarding the arguments to zip.  Usually this is fine, but on the
LHS of a rule it's not, because 'as' and 'bs' are now not bound on
the LHS.

This is a pretty pathological example, so I'm not losing sleep over
it, but the simplest solution was to check sm_inline; if it is False,
which it is on the LHS of a rule (see updModeForRuleLHS), then don't
make use of the strictness info for the function.
-}

{- *********************************************************************
*                                                                      *
          Pushing a cast onto a continuation
*                                                                      *
********************************************************************* -}

{- Note [The MOutCoercion field of ContEx]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In the `ApplyToVal` case of `pushCast` we want to push an `OutCoercion` into the
argument.  But the argument may or may not have been simplified (see Note [The
argument of ApplyToVal]):

* If it has been simplified, it is (DoneEx arg' _), and we can simply wrap the
  cast around `arg'`.

* If it has not, it is (ContEx env arg mco), and we definitely can't just wrap
  the (Out)cast around the InExpr `arg`. Instead we compose it with `mco` --
  this is the whole reason for the MOutCoercion field of `ContEx`.

All this is done by `mkCloCastMCo`.

We deal with that pending cast mainly in `simplArg`.

But we /also/ sometimes want to substitute that argument for a lambda-binder, in
`preInlineBetaUnconditionally`; and since the substitution maps an Id to a SimplClo,
the pending cast comes along for free.  Then we deal with it appropriately when
/applying/ the substitution in `simplInId`.

Note [Optimising reflexivity]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
It's important (for compiler performance) to get rid of reflexivity as soon
as it appears.  See #11735, #14737, and #15019.

In particular, we want to behave well on

 *  e |> co1 |> co2
    where the two happen to cancel out entirely. That is quite common;
    e.g. a newtype wrapping and unwrapping cancel.


 * (f |> co) @t1 @t2 ... @tn x1 .. xm
   Here we will use pushCoTyArg and pushCoValArg successively, which
   build up SelCo stacks.  Silly to do that if co is reflexive.

However, we don't want to call isReflexiveCo too much, because it uses
type equality which is expensive on big types (#14737 comment:7).

A good compromise (determined experimentally) seems to be to call
isReflexiveCo
 * when composing casts, and
 * at the end

In investigating this I saw missed opportunities for on-the-fly
coercion shrinkage. See #15090.

Note [Avoid re-simplifying coercions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In some benchmarks (with deeply nested cases) we successively push
casts onto the SimplCont.  We don't want to call the coercion optimiser
on each successive composition -- that's at least quadratic.  So:

* The CastIt constructor in SimplCont has a `sc_opt :: Bool` flag to
  record whether the coercion optimiser has been applied to the coercion.

* In `simplCast`, when we see (Cast e co), we simplify `co` to get
  an OutCoercion, and built a CastIt with sc_opt=True.

  Actually not quite: if we are simplifying the result of inlining an
  unfolding (seInlineDepth > 0), then instead of /optimising/ it again,
  just /substitute/ which is cheaper.  See `simplCoercion`.

* In `pushCast` if we combine this new coercion with an existing one,
  we build a CastIt for (co1 ; co2) with sc_opt=False.

* When unpacking a CastIt, in `rebuild`, we optimise the (presumably
  composed) coercion if sc_opt=False; this is done by `optOutCoercion`.

* When duplicating a continuation in `mkDupableContWithDmds`, before
  duplicating a CastIt, optimise the coercion. Otherwise we'll end up
  optimising it separately in the duplicate copies.

* See also Note [The MOutCoercion field of ContEx]
-}

optOutCoercion :: SimplEnvIS -> OutCoercion -> Bool -> OutCoercion
-- See Note [Avoid re-simplifying coercions]
optOutCoercion env co already_optimised
  | already_optimised = co  -- Ditto
  | otherwise         = optCoercion opts empty_subst co
  where
    empty_subst = mkEmptySubst (seInScope env)
    opts = seOptCoercionOpts env

addCastMCo :: MOutCoercion -> SimplCont -> SimplCont
-- Simpler version of pushCastMCo when we are certain that
-- the cast should be at the top; i.e. cont is Stop or StrictArg
addCastMCo MRefl    cont = cont
addCastMCo (MCo co) cont = CastIt { sc_co = co, sc_opt = False, sc_cont = cont }

pushCastMCo :: SimplEnv -> MOutCoercion -> SimplCont -> SimplCont
pushCastMCo _env MRefl    cont = cont
pushCastMCo env  (MCo co) cont = pushCast env co cont

pushCast :: SimplEnv -> OutCoercion -> SimplCont -> SimplCont
-- See Note [pushCast]
pushCast env co cont
  | isReflCo co = cont     -- See Note [Optimising reflexivity]
  | otherwise   = go co True cont
  where

    -- ToDo:   pushCast Refl (ApplylToVal arg1 (ApplyToVal arg2 ...))
    --         will do lots of unnecessary work.
    go :: OutCoercion -> Bool -> SimplCont -> SimplCont
    go co1 _ (CastIt { sc_co = co2, sc_cont = cont })  -- See Note [Optimising reflexivity]
      = go (mkTransCo co1 co2) False cont
                  -- False: (mkTransCo co1 co2) is not fully optimised
                  -- See Note [Avoid re-simplifying coercions]

    go co co_is_opt (ApplyToTy { sc_arg_ty = arg_ty, sc_cont = tail })
      | Just (tyL, arg_ty', m_co') <- pushCoTyArg co arg_ty
      = {-#SCC "addCoerce-pushCoTyArg" #-}
        ApplyToTy { sc_arg_ty  = arg_ty'
                  , sc_cont    = go_mco m_co' co_is_opt tail
                  , sc_hole_ty = tyL }
                       -- NB!  As the cast goes past, the
                       -- type of the hole changes (#16312)

    -- (f |> co) arg   ===>   (f (arg |> co1)) |> co2
    -- where   co :: (s1->s2) ~ (t1->t2)
    --         co1 :: t1 ~ s1
    --         co2 :: s2 ~ t2
    go co co_is_opt cont@(ApplyToVal { sc_arg = arg, sc_cont = tail })
      | not co_is_opt
      = -- pushCoValArg duplicates the coercion, so optimise first
        go (optOutCoercion (zapSubstEnv env) co co_is_opt) True cont

      | Just (tyL, m_co1, m_co2) <- pushCoValArg co
      = {-#SCC "addCoerce-pushCoValArg" #-}
        -- See Note [The MOutCoercion field of ContEx]
        cont { sc_arg     = mkCloCastMCo arg m_co1
             , sc_cont    = go_mco m_co2 True tail
             , sc_hole_ty = tyL }

    go co co_is_opt cont
      | isReflCo co = cont  -- Having this at the end makes a huge
                            -- difference in T12227, for some reason
                            -- See Note [Optimising reflexivity]
      | otherwise = CastIt { sc_co = co, sc_opt = co_is_opt, sc_cont = cont }

        -- If the first parameter is MRefl, then simplifying revealed a
        -- reflexive coercion. Omit.
    go_mco :: MOutCoercion -> Bool -> SimplCont -> SimplCont
    go_mco MRefl    _   cont = cont
    go_mco (MCo co) opt cont = go co opt cont

mkCloCastMCo :: SimplClo -> MOutCoercion -> SimplClo
-- See Note [The MOutCoercion field of ContEx]
mkCloCastMCo clo               MRefl    = clo
mkCloCastMCo (DoneId v)        (MCo co) = DoneEx (mkCast (Var v) co) NotJoinPoint
mkCloCastMCo (DoneEx e _)      (MCo co) = DoneEx (mkCast e co)       NotJoinPoint
mkCloCastMCo (ContEx se e mco) (MCo co) = ContEx se e (mco `mkTransMCo` MCo co)

{- Note [pushCast]
~~~~~~~~~~~~~~~~~~
Function `pushCast` just pushes a cast onto the front of a continuation.
But it tries to push it /past/ application nodes:
   (<hole> |> co) arg  -->   (<hole> (arg |> co1)) |> co2
   where co1, co2 are gotten by decomposing `co`.

(PC1) It is tempting to try
     case (<hole> |> co) of {}  -->   case <hole> of {}
  But that risks losing an empty type, and thereby losing information for
  `exprIsDeadEndOrEmpty`.  For example
     newtype N = MkN Void
     f (MkN v) = case v of {}
  We start with
     case ((v::N) |> axN) of {}
  and we don't want to transform to
     case (v::N) of {}
-}

{- *********************************************************************
*                                                                      *
        Interesting arguments
*                                                                      *
********************************************************************* -}

{- Note [Interesting call context]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We want to avoid inlining an expression where there can't possibly be
any gain, such as in an argument position.  Hence, if the continuation
is interesting (eg. a case scrutinee that isn't just a seq, application etc.)
then we inline, otherwise we don't.

Previously some_benefit used to return True only if the variable was
applied to some value arguments.  This didn't work:

        let x = _coerce_ (T Int) Int (I# 3) in
        case _coerce_ Int (T Int) x of
                I# y -> ....

we want to inline x, but can't see that it's a constructor in a case
scrutinee position, and some_benefit is False.

Another example:

dMonadST = _/\_ t -> :Monad (g1 _@_ t, g2 _@_ t, g3 _@_ t)

....  case dMonadST _@_ x0 of (a,b,c) -> ....

we'd really like to inline dMonadST here, but we *don't* want to
inline if the case expression is just

        case x of y { DEFAULT -> ... }

since we can just eliminate this case instead (x is in WHNF).  Similar
applies when x is bound to a lambda expression.  Hence
contIsInteresting looks for case expressions with just a single
default case.

Note [No case of case is boring]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If we see
   case f x of <alts>

we'd usually treat the context as interesting, to encourage 'f' to
inline.  But if case-of-case is off, it's really not so interesting
after all, because we are unlikely to be able to push the case
expression into the branches of any case in f's unfolding.  So, to
reduce unnecessary code expansion, we just make the context look boring.
This made a small compile-time perf improvement in perf/compiler/T6048,
and it looks plausible to me.

Note [Seq is boring]
~~~~~~~~~~~~~~~~~~~~
Suppose
  f x = case v of
          True  -> Just x
          False -> Just (x-1)

Now consider these variants of
   case (f x) of ...

1. [Dead case binder]: inline f
      case f x of b{-dead-} { DEFAULT -> blah[no b] }
   Inlining (f x) will allow us to avoid ever allocating (Just x),
   since the case binder `b` is dead.  We will end up with a
     join point for blah, thus
         join j = blah in
         case v of { True -> j; False -> j }
   which will turn into (case v of DEFAULT -> blah)
   All good

2. [Live case binder, live alt binders]: inline f
       case f x of b { Just y -> blah[y,b] }
   Inlining (f x) will mean we still allocate (Just x),
   but we also get to bind `y` without fetching it out of the Just, thus
         join j y b = blah[y,b]
         case v of { True -> j x (Just x)
                   ; False -> let y = x-1 in j y (Just y) }
   Inlining (f x) has a small benefit, perhaps.
   (To T14955 it makes a surprisingly large difference of ~30% to inline here.)

3. [Live case binder, dead alt binders]: maybe don't inline f
      case f x of b { DEFAULT -> blah[b] }
   Inlining (f x) will still mean we allocate (Just x). We'd get:
         join j b = blah[b]
         case v of { True -> j (Just x); False -> j (Just (x-1)) }
   No new optimisations are revealed. Nothing is gained.
   (This is the situation in T22317.)

   A variant is when we have a data constructor with dead binders:
       case g x of b { (x{-dead-}, x{-dead-}) -> blah[b, no x, no y] }
   Instead of DEFAULT we have a single constructor alternative
   with all dead binders.  Again, no gain from inlining (f x)

4. [Live case binder, dead alt binders]: small f
   Suppose f is CPR'd, so it looks like
       f x = case $wf x of (# a #) -> Just a
   Then even in case (3) we want to inline:
      case f x of b { DEFAULT -> blah[b] }
   -->
      case $wf x of (# a #) ->
      let b = Just a in blah[b]
   This is very good; we now know a lot about `b` (instead of nothing)
   and `blah` might benefit.  Similarly if `f` has a join point
      f x = join $j y = Just y in ...
   Again the case (f x) is now consuming a constructor (Just y).

   This is very like the situation described in Note [RHS of lets]
   in GHC.Core.Opt.Simplify.Inline; (case e of b -> blah) is just
   like a strict `let`.

Conclusion: in interestingCallCtxt, a case-expression (i.e. Select continuation)
usually gives a CaseCtxt (cases 1,2); but when (cases 3,4):
  * It has a non-dead case-binder
  * It has one alternative
  * All the binders in the alternative are dead
then the `case` is just a strict let-binding, so use StrictArgCtxt.
StrictArgCtxt gives a small incentive for small functions to inline.
That incentive is what is needed in case (4).

(We do not use RhsCtxt, even though the `case` is like a strict let: RhsCtxt is
reserved for the RHS of things that end up as let-bindings, because `contIsRhs`
uses it to control eta-expansion.  StrictArgCtxt behaves like (RhsCtxt NonRecursive)
in `tryUnfolding`.)

Wrinkle (SB1).  The 'small incentive' is implemented by `calc_some_benefit` in
GHC.Core.Opt.Simplify.Inline.tryUnfolding.  We restrict the incentive just to
funtions that have unfolding guidance of `UnfWhen`, which particularly includes
wrappers created by CPR, exactly case (4) above.  Without this limitation I
got too much fruitless inlining, which led to regressions (#22317 is an example).
(An EvaldArg argument also makes a call in a StrictArgCtxt interesting; see
(IA2b) in Note [Interesting arguments].)

A good example of a function where this 'small incentive' is important is
GHC.Internal.Bignum.Integer where we ended up with calls like this:
     case (integerSignum a b) of r -> ...
but were failing to inline integerSignum, even though it always returns
a single constructor, so it is very helpful to inline it. There is also an
issue of confluence-of-the-simplifier.  Suppose we have
    f x = case x of r -> ...
and the Simplifier sees
    f (integerSigNum a b)
Because `f` scrutines `x`, the unfolding guidance for f gives a discount
for `x`; and that discount makes interestingCallContext for the context
`f <>` return DiscArgCtxt, which again gives that incentive.  We don't want
the incentive to disappear when we inline `f`!

Note [Call contexts for strict positions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When the continuation of a call (f e1 .. en) is "strict but not a case
that decomposes the result", which CallCtxt should we use?  There are five
situations, and they get three different CallCtxts:

  Situation                                        CallCtxt         Made by
  ---------------------------------------------------------------------------------
  (CC1) RHS of a let:       let x = f e in b       RhsCtxt          mkRhsStop
  (CC2) Strict arg of a data constructor:          StrictFieldCtxt  strictArgContext
                            K (f e)
  (CC3) Strict arg of an ordinary function:        StrictArgCtxt    strictArgContext
                            g (f e), g strict
  (CC4) A seq:              case f e of r { DEFAULT -> b }
                            (see Note [Seq is boring])
                                                   StrictArgCtxt    interestingCallContext
  (CC5) A strict let:       StrictBind continuation RhsCtxt         interestingCallContext

In `tryUnfolding`, all three CallCtxts behave the same way for INLINE functions
(UnfWhen guidance): the call counts as interesting (if the function has arity
> 0).  See Note [RHS of lets] in GHC.Core.Opt.Simplify.Inline.  They differ as
follows:

* RhsCtxt is used /only/ for things that end up as let-bindings, (CC1) and
  (CC5), because `contIsRhs` uses it to control eta-expansion; see `mkLam`.
  That is why (CC3) and (CC4) don't use RhsCtxt, even though they are a bit
  like a strict let.  (Strictly speaking (CC5) does not always end up as a
  let; but it does not reach `contIsRhs` either, so the choice doesn't matter.)

* StrictArgCtxt, (CC3) and (CC4): the continuation consumes the value in a
  non-trivial way: a strict function will scrutinise it, and a seq is followed
  by code that uses it.  An EvaldArg argument counts as interesting here; see
  (IA2b) in Note [Interesting arguments].

* StrictFieldCtxt, (CC2): the continuation consumes the value in a very boring
  way: it is just stored in a constructor field.  An EvaldArg does /not/ count
  as interesting here.  But we cannot use BoringCtxt, because we still want to
  inline INLINE functions.

Test cases and benchmarks that show each case:

  (CC1)  Note [RHS of lets] in GHC.Core.Opt.Simplify.Inline
  (CC2)  T18140: `maMB` must /not/ inline into the strict fields of `D`, even
         though its arguments are evaluated (they come from strict fields too).
         nofib hartel/fft: in Data.Complex, `(x+x') :+ (y+y')` must inline the
         INLINE (+) on Double (`plusDouble`); with BoringCtxt it is 10% slower.
  (CC3)  nofib boyer2: see the comment on `strictArgContext`.
         T28158: the innermost `reverse xs` (xs evaluated, StrictArgCtxt) inlines.
  (CC4)  T22317: `m` must not inline in a seq when its arguments are not
         interesting; see (SB1) in Note [Seq is boring].
         nofib bernouilli, rsa, primetest: `mwaTrimZeroes# mwa s` (s evaluated)
         and `bigNatIsZero# bn` (bn a case binder) in GHC.Internal.Bignum
         should inline; see (IA2b) in Note [Interesting arguments].
         Test T28169b has small copies of these.
  (CC5)  No specific test.
-}

lazyArgContext :: ArgInfo -> CallCtxt
-- Use this for lazy arguments
lazyArgContext (ConArgInfo { ai_encl = encl_rules })
  | encl_rules = RuleArgCtxt
  | otherwise  = BoringCtxt
lazyArgContext (ArgInfo { ai_encl = encl_rules, ai_discs = discs })
  = lazyArgCallCtxt encl_rules discs

lazyArgCallCtxt :: Bool -> Infinite Int -> CallCtxt
-- Same as lazyArgContext, but taking the relevant pieces of the ArgInfo
lazyArgCallCtxt encl_rules discs
  | encl_rules                    = RuleArgCtxt
  | Inf disc _ <- discs, disc > 0 = DiscArgCtxt  -- Be keener here
  | otherwise                     = BoringCtxt   -- Nothing interesting

strictArgContext :: ArgInfo -> CallCtxt
-- Use this for strict arguments
-- See Note [Call contexts for strict positions]
strictArgContext (ConArgInfo { ai_encl = encl_rules })
  | encl_rules = RuleArgCtxt
  | otherwise  = StrictFieldCtxt
  -- A strict argument of a data constructor: the
  -- argument is consumed in a very boring way, just stored in the constructor.
  -- But we still want INLINE functions to inline, so not BoringCtxt.
  -- See (IA2b) in Note [Interesting arguments]
strictArgContext (ArgInfo { ai_encl = encl_rules, ai_discs = discs })
  | encl_rules                    = RuleArgCtxt
  | Inf disc _ <- discs, disc > 0 = DiscArgCtxt  -- Be keener here
  | otherwise                     = StrictArgCtxt
      -- Why StrictArgCtxt?  if we see f (g x), and f is strict, we
      -- want to be a bit more eager to inline g, because it may
      -- expose an eval (on x perhaps) that can be eliminated or
      -- shared. I saw this in nofib 'boyer2', RewriteFuns.onewayunify1
      -- It's worth an 18% improvement in allocation for this
      -- particular benchmark; 5% on 'mate' and 1.3% on 'multiplier'
      --
      -- StrictArgCtxt behaves like (RhsCtxt NonRecursive), because it's a bit like
      --   let a = g x in f a
      -- but we don't use RhsCtxt, because that is reserved for things that
      -- end up as let-bindings; see Note [Call contexts for strict positions]

interestingCallContext :: SimplEnv -> SimplCont -> CallCtxt
-- See Note [Interesting call context]
interestingCallContext env cont
  = interesting cont
  where
    interesting (Select {sc_alts=alts, sc_bndr=case_bndr})
      | not (seCaseCase env)         = BoringCtxt -- See Note [No case of case is boring]
      | [Alt _ bs _] <- alts
      , all isDeadBinder bs
      , not (isDeadBinder case_bndr) = StrictArgCtxt
          -- See Note [Seq is boring], and (CC4) in Note [Call contexts for strict positions]
      | otherwise                    = CaseCtxt


    interesting (ApplyToVal {}) = ValAppCtxt
        -- Can happen if we have (f Int |> co) y
        -- If f has an INLINE prag we need to give it some
        -- motivation to inline. See Note [Cast then apply]
        -- in GHC.Core.Unfold

    interesting (StrictArg { sc_fun = fun }) = strictArgContext fun
    interesting (StrictBind {})              = RhsCtxt NonRecursive
      -- See (CC5) in Note [Call contexts for strict positions]
    interesting (Stop _ cci _)               = cci
    interesting (TickIt _ k)                 = interesting k
    interesting (ApplyToTy { sc_cont = k })  = interesting k
    interesting (CastIt { sc_cont = k })     = interesting k
        -- If this call is the arg of a strict function, the context
        -- is a bit interesting.  If we inline here, we may get useful
        -- evaluation information to avoid repeated evals: e.g.
        --      x + (y * z)
        -- Here the contIsInteresting makes the '*' keener to inline,
        -- which in turn exposes a constructor which makes the '+' inline.
        -- Assuming that +,* aren't small enough to inline regardless.
        --
        -- It's also very important to inline in a strict context for things
        -- like
        --              foldr k z (f x)
        -- Here, the context of (f x) is strict, and if f's unfolding is
        -- a build it's *great* to inline it here.  So we must ensure that
        -- the context for (f x) is not totally uninteresting.

contHasRules :: SimplCont -> Bool
-- If the argument has form (f x y), where x,y are boring,
-- and f is marked INLINE, then we don't want to inline f.
-- But if the context of the argument is
--      g (f x y)
-- where g has rules, then we *do* want to inline f, in case it
-- exposes a rule that might fire.  Similarly, if the context is
--      h (g (f x x))
-- where h has rules, then we do want to inline f.  So contHasRules
-- tries to see if the context of the f-call is a call to a function
-- with rules.
--
-- The ai_encl flag makes this happen; if it's
-- set, the inliner gets just enough keener to inline f
-- regardless of how boring f's arguments are, if it's marked INLINE
--
-- The alternative would be to *always* inline an INLINE function,
-- regardless of how boring its context is; but that seems overkill
-- For example, it'd mean that wrapper functions were always inlined
contHasRules cont
  = go cont
  where
    go (ApplyToVal { sc_cont = cont }) = go cont
    go (ApplyToTy  { sc_cont = cont }) = go cont
    go (CastIt { sc_cont = cont })     = go cont
    go (StrictArg { sc_fun = fun })    = argInfoHasRules fun
    go (Stop _ RuleArgCtxt _)          = True
    go (TickIt _ c)                    = go c
    go (Select {})                     = False
    go (StrictBind {})                 = False      -- ??
    go (Stop _ _ _)                    = False

{- Note [Interesting arguments]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An argument is interesting if it deserves a discount for unfoldings
with a discount in that argument position.  The idea is to avoid
unfolding a function that is applied only to variables that have no
unfolding (i.e. they are probably lambda bound): f x y z There is
little point in inlining f here.

Generally, *values* (like (C a b) and (\x.e)) deserve discounts.  But
we must look through lets, eg (let x = e in C a b), because the let will
float, exposing the value, if we inline.  That makes it different to
exprIsHNF.

Before 2009 we said it was interesting if the argument had *any* structure
at all; i.e. (hasSomeUnfolding v).  But does too much inlining; see #3016.

But we don't regard (f x y) as interesting, unless f is unsaturated.
If it's saturated and f hasn't inlined, then it's probably not going
to now!

Wrinkles:

(IA1) Conlike is interesting.
   Consider
           f d = ...((*) d x y)...
           ... f (df d')...
   where df is con-like. Then we'd really like to inline 'f' so that the
   rule for (*) (df d) can fire.  To do this
     a) we give a discount for being an argument of a class-op (eg (*) d)
     b) we say that a con-like argument (eg (df d)) is interesting

(IA2) OtherCon.
   interestingArg returns
      (a) EvaldArg for an arg with an OtherCon [] unfolding
      (b) ValueArg for an arg with an OtherCon [c1,c2..] unfolding.

   Reason for (a).  Knowing only that an argument is evaluated, but not which
   constructor it is, tells us little about what inlining will achieve.  So an
   EvaldArg is a weak signal, treated specially in two ways:

   (IA2a) An EvaldArg attracts no argument discount (see `mk_arg_discount` in
     GHC.Core.Opt.Simplify.Inline.computeDiscount).  The function's body might
     scrutinise the argument, but we don't know which branch will be taken,
     so we can't expect the inlined code to shrink.  (In GHC.Internal.Bignum.Integer
     I once found that I was inlining a pretty big function when all we knew
     was that its arguments were evaluated.  That in turn made the enclosing
     function too big to inline elsewhere.)

   (IA2b) An EvaldArg does count as "interesting" for `calc_some_benefit` in
     `tryUnfolding`, so a function that is /small enough/ anyway can inline;
     /except/ when the call context is BoringCtxt or StrictFieldCtxt.

   Why does (IA2b) count EvaldArg as interesting at all?  Because of calls like
   this in GHC.Internal.Bignum:
       case mwaTrimZeroes# mwa s of s1 { DEFAULT -> ... }
   Here `s` is a state token bound by an unboxed-tuple pattern, so it has an
   OtherCon [] unfolding; and the context is a seq (StrictArgCtxt, see
   Note [Seq is boring]).  mwaTrimZeroes# is small, and its loop usually
   exits after one iteration, so the call/return overhead is a significant
   part of its cost.  Similarly `bigNatIsZero# bn`, where `bn` is a case binder.
   If EvaldArg was not interesting, nothing about these calls would be
   interesting, and they would not inline; nofib 'bernouilli', 'rsa',
   'primetest' were 1-2% worse (Dec 2026).  Test T28169b has small copies of
   both.  Inlining bigNatIsZero# is particularly valuable because its test
   often CSEs with an enclosing test of the same size, and then disappears.

   Why exclude BoringCtxt and StrictFieldCtxt in (IA2b)?  Consider test T18140:
      data D = D !(Maybe Bool) ... !(Maybe Bool)
      maMB :: Maybe Bool -> Maybe Bool -> Maybe Bool
      maD (D x1 ... x18) (D y1 ... y18) = D (maMB x1 y1) ... (maMB x18 y18)
   The xi and yi come from strict fields, so they have OtherCon [] unfoldings.
   But each call (maMB xi yi) is a strict argument of the data constructor D,
   which consumes it in the most boring way: it just stores it.  If we inlined
   maMB here we would get 18 copies of its body, to no benefit, just bloating
   maD.  Hence StrictFieldCtxt (see `strictArgContext`), in which an EvaldArg
   does not count.  (We cannot simply use BoringCtxt for a strict field, because
   we /do/ want to inline INLINE functions there: e.g. in Data.Complex we have
      (x :+ y) + (x' :+ y') = (x+x') :+ (y+y')
   and we really want to inline the (+) on Double; nofib 'hartel/fft' was
   10% worse without that inlining.)

   This remains delicate.  On the one hand `maMB` in T18140 (above) shows that
   an EvaldArg cannot simply be made more interesting.  On the other, sometimes
   inlining a tiny function applied to an evaluated argument /is/ very
   beneficial, because the /result/ is scrutinised downstream; mkSymMCo in the
   type-family rewriter is an example.  We use INLINE pragmas for those
   functions: see Note [Inline tiny MCo functions] in GHC.Core.TyCo.Make.

   Reason for (b): we want to inline integerCompare here
     integerLt# :: Integer -> Integer -> Bool#
     integerLt# (IS x) (IS y)                  = x <# y
     integerLt# x y | LT <- integerCompare x y = 1#
     integerLt# _ _                            = 0#

(IA3) Rubbish literals.
   In a worker we might see
     $wfoo x = let y = RUBBISH in
               ...(g y True)...
   where `g` has a wrapper that discards its first argment.  We really really
   want to inline g's wrapper, to expose that it discards its RUBBISH arg.
   That may not happen if RUBBISH looks like TrivArg, so we use NonTrivArg
   instead.  See #26722.  (This reverses the plan in #20035, but the problem
   reported there appears to have gone away.)

(IA4) Consider a call `f (g x)`. If `f` has a an argument discount on its argument,
   then f's body scrutinises its argument in a `case` expression, or perhaps applies
   it.  We give the arg `(g x)` an ArgSummary of `NonTrivArg` so that `f` has a bit
   of encouragment to inline in these cases.

   Now consider `let y = g x in f y`.  Now we have to look through y's unfolding.
   When should we do so?  Suppose we did inline `f` so we ended up with
       let y = g x in ...(case y of alts)...
   Then we'll call `exprIsConApp_maybe` on `y`; and that looks through "expandable"
   unfoldings; indeed that's the whole purpose of `exprIsExpanadable`. See
   Note [exprIsExpandable] in GHC.Core.Utils.

   Conclusion: `interestingArg` should give some encouragement (NonTrivArg) to `f`
   when the argument is expandable. Hence `uf_expandable` in the `Var` case.

(IA5) We are keen to inline a higher-order function applied to lambda, e.g.
             f (\x. blah)
  where
    f h = ...(h xs)...
  Doing so specialises `f` to the particular argument which can make a
  big difference.  Note, however, that we don't want to be defeated if
  the lambda is let-bound:
      let h = (\x.blah)
      in ...f h...
  So we need to look through h's unfolding.

  This makes parser combinators, which are usually applied to functions,
  rather keen to inline, so whether they do so is mostly decided by their
  size.  Test T17516 is a delicate example: if `max` on positions inlines
  into the combinators in T17516A, the combinators are too big to inline into
  the client module T17516; if not (because max's arguments are merely
  evaluated, see (IA2)), they are small and do inline, making T17516 itself
  slower to compile.  But inlining makes the code better too, with fewer
  unknown calls.
-}

interestingArg :: SimplEnv -> SimplClo -> ArgSummary
-- See Note [Interesting arguments]
interestingArg env clo
  = go_clo env 0 clo
  where
    go_clo _   n (DoneId v)       = go_var n v
    go_clo env n (DoneEx e _)     = go (zapSubstEnv env)          n e
    go_clo env n (ContEx se e _)  = go (se `setInScopeFromE` env) n e

    -- n is # value args to which the expression is applied
    go env n (Var v) = go_clo env n (substId env v)

    go _   _ (Lit l)
       | isLitRubbish l        = NonTrivArg -- See (IA3) in Note [Interesting arguments]
       | otherwise             = ValueArg
    go _   _ (Type _)          = TrivArg
    go _   _ (Coercion _)      = TrivArg
    go env n (App fn (Type _)) = go env n fn
    go env n (App fn _)        = go env (n+1) fn
    go env n (Tick _ a)        = go env n a
    go env n (Cast e _)        = go env n e
    go env n (Lam v e)
       | isTyVar v             = go env n e
       | n>0                   = NonTrivArg     -- (\x.b) e   is NonTriv
       | otherwise             = ValueArg       -- (\x.b)     is Value: see (IA5)
    go _ _ (Case {})           = NonTrivArg
    go env n (Let b e)         = case go env' n e of
                                   ValueArg -> ValueArg
                                   _        -> NonTrivArg
                               where
                                 env' = env `addNewInScopeIds` bindersOf b

    go_var n v
       | isConLikeId v = ValueArg   -- Experimenting with 'conlike' rather that
                                    --    data constructors here (includes DFuns)
                                    --    see (IA1) in Note [Interesting arguments]
       | idArity v > n = ValueArg   -- See (IA5) in Note [Interesting arguments]
       | n > 0         = NonTrivArg -- Saturated or unknown call
       | otherwise  -- n==0, no value arguments; look for an interesting unfolding
       = case idUnfolding v of
           OtherCon [] -> EvaldArg     -- It's evaluated, but that's all we know
           OtherCon _  -> ValueArg     -- Evaluated and we know it isn't these constructors
                                       -- See (IA2) in Note [Interesting arguments]
           DFunUnfolding {} -> ValueArg   -- We know that idArity=0
           CoreUnfolding{ uf_cache = cache }
             | uf_is_conlike cache -> ValueArg    -- Includes constructor applications
             | uf_expandable cache -> NonTrivArg  -- See (IA4)
             | otherwise           -> TrivArg
           BootUnfolding           -> TrivArg
           NoUnfolding             -> TrivArg


{- *********************************************************************
*                                                                      *
                  SimplMode
*                                                                      *
********************************************************************* -}

updModeForStableUnfoldings :: ActivationGhc -> SimplMode -> SimplMode
-- See Note [The environments of the Simplify pass]
-- See Note [Simplifying inside stable unfoldings]
updModeForStableUnfoldings unf_act current_mode
  = current_mode
    { sm_phase = phaseForRuleOrUnf (sm_phase current_mode) unf_act
        -- See Note [What is active in the RHS of a RULE or unfolding?]
    , sm_eta_expand = False
        -- See Note [Eta expansion in stable unfoldings and rules]
    , sm_inline     = True
    , sm_inline_con_joins = False
        -- See (DJ3) in Note [Duplicating join points] in GHC.Core.Opt.Simplify.Iteration
   -- sm_rules: just inherit; sm_rules might be "off" because of -fno-enable-rewrite-rules
    }

updModeForRuleLHS :: SimplMode -> SimplMode
-- See Note [Simplifying rules]
-- See Note [The environments of the Simplify pass]
updModeForRuleLHS current_mode
  = current_mode { sm_phase        = SimplPhase InitialPhase -- doesn't matter
                 , sm_inline       = False
                      -- See Note [Do not expose strictness if sm_inline=False]
                 , sm_rules        = False
                 , sm_cast_swizzle = False
                      -- See Note [Cast swizzling on rule LHSs]
                 , sm_eta_expand   = False }

updModeForRuleRHS :: ActivationGhc -> SimplMode -> SimplMode
updModeForRuleRHS rule_act current_mode =
  current_mode
    -- See Note [What is active in the RHS of a RULE or unfolding?]
    { sm_phase = phaseForRuleOrUnf (sm_phase current_mode) rule_act
    , sm_eta_expand = False
        -- See Note [Eta expansion in stable unfoldings and rules]
    }

-- | `phaseForRuleOrUnf` computes the phase range to use when
-- simplifying the RHS of a rule or of a stable unfolding.
--
-- This subtle function implements the careful plan described in
-- See Note [What is active in the RHS of a RULE or unfolding?]
phaseForRuleOrUnf
  :: SimplPhase    -- ^ the current simplifier phase
  -> ActivationGhc -- ^ the activation of the RULE or stable unfolding
  -> SimplPhase
phaseForRuleOrUnf current_phase act
  | start == end
  = SimplPhase start
  | otherwise
  = SimplPhaseRange start end
  where
    start, end :: CompilerPhase
    start = beginPhase act `earliestPhase` simplStartPhase current_phase
    end   = endPhase   act `latestPhase`   simplEndPhase   current_phase
    -- The beginPhase/endPhase           implements (WAR1)
    -- The simplStartPhase/simplEndPhase implements (WAR2)
    -- of Note [What is active in the RHS of a RULE or unfolding?]

{- Note [Simplifying rules]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
When simplifying a rule LHS, refrain from /any/ inlining or applying
of other RULES. Doing anything to the LHS is plain confusing, because
it means that what the rule matches is not what the user
wrote. c.f. #10595, and #10528.

* sm_inline, sm_rules: inlining (or applying rules) on rule LHSs risks
  introducing Ticks into the LHS, which makes matching
  trickier. #10665, #10745.

  Doing this to either side confounds tools like HERMIT, which seek to reason
  about and apply the RULES as originally written. See #10829.

  See also Note [Do not expose strictness if sm_inline=False]

* sm_eta_expand: the template (LHS) of a rule must only mention coercion
  /variables/ not arbitrary coercions.  See Note [Casts in the template] in
  GHC.Core.Rules.  Eta expansion can create new coercions; so we switch
  it off.

There is, however, one case where we are pretty much /forced/ to transform the
LHS of a rule: postInlineUnconditionally. For instance, in the case of

    let f = g @Int in f

We very much want to inline f into the body of the let. However, to do so (and
be able to safely drop f's binding) we must inline into all occurrences of f,
including those in the LHS of rules.

This can cause somewhat surprising results; for instance, in #18162 we found
that a rule template contained ticks in its arguments, because
postInlineUnconditionally substituted in a trivial expression that contains
ticks. See Note [Tick annotations in RULE matching] in GHC.Core.Rules for
details.

Note [Cast swizzling on rule LHSs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In the LHS of a RULE we may have
       (\x. blah |> CoVar cv)
where `cv` is a coercion variable.  Critically, we really only want
coercion /variables/, not general coercions, on the LHS of a RULE.  So
we don't want to swizzle this to
      (\x. blah) |> (Refl xty `FunCo` CoVar cv)
So we switch off cast swizzling in updModeForRuleLHS.

Note [Eta expansion in stable unfoldings and rules]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
SPJ Jul 22: whether or not eta-expansion is switched on in a stable
unfolding, or the RHS of a RULE, seems to be a bit moot. But switching
it on adds clutter, so I'm experimenting with switching off
eta-expansion in such places.

In the olden days, we really /wanted/ to switch it off.

    Old note: If we have a stable unfolding
      f :: Ord a => a -> IO ()
      -- Unfolding template
      --    = /\a \(d:Ord a) (x:a). bla
    we do not want to eta-expand to
      f :: Ord a => a -> IO ()
      -- Unfolding template
      --    = (/\a \(d:Ord a) (x:a) (eta:State#). bla eta) |> co
    because now specialisation of the overloading doesn't work properly
    (see Note [Specialisation shape] in GHC.Core.Opt.Specialise), #9509.
    So we disable eta-expansion in stable unfoldings.

But this old note is no longer relevant because the specialiser has
improved: see Note [Account for casts in binding] in
GHC.Core.Opt.Specialise.  So we seem to have a free choice.

Note [What is active in the RHS of a RULE or unfolding?]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose we have either a RULE or a stable unfolding with an explicit activation:

  {-# RULE "R" [p] lhs = rhs #-}
  {-# INLINE [p] foo #-}

We should do some modest rules/inlining stuff in the right-hand sides, partly to
eliminate senseless crap, and partly to break the recursive knots generated by
instance declarations. However, we have to be careful about precisely which
rules/inlinings are active. In particular:

  a) Rules/inlinings that *cease* being active before p should not apply.
  b) Rules/inlinings that only become active *after* p should also not apply.

In the rest of this Note, we will focus on rules, but everything applies equally
to the RHSs of stable unfoldings.

Our carefully crafted plan is as follows:

  -------------------------------------------------------------
  When simplifying the RHS of a RULE R with activation range A,
  fire only other rules R' that are active
      (WAR1) throughout all of A
      (WAR2) in the current phase
  See `phaseForRuleOrUnf`.
  -------------------------------------------------------------

Reasons for (WAR1):
  * R might fire in any phase in A. Then R' can fire only if R' is active in that
    phase. If not, it's not safe to unconditionally fire R' in the RHS of R.

Reasons for (WAR2):
  * If A is empty (e.g. a NOINLINE pragma, so the unfolding is never active)
    we don't want to vacuously satisfy (WAR1) and thereby fire /all/ RULES in
    the unfolding.  Two RULES may be crafted so that they are never simultaneously
    active, and will loop if they are.

  * Suppose we are in Phase 2, looking at a stable unfolding for INLINE [1].
    If we just do (WAR1) we will fire RULES active in phase 1; but the
    occurrence analyser ignores any rules not active in the current phase.
    So occ-anal may fail to detect a loop breaker; see #26826 for details.
    See Note [Rules and loop breakers] in GHC.Core.Opt.OccurAnal.

  * Aesthetically, this means that when the simplifer is in phase N, it
    won't switch to a phase-range that doesn't include N (e.g. might be later
    than N).  This is what caused #26826.

  * Also note that as the current phase advances, it'll eventually be inside
    the range specified by (WAR1), and hence will not widen the range.
    Unless the latter is empty, of course.

This plan is implemented by:

  1. Setting the simplifier phase to the /range/ of phases
     corresponding to the start/end phases of the rule's activation, implementing
     (WAR1) and (WAR2). This happens in `phaseForRuleOrUnf`.

  2. When checking whether another rule is active, we use the function
       isActive :: SimplPhase -> Activation -> Bool
     from GHC.Core.Opt.Simplify.Env, which checks whether the other rule is
     active throughout the whole range of phases.

You might wonder about a situation such as the following:

  module M1 where
    {-# RULES "r1" [1] lhs1 = rhs1 #-}
    {-# RULES "r2" [2] lhs2 = rhs2 #-}

    Current simplifier phase: 1

It looks tempting to use "r1" when simplifying the RHS of "r2", yet we
**must not** do so: for any module M that imports M1, we are going to start
simplification in M starting at InitialPhase, and we will see the
fully simplified rules RHSs imported from M1.

Conclusion: stick to the plan.

Note [Simplifying inside stable unfoldings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We must take care with simplification inside stable unfoldings (which come from
INLINE pragmas).

First, consider the following example
        let f = \pq -> BIG
        in
        let g = \y -> f y y
            {-# INLINE g #-}
        in ...g...g...g...g...g...
Now, if that's the ONLY occurrence of f, it might be inlined inside g,
and thence copied multiple times when g is inlined. HENCE we treat
any occurrence in a stable unfolding as a multiple occurrence, not a single
one; see Note [Occurrences in stable unfoldings and RULES] in GHC.Core.Opt.OccurAnal.

Second, we must be careful when simplifying the RHS that we do not apply RULES
which are not active over the whole active range of the stable unfolding.
This is all explained in Note [What is active in the RHS of a RULE or unfolding?].

For example,
        {-# INLINE f #-}
        f x = ...g...

        {-# NOINLINE [1] g #-}
        g y = ...

        {-# RULE h g = ... #-}
Here we must not inline g into f's RHS, even when we get to phase 0,
because when f is later inlined into some other module we want the
rule for h to fire.

Similarly, consider
        {-# INLINE f #-}
        f x = ...g...

        g y = ...
and suppose that there are auto-generated specialisations and a strictness
wrapper for g.  The specialisations get activation AlwaysActive, and the
strictness wrapper get activation (ActiveAfter 0).  So the strictness
wrepper fails the test and won't be inlined into f's stable unfolding. That
means f can inline, expose the specialised call to g, so the specialisation
rules can fire.
-}

getUnfoldingInRuleMatch :: SimplEnv -> InScopeEnv
-- When matching in RULE, we want to "look through" an unfolding
-- (to see a constructor) if *rules* are on, even if *inlinings*
-- are not.  A notable example is DFuns, which really we want to
-- match in rules like (op dfun) in gentle mode. Another example
-- is 'otherwise' which we want exprIsConApp_maybe to be able to
-- see very early on
getUnfoldingInRuleMatch env
  = ISE in_scope id_unf
  where
    in_scope = seInScope env
    id_unf   = whenActiveUnfoldingFun (isActive (sePhase env))
     -- When sm_rules was off we used to test for a /stable/ unfolding,
     -- but that seems wrong (#20941)

----------------------
activeRule :: SimplMode -> ActivationGhc -> Bool
-- Nothing => No rules at all
activeRule mode
  | not (sm_rules mode) = \_ -> False     -- Rewriting is off
  | otherwise           = isActive (sm_phase mode)

{-
************************************************************************
*                                                                      *
                  preInlineUnconditionally
*                                                                      *
************************************************************************

preInlineUnconditionally
~~~~~~~~~~~~~~~~~~~~~~~~
@preInlineUnconditionally@ examines a bndr to see if it is used just
once in a completely safe way, so that it is safe to discard the
binding inline its RHS at the (unique) usage site, REGARDLESS of how
big the RHS might be.  If this is the case we don't simplify the RHS
first, but just inline it un-simplified.

This is much better than first simplifying a perhaps-huge RHS and then
inlining and re-simplifying it.  Indeed, it can be at least quadratically
better.  Consider

        x1 = e1
        x2 = e2[x1]
        x3 = e3[x2]
        ...etc...
        xN = eN[xN-1]

We may end up simplifying e1 N times, e2 N-1 times, e3 N-3 times etc.
This can happen with cascades of functions too:

        f1 = \x1.e1
        f2 = \xs.e2[f1]
        f3 = \xs.e3[f3]
        ...etc...

THE MAIN INVARIANT is this:

        ----  preInlineUnconditionally invariant -----
   IF preInlineUnconditionally chooses to inline x = <rhs>
   THEN doing the inlining should not change the occurrence
        info for the free vars of <rhs>
        ----------------------------------------------

For example, it's tempting to look at trivial binding like
        x = y
and inline it unconditionally.  But suppose x is used many times,
but this is the unique occurrence of y.  Then inlining x would change
y's occurrence info, which breaks the invariant.  It matters: y
might have a BIG rhs, which will now be dup'd at every occurrence of x.


Even RHSs labelled InlineMe aren't caught here, because there might be
no benefit from inlining at the call site.

[Sept 01] Don't unconditionally inline a top-level thing, because that
can simply make a static thing into something built dynamically.  E.g.
        x = (a,b)
        main = \s -> h x

[Remember that we treat \s as a one-shot lambda.]  No point in
inlining x unless there is something interesting about the call site.

But watch out: if you aren't careful, some useful foldr/build fusion
can be lost (most notably in spectral/hartel/parstof) because the
foldr didn't see the build.  Doing the dynamic allocation isn't a big
deal, in fact, but losing the fusion can be.  But the right thing here
seems to be to do a callSiteInline based on the fact that there is
something interesting about the call site (it's strict).  Hmm.  That
seems a bit fragile.

Conclusion: inline top level things gaily until FinalPhase (the last
phase), at which point don't.

Note [pre/postInlineUnconditionally in gentle mode]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Even in gentle mode we want to do preInlineUnconditionally.  The
reason is that too little clean-up happens if you don't inline
use-once things.  Also a bit of inlining is *good* for full laziness;
it can expose constant sub-expressions.  Example in
spectral/mandel/Mandel.hs, where the mandelset function gets a useful
let-float if you inline windowToViewport

However, as usual for Gentle mode, do not inline things that are
inactive in the initial stages.

Note [Stable unfoldings and preInlineUnconditionally]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Surprisingly, do not pre-inline-unconditionally Ids with INLINE pragmas!
Example

   {-# INLINE f #-}
   f :: Eq a => a -> a
   f x = ...

   fInt :: Int -> Int
   fInt = f Int dEqInt

   ...fInt...fInt...fInt...

Here f occurs just once, in the RHS of fInt. But if we inline it there
it might make fInt look big, and we'll lose the opportunity to inline f
at each of fInt's call sites.  The INLINE pragma will only inline when
the application is saturated for exactly this reason; and we don't
want PreInlineUnconditionally to second-guess it. A live example is #3736.
    c.f. Note [Stable unfoldings and postInlineUnconditionally]

NB: this only applies for INLINE things. Do /not/ switch off
preInlineUnconditionally for

* INLINABLE. It just says to GHC "inline this if you like".  If there
  is a unique occurrence, we want to inline the stable unfolding, not
  the RHS.

* NONLINE[n] just switches off inlining until phase n.  We should
  respect that, but after phase n, just behave as usual.

* NoUserInlinePrag.  There is no pragma at all. This ends up on wrappers.
  (See #18815.)

Note [Top-level bottoming Ids]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Don't inline top-level Ids that are bottoming, even if they are used just
once, because FloatOut has gone to some trouble to extract them out.
Inlining them won't make the program run faster!

Note [Do not inline CoVars unconditionally]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Coercion variables appear inside coercions, and the RHS of a let-binding
is a term (not a coercion) so we can't necessarily inline the latter in
the former.
-}

preInlineLetUnconditionally
    :: SimplEnv -> TopLevelFlag -> InId
    -> InExpr -> SimplEnv   -- These two go together
    -> Maybe SimplEnv       -- Returned env has extended substitution
-- Precondition: rhs satisfies the let-can-float invariant
-- See Note [Core let-can-float invariant] in GHC.Core
-- Reason: we don't want to inline single uses, or discard dead bindings,
--         for unlifted, side-effect-ful bindings
preInlineLetUnconditionally env top_lvl bndr rhs rhs_env
  | not pre_inline_unconditionally           = Nothing
  | not active                               = Nothing
  | isTopLevel top_lvl && isDeadEndId bndr   = Nothing -- Note [Top-level bottoming Ids]
  | isCoVar bndr                             = Nothing -- Note [Do not inline CoVars unconditionally]
  | isExitJoinId bndr                        = Nothing -- Note [Do not inline exit join points]
                                                       -- in module Exitify
  | not (one_occ (idOccInfo bndr))           = Nothing
  | not (isStableUnfolding unf)              = Just $! (extend_subst_with rhs)

  -- See Note [Stable unfoldings and preInlineUnconditionally]
  | not (isInlinePragma inline_prag)
  , Just inl <- maybeUnfoldingTemplate unf   = Just $! (extend_subst_with inl)

  | otherwise                                = Nothing
  where
    unf = idUnfolding bndr

    -- The rhs is not yet simplified, so extend the envt with ContEx, which
    -- captures the lexical environment for us to restore in `simplInId`.
    extend_subst_with inl_rhs = extendIdSubst env bndr $! ContEx rhs_env inl_rhs MRefl

    one_occ IAmDead = True -- Happens in ((\x.1) v)
    one_occ OneOcc{ occ_n_br   = 1
                  , occ_in_lam = NotInsideLam }   = isNotTopLevel top_lvl || early_phase
    one_occ OneOcc{ occ_n_br   = 1
                  , occ_in_lam = IsInsideLam
                  , occ_int_cxt = IsInteresting } = canInlineInLam rhs
    one_occ _                                     = False

    pre_inline_unconditionally = sePreInline env
    active = isActive (sePhase env)
           $ inlinePragmaActivation inline_prag
             -- See Note [pre/postInlineUnconditionally in gentle mode]
    inline_prag = idInlinePragma bndr

    early_phase =
      case sePhase env of
        SimplPhase p -> p /= FinalPhase
        SimplPhaseRange _start end -> end /= FinalPhase
    -- If we don't have this early_phase test, consider
    --      x = length [1,2,3]
    -- The full laziness pass carefully floats all the cons cells to
    -- top level, and preInlineUnconditionally floats them all back in.
    -- Result is (a) static allocation replaced by dynamic allocation
    --           (b) many simplifier iterations because this tickles
    --               a related problem; only one inlining per pass
    --
    -- On the other hand, I have seen cases where top-level fusion is
    -- lost if we don't inline top level thing (e.g. string constants)
    -- Hence the final phase test: until the final phase, we take no special
    -- notice of top level things, but then we become more leery about inlining
    -- them.
    --
    -- What exactly to check in `early_phase` above is the subject of #17910.
    --
    -- !10088 introduced an additional Simplifier iteration in LargeRecord
    -- because we first FloatOut `case unsafeEqualityProof of ... -> I# 2#`
    -- (a non-trivial value) which we immediately inline back in.
    -- Ideally, we'd never have inlined it because the binding turns out to
    -- be expandable; unfortunately we need an iteration of the Simplifier to
    -- attach the proper unfolding and can't check isExpandableUnfolding right
    -- here.
    -- (Nor can we check for `exprIsExpandable rhs`, because that needs to look
    -- at the non-existent unfolding for the `I# 2#` which is also floated out.)

preInlineBetaUnconditionally
    :: SimplEnv -> Levity -> InId
    -> SimplClo             -- The argument
    -> Maybe SimplEnv       -- Returned env has extended substitution
-- Like preInlineLetUnconditionally, but for a beta-redex (\bndr. body) arg
-- The argument may or may not be already simplified (DoneEx or ContEx)
--
-- The binder is a lambda binder and so lacks most IdInfo;
--   see Note [Core binder IdInfo invariants]
--
-- Compared to preInlineLetUnconditionally we omit some checks:
--   * The binder is never top-level, so no need for the
--     Note [Top-level bottoming Ids] check, nor for `early_phase`
--   * A lambda binder is never a join point, so no need for the
--     Note [Do not inline exit join points] check
--   * A lambda binder never has an inline pragma, a stable unfolding, or RULES
--     (see `lamBndrInfoOK`), so no need to check activation, nor for
--     Note [Stable unfoldings and preInlineUnconditionally]
--
-- And we add one extra one
--   * Check the let-can-float invariant, and don't inline if not

preInlineBetaUnconditionally env levity bndr arg
  | assertPpr (lamBndrInfoOK bndr) (ppr bndr) $
    not pre_inline_unconditionally           = Nothing
  | isCoVar bndr                             = Nothing -- Note [Do not inline CoVars unconditionally]
  | not (one_occ (idOccInfo bndr))           = Nothing
  | needs_case_binding                       = Nothing  -- Enforce the let-can-float invariant
  | otherwise                                = Just $! extendIdSubst env bndr arg
    -- If the arg is not yet simplified, it is a ContEx, which captures the
    --    lexical environment for us to restore in `simplInId`.
    -- If the arg is already simplified, then it is a DoneEx;
    --    That makes `simplInId` call `simplOutExpr` which avoids re-simplifying
    --    the arg.
    -- See Note [Avoid repeated simplification] in GHC.Core.Opt.Simplify.Iteration
  where
    pre_inline_unconditionally = sePreInline env

    needs_case_binding = needsCaseBindingL levity rhs
    -- Ok to test an InExpr or OutExpr in needsCaseBindingL because
    -- exprOkForSpeculation is stable under simplification

    rhs :: CoreExpr   -- Can be InExpr or OutExpr, but here it does not matter
    rhs = case arg of
            ContEx _ e _ -> e          -- InExpr
            DoneEx e _   -> e          -- OutExpr
            DoneId v     -> Var v      -- OutExpr

    one_occ IAmDead = True -- Happens in ((\x.1) v)
    one_occ OneOcc{ occ_n_br   = 1
                  , occ_in_lam = NotInsideLam }   = True
    one_occ OneOcc{ occ_n_br   = 1
                  , occ_in_lam = IsInsideLam
                  , occ_int_cxt = IsInteresting } = canInlineInLam rhs
    one_occ _                                     = False


canInlineInLam :: CoreExpr -> Bool
-- Be very careful before inlining inside a lambda, because (a) we must not
-- invalidate occurrence information, and (b) we want to avoid pushing a
-- single allocation (here) into multiple allocations (inside lambda).
-- Inlining a *function* with a single *saturated* call would be ok, mind you.
--      || (if is_cheap && not (canInlineInLam rhs) then pprTrace "preinline" (ppr bndr <+> ppr rhs) ok else ok)
--      where
--              is_cheap = exprIsCheap rhs
--              ok = is_cheap && int_cxt

        --      int_cxt         The context isn't totally boring
        -- E.g. let f = \ab.BIG in \y. map f xs
        --      Don't want to substitute for f, because then we allocate
        --      its closure every time the \y is called
        -- But: let f = \ab.BIG in \y. map (f y) xs
        --      Now we do want to substitute for f, even though it's not
        --      saturated, because we're going to allocate a closure for
        --      (f y) every time round the loop anyhow.

        -- canInlineInLam => free vars of rhs are (Once in_lam) or Many,
        -- so substituting rhs inside a lambda doesn't change the occ info.
        -- Sadly, not quite the same as exprIsHNF.
canInlineInLam (Lit _)    = True
canInlineInLam (Cast e _) = canInlineInLam e
canInlineInLam (Lam b e)  = isRuntimeVar b || canInlineInLam e
canInlineInLam (Tick t e) = not (tickishIsCode t) && canInlineInLam e
canInlineInLam (Var v)    = case idOccInfo v of
                              OneOcc { occ_in_lam = IsInsideLam } -> True
                              ManyOccs {}                         -> True
                              _                                   -> False
canInlineInLam _          = False
  -- not ticks.  Counting ticks cannot be duplicated, and non-counting
  -- ticks around a Lam will disappear anyway.

{-
************************************************************************
*                                                                      *
                  postInlineUnconditionally
*                                                                      *
************************************************************************

postInlineUnconditionally
~~~~~~~~~~~~~~~~~~~~~~~~~
@postInlineUnconditionally@ decides whether to unconditionally inline
a thing based on the form of its RHS; in particular if it has a
trivial RHS.  If so, we can inline and discard the binding altogether.

NB: a loop breaker has must_keep_binding = True and non-loop-breakers
only have *forward* references. Hence, it's safe to discard the binding

NOTE: This isn't our last opportunity to inline.  We're at the binding
site right now, and we'll get another opportunity when we get to the
occurrence(s)

Note that we do this unconditional inlining only for trivial RHSs.
Don't inline even WHNFs inside lambdas; doing so may simply increase
allocation when the function is called. This isn't the last chance; see
NOTE above.

NB: Even inline pragmas (e.g. IMustBeINLINEd) are ignored here Why?
Because we don't even want to inline them into the RHS of constructor
arguments. See NOTE above

NB: At one time even NOINLINE was ignored here: if the rhs is trivial
it's best to inline it anyway.  We often get a=E; b=a from desugaring,
with both a and b marked NOINLINE.  But that seems incompatible with
our new view that inlining is like a RULE, so I'm sticking to the 'active'
story for now.

NB: unconditional inlining of this sort can introduce ticks in places that
may seem surprising; for instance, the LHS of rules. See Note [Simplifying
rules] for details.
-}

postInlineUnconditionally
    :: SimplEnv -> BindContext
    -> InId -> OutId    -- The binder (*not* a CoVar), including its unfolding
    -> OutExpr
    -> Bool
-- Precondition: rhs satisfies the let-can-float invariant
-- See Note [Core let-can-float invariant] in GHC.Core
-- Reason: we don't want to inline single uses, or discard dead bindings,
--         for unlifted, side-effect-ful bindings
postInlineUnconditionally env bind_cxt old_bndr bndr rhs
  | not active                  = False
  | isWeakLoopBreaker occ_info  = False -- If it's a loop-breaker of any kind, don't inline
                                        -- because it might be referred to "earlier"
  | isStableUnfolding unfolding = False -- Note [Stable unfoldings and postInlineUnconditionally]
  | isTopLevel (bindContextLevel bind_cxt)
                                = False -- Note [Top level and postInlineUnconditionally]
  | BC_Join {} <- bind_cxt      = uncondInlineJoin (seInlineConJoins env) rhs
                                        -- See (DJ1) of Note [Duplicating join points]
                                        --     in GHC.Core.Opt.Simplify.Iteration
  | exprIsTrivial rhs           = True
  | otherwise
  = case occ_info of
      OneOcc { occ_in_lam = in_lam, occ_int_cxt = int_cxt, occ_n_br = n_br }
        -- See Note [Inline small things to avoid creating a thunk]

        | n_br >= 100 -> False  -- See #23627

        | n_br == 1, NotInsideLam <- in_lam  -- One syntactic occurrence
        -> True                              -- See Note [Post-inline for single-use things]

--        | is_unlifted                        -- Unlifted binding, hence ok-for-spec
--        -> True                              -- hence cheap to inline probably just a primop
--                                             -- Not a big deal either way
-- No, this is wrong.  {v = p +# q; x = K v}.
-- Don't inline v; it'll just get floated out again. Stupid.

        | is_demanded
        -> False                            -- No allocation (it'll be a case expression in the end)
                                            -- so inlining duplicates code but nothing more
                                            -- This guard is essential to avoid exponential code
                                            -- duplication: see Note [Keeping demand info in
                                            -- StrictArg Plan A] in GHC.Core.Opt.Simplify.Iteration,
                                            -- esp (KD1) for bindings of unlifted type

        | otherwise
        -> work_ok in_lam int_cxt && (n_br == 1 || smallEnoughToInline uf_opts unfolding)
              -- Multiple syntactic occurences; but lazy, and small enough to dup
              -- ToDo: consider discount on smallEnoughToInline if int_cxt is true

      IAmDead -> True   -- This happens; for example, the case_bndr during case of
                        -- known constructor:  case (a,b) of x { (p,q) -> ... }
                        -- Here x isn't mentioned in the RHS, so we don't want to
                        -- create the (dead) let-binding  let x = (a,b) in ...

      _ -> False

  where
    work_ok NotInsideLam _              = True
    work_ok IsInsideLam  IsInteresting  = isCheapUnfolding unfolding
    work_ok IsInsideLam  NotInteresting = False
      -- NotInsideLam: outside a lambda, we want to be reasonably aggressive
      -- about inlining into multiple branches of case
      -- e.g. let x = <non-value>
      --      in case y of { C1 -> ..x..; C2 -> ..x..; C3 -> ... }
      -- Inlining can be a big win if C3 is the hot-spot, even if
      -- the uses in C1, C2 are not 'interesting'
      -- An example that gets worse if you add int_cxt here is 'clausify'

      -- InsideLam: check for acceptable work duplication, using isCheapUnfoldign
      -- int_cxt to prevent us inlining inside a lambda without some
      -- good reason.  See the notes on int_cxt in preInlineUnconditionally

--    is_unlifted = isUnliftedType (idType bndr)
    is_demanded = isStrUsedDmd (idDemandInfo bndr)
    occ_info    = idOccInfo old_bndr
    unfolding   = idUnfolding bndr
    uf_opts     = seUnfoldingOpts env
    active      = isActive (sePhase env) $ idInlineActivation bndr
        -- See Note [pre/postInlineUnconditionally in gentle mode]

{- Note [Inline small things to avoid creating a thunk]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The point of examining occ_info here is that for *non-values* that
occur outside a lambda, the call-site inliner won't have a chance
(because it doesn't know that the thing only occurs once).  The
pre-inliner won't have gotten it either, if the thing occurs in more
than one branch So the main target is things like

     let x = f y in
     case v of
        True  -> case x of ...
        False -> case x of ...

This is very important in practice; e.g. wheel-seive1 doubles
in allocation if you miss this out.  And bits of GHC itself start
to allocate more.  An egregious example is test perf/compiler/T14697,
where GHC.Driver.CmdLine.$wprocessArgs allocated hugely more.

Note [Post-inline for single-use things]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If we have

   let x = rhs in ...x...

and `x` is used exactly once, and not inside a lambda, then we will usually
preInlineUnconditinally. But we can still get this situation in
postInlineUnconditionally:

  case K rhs of K x -> ...x....

Here we'll use `simplAuxBind` to bind `x` to (the already-simplified) `rhs`;
and `x` is used exactly once.  It's beneficial to inline right away; otherwise
we risk creating

   let x = rhs in ...x...

which will take another iteration of the Simplifier to eliminate.  We do this in
two places

1. In the full `postInlineUnconditionally` look for the special case
   of "one occurrence, not under a lambda", and inline unconditionally then.

   This is a bit risky: see Note [Avoid repeated simplification] in
   Simplify.Iteration.  But in practice it seems to be a small win.

2. `simplAuxBind` does a kind of poor-man's `postInlineUnconditionally`.  It
   does not need to account for many of the cases (e.g. top level) that the
   full `postInlineUnconditionally` does.  Moreover, we don't have an
   OutId, which `postInlineUnconditionally` needs.  I got a slight improvement
   in compiler performance when I added this test.

Here's an example that we don't currently handle well:
     let f = if b then Left (\x.BIG) else Right (\y.BIG)
     in \y. ....case f of {...} ....
Here f is used just once, and duplicating the case work is fine (exprIsCheap).
But
 - We can't preInlineUnconditionally because that would invalidate
   the occ info for b.
 - We can't postInlineUnconditionally because the RHS is big, and
   that risks exponential behaviour
 - We can't call-site inline, because the rhs is big
Alas!


Note [Top level and postInlineUnconditionally]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We don't do postInlineUnconditionally for top-level things (even for
ones that are trivial):

  * Doing so will inline top-level error expressions that have been
    carefully floated out by FloatOut.  More generally, it might
    replace static allocation with dynamic.

  * Even for trivial expressions there's a problem.  Consider
      {-# RULE "foo" forall (xs::[T]). reverse xs = ruggle xs #-}
      blah xs = reverse xs
      ruggle = sort
    In one simplifier pass we might fire the rule, getting
      blah xs = ruggle xs
    but in *that* simplifier pass we must not do postInlineUnconditionally
    on 'ruggle' because then we'll have an unbound occurrence of 'ruggle'

    If the rhs is trivial it'll be inlined by callSiteInline, and then
    the binding will be dead and discarded by the next use of OccurAnal

  * There is less point, because the main goal is to get rid of local
    bindings used in multiple case branches.

  * The inliner should inline trivial things at call sites anyway.

  * The Id might be exported.  We could check for that separately,
    but since we aren't going to postInlineUnconditionally /any/
    top-level bindings, we don't need to test.

Note [Stable unfoldings and postInlineUnconditionally]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Do not do postInlineUnconditionally if the Id has a stable unfolding,
otherwise we lose the unfolding.  Example

     -- f has stable unfolding with rhs (e |> co)
     --   where 'e' is big
     f = e |> co

Then there's a danger we'll optimise to

     f' = e
     f = f' |> co

and now postInlineUnconditionally, losing the stable unfolding on f.  Now f'
won't inline because 'e' is too big.

    c.f. Note [Stable unfoldings and preInlineUnconditionally]


************************************************************************
*                                                                      *
        Rebuilding a lambda
*                                                                      *
************************************************************************
-}

rebuildLam :: SimplEnv
           -> [OutBndr] -> OutExpr
           -> SimplCont
           -> SimplM OutExpr
-- (rebuildLam env bndrs body cont)
-- returns expr which means the same as \bndrs. body
--
-- But it tries
--      a) eta reduction, if that gives a trivial expression
--      b) eta expansion [only if there are some value lambdas]
--
-- NB: the SimplEnv already includes the [OutBndr] in its in-scope set

rebuildLam _env [] body _cont
  = return body

rebuildLam env bndrs@(bndr:_) body cont
  = {-# SCC "rebuildLam" #-} try_eta bndrs body
  where
    rec_ids  = seRecIds env
    in_scope = getInScope env  -- Includes 'bndrs'
    mb_rhs   = contIsRhs cont

    -- See Note [Eta reduction based on evaluation context]
    eval_sd = contEvalContext env bndrs cont

    try_eta :: [OutBndr] -> OutExpr -> SimplM OutExpr
    try_eta bndrs body
      | -- Try eta reduction
        seDoEtaReduction env
      , Just etad_lam <- tryEtaReduce rec_ids bndrs body eval_sd
      = do { tick (EtaReduction bndr)
           ; return etad_lam }

      | -- Try eta expansion
        Nothing <- mb_rhs  -- See Note [Eta expanding lambdas]
      , seEtaExpand env
      , any isRuntimeVar bndrs  -- Only when there is at least one value lambda already
      , let body_arity = exprEtaExpandArity (seArityOpts env) body
      , Just (_, body') <- etaExpandAT in_scope body_arity body
           -- Nothing <=> could not eta-expand; then do not tick, else we'd
           -- keep trying, and the Simplifier would iterate to its limit
      = do { tick (EtaExpansion bndr)
           ; traceSmpl "eta expand" (vcat [text "before" <+> ppr body
                                          , text "after" <+> ppr body'])
           -- NB: body' might have an outer Cast, but if so
           --     mk_lams will pull it further out, past 'bndrs' to the top
           ; return (mk_lams bndrs body') }

      | otherwise
      = return (mk_lams bndrs body)

    mk_lams :: [OutBndr] -> OutExpr -> OutExpr
    -- mk_lams pulls casts and ticks to the top
    mk_lams bndrs body@(Lam {})
      = mk_lams (bndrs ++ bndrs1) body1
      where
        (bndrs1, body1) = collectBinders body

    mk_lams bndrs (Tick t expr)
      | tickishFloatable t
      = mkTick t (mk_lams bndrs expr)

    mk_lams bndrs (Cast body co)
      | -- Note [Casts and lambdas]
        seCastSwizzle env
      , not (any bad bndrs)  -- See (CLS2)
      = mkCast (mk_lams bndrs body) (mkPiCos Representational bndrs co)
      where
        co_vars  = tyCoVarsOfCo co
        bad bndr = isCoVar bndr && bndr `elemVarSet` co_vars

    mk_lams bndrs body
      = mkLams bndrs body

{-
Note [Eta expanding lambdas]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In general we *do* want to eta-expand lambdas. Consider
   f (\x -> case x of (a,b) -> \s -> blah)
where 's' is a state token, and hence can be eta expanded.  This
showed up in the code for GHc.IO.Handle.Text.hPutChar, a rather
important function!

The eta-expansion will never happen unless we do it now.  (Well, it's
possible that CorePrep will do it, but CorePrep only has a half-baked
eta-expander that can't deal with casts.  So it's much better to do it
here.)

However, when the lambda is let-bound, as the RHS of a let, we have a
better eta-expander (in the form of tryEtaExpandRhs), so we don't
bother to try expansion in mkLam in that case; hence the contIsRhs
guard.

Note [Casts and lambdas]
~~~~~~~~~~~~~~~~~~~~~~~~
Consider
        (\(x:tx). (\(y:ty). e) `cast` co)

We float the cast out, thus
        (\(x:tx) (y:ty). e) `cast` (tx -> co)

We do this for at least three reasons:

1. There is a danger here that the two lambdas look separated, and the
   full laziness pass might float an expression to between the two.

2. The occurrence analyser will mark x as InsideLam if the Lam nodes
   are separated (see the Lam case of occAnal).  By floating the cast
   out we put the two Lams together, so x can get a vanilla Once
   annotation.  If this lambda is the RHS of a let, which we inline,
   we can do preInlineUnconditionally on that x=arg binding.  With the
   InsideLam OccInfo, we can't do that, which results in an extra
   iteration of the Simplifier.

3. It may cancel with another cast.  E.g
      (\x. e |> co1) |> co2
   If we float out co1 it might cancel with co2.  Similarly
      let f = (\x. e |> co1) in ...
   If we float out co1, and then do cast worker/wrapper, we get
      let f1 = \x.e; f = f1 |> co1 in ...
   and now we can inline f, hoping that co1 may cancel at a call site.

TL;DR: put the lambdas together if at all possible.

In general, here's the transformation:
        \x. e `cast` co   ===>   (\x. e) `cast` (tx -> co)
        /\a. e `cast` co  ===>   (/\a. e) `cast` (/\a. co)
        /\g. e `cast` co  ===>   (/\g. e) `cast` (/\g. co)
                          (if not (g `in` co))

We call this "cast swizzling". It is controlled by sm_cast_swizzle.
See also Note [Cast swizzling on rule LHSs]

Wrinkles

(CLS1) Notice that it works regardless of 'e'.  Originally it worked only
  if 'e' was itself a lambda, but in some cases that resulted in
  fruitless iteration in the simplifier.  A good example was when
  compiling Text.ParserCombinators.ReadPrec, where we had a definition
  like    (\x. Get `cast` g)
  where Get is a constructor with nonzero arity.  Then mkLam eta-expanded
  the Get, and the next iteration eta-reduced it, and then eta-expanded
  it again.

(CLS2) Note also the side condition for the case of coercion binders, namely
  not (any bad bndrs).  It does not make sense to transform
          /\g. e `cast` g  ==>  (/\g.e) `cast` (/\g.g)
  because the latter is not well-kinded.


************************************************************************
*                                                                      *
              Eta expansion
*                                                                      *
************************************************************************
-}

tryEtaExpandRhs
  :: SimplEnv -> BindContext -> OutId -> OutExpr
  -> SimplM ( ArityType
            , OutId     -- The binder, perhaps with bottoming strictness/CPR
                        --   sigs added.  The caller sets its arity, from the
                        --   ArityType; see `addLetBndrInfo`
            , OutExpr ) -- Eta-expanded
-- See Note [Eta-expanding at let bindings]
tryEtaExpandRhs env bind_cxt bndr rhs
  | seEtaExpand env         -- If Eta-expansion is on
  , not (isJoinBC bind_cxt) -- and it is not a join point; see GHC.Core.Opt.Arity
                            --     Note [Do not eta-expand join points]
  , wantEtaExpansion rhs    -- and we'd like to eta-expand e
  , arity_increased         -- and arity analysis finds a greater arity
                            --     than (exprArity e); NB: not manifestArity
                            --     See Note [Do not eta-expand PAPs]
  = -- Do eta-expansion.
    case etaExpandAT in_scope arity_type rhs of
      Just (arity_type', rhs') -> do { tick (EtaExpansion bndr)
                                     ; return (arity_type', bndr1, rhs') }
      Nothing -> return (trimmed_at, bndr1, rhs)
        where
          trimmed_at = trimArityType (exprArity (idType bndr) rhs) arity_type
        -- Nothing: we could not eta-expand at all, because of representation
        -- polymorphism; see (AIB2) in Note [Arity invariants for bindings]
        -- in GHC.Core.Opt.Arity. So:
        --   * Don't tick, else the Simplifier would iterate to its limit
        --   * Trim arity_type, else the binder's arity would exceed the
        --     arity of its RHS

  | otherwise
  = -- Do no eta-expansion, but still return the computed arity_type
    return (arity_type, bndr1, rhs)

  where
    in_scope   = getInScope env
    arity_opts = seArityOpts env
    is_rec     = bindContextRec bind_cxt

    -- Add dead-end strictness/CPR signatures if the RHS is visibly a dead
    -- end; see Note [Bottoming bindings].  If `bndr` already has a bottoming
    -- signature (e.g. from demand analysis) leave it alone: it is at least
    -- as good.
    bndr1 | isDeadEndId bndr = bndr
          | otherwise        = annotateDeadEnd bndr 0 (exprIsDeadEnd_maybe rhs)

    -- Arity analysis
    (old_arity, uncapped_arity_type) = findRhsArity arity_opts is_rec bndr rhs
    arity_type      = cap_arity uncapped_arity_type
    arity_increased = arityTypeArity arity_type > old_arity

    cap_arity :: ArityType -> ArityType
    -- If the binder has a /bottoming/ demand signature (perhaps one we have
    -- just added, in `bndr1`), never give it an arity greater than the depth
    -- of that signature.  See (IDA1) in Note [idArity varies independently
    -- of dmdTypeDepth] in GHC.Core.Opt.Arity
    cap_arity at
      | isDeadEndSig bndr_sig = trimArityType (dmdSigDepth bndr_sig) at
      | otherwise             = at
      where
        bndr_sig = idDmdSig bndr1

wantEtaExpansion :: CoreExpr -> Bool
-- Mostly True; but False of trivial RHSs, and of PAPs at the top of the RHS
-- (PAPs under value lambdas are dealt with by findRhsArity)
-- See Note [Which RHSs do we eta-expand?]
wantEtaExpansion (Cast e _)             = wantEtaExpansion e
wantEtaExpansion (Tick _ e)             = wantEtaExpansion e
wantEtaExpansion (Lam b e) | isTyVar b  = wantEtaExpansion e
wantEtaExpansion (App e _)              = wantEtaExpansion e
wantEtaExpansion (Var {})               = False
wantEtaExpansion (Lit {})               = False
wantEtaExpansion _                      = True

{- Note [Eta-expanding at let bindings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We now eta expand at let-bindings, which is where the payoff comes.
The most significant thing is that we can do a simple arity analysis
(in GHC.Core.Opt.Arity.findRhsArity), which we can't do for free-floating lambdas

Note [Which RHSs do we eta-expand?]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We don't eta-expand:

* Trivial RHSs, e.g.     f = g
  If we eta expand do
    f = \x. g x
  we'll just eta-reduce again, and so on; so the
  simplifier never terminates.

* PAPs: see Note [Do not eta-expand PAPs]

What about things like this?
   f = case y of p -> \x -> blah

Here we do eta-expand.  This is a change (Jun 20), but if we have
really decided that f has arity 1, then putting that lambda at the top
seems like a Good idea.

Note [Do not eta-expand PAPs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We do not eta-expand a RHS that is a partial application (PAP).  This
is achieved in two places:

(DEP1) A PAP at the top of the RHS, such as
          f = g d       -- g has arity 2
       is rejected by `wantEtaExpansion`.

(DEP2) A PAP under value lambdas, such as
          f = \x. g x   -- g has arity 3
       is not eta-expanded because `findRhsArity` asks for eta-expansion
       only if the arity it finds is greater than (exprArity rhs), and
       `exprArity` takes account of PAPs: here (exprArity rhs) = 3.
       Using `manifestArity` (which is 1 here) instead would eta-expand
       to f = \x y z. g x y z.

Up to 2014 we used old_arity = manifestArity rhs, which meant that we
would eta-expand even PAPs.  But this gives no particular advantage,
and can lead to a massive blow-up in code size, exhibited by #9020.
Suppose we have a PAP
    foo :: IO ()
    foo = returnIO ()
Then we can eta-expand to
    foo = (\eta. (returnIO () |> sym g) eta) |> g
where
    g :: IO () ~ State# RealWorld -> (# State# RealWorld, () #)

But there is really no point in doing this, and it generates masses of
coercions and whatnot that eventually disappear again. For T9020, GHC
allocated 6.6G before, and 0.8G afterwards; and residency dropped from
1.8G to 45M.

#27212 tried switching (DEP2) back to manifestArity, with these results:

* T13960: bytestring's
      cstring1 = \(a::Addr#) @r. cstring2 @r a     -- cstring2 has arity 4
  was eta-expanded to (\a @r k br s. cstring2 @r a k br s).  That bigger
  unfolding is inlined at every string literal, adding 6 terms per
  literal; compile-time allocation went up by 9%.

* T13056: a derived-instance method (\ @a d. lvl @a), where `lvl` is
  bottoming, was eta-expanded, and then needlessly worker/wrappered.

Moreover, if we eta expand
        f = g d  ==>  f = \x. g d x
that might in turn make g inline (if it has an inline pragma), which
we might not want.  After all, INLINE pragmas say "inline only when
saturated" so we don't want to be too gung-ho about saturating!

But note that this won't eta-expand, say
  f = \g -> map g
Does it matter not eta-expanding such functions?  I'm not sure.  Perhaps
strictness analysis will have less to bite on?

One useful consequence of not eta-expanding PAPs is this example:
   genMap :: C a => ...
   {-# INLINE genMap #-}
   genMap f xs = ...

   myMap :: D a => ...
   {-# INLINE myMap #-}
   myMap = genMap

Notice that 'genMap' should only inline if applied to two arguments.
In the stable unfolding for myMap we'll have the unfolding
    (\d -> genMap Int (..d..))
We do not want to eta-expand to
    (\d f xs -> genMap Int (..d..) f xs)
because then 'genMap' will inline, and it really shouldn't: at least
as far as the programmer is concerned, it's not applied to two
arguments!

Note [Bottoming bindings]
~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose we have
   let x = error "urk"
   in ...(case x of <alts>)...
or
   let f = \y. error (y ++ "urk")
   in ...(case f "foo" of <alts>)...

Then we'd like to drop the dead <alts> immediately.  So it's good to
propagate the info that x's (or f's) RHS is bottom to x's (or f's)
IdInfo as rapidly as possible.

We use tryEtaExpandRhs on every binding, so that is where we do it.  If the
binder does not already have a bottoming signature, we use `exprIsDeadEnd_maybe`
(a cheap demand analysis; see GHC.Core.Opt.Arity) to see if the RHS is visibly
a dead end, and if so use `annotateDeadEnd` to give the binder bottoming
strictness and CPR signatures.

We do /not/ use the ArityType computed by `findRhsArity` for this purpose, as
we once did.  Arity analysis is about eta-expansion, not divergence; and it
used to overwrite a better signature computed by demand analysis.

`exprIsDeadEnd_maybe` is deliberately cheap: e.g. it gives up on a case
expression with alternatives, even if all of them diverge.  That's fine: demand
analysis will find such bottoms.

This showed up in #12150; see comment:16.


************************************************************************
*                                                                      *
\subsection{Floating lets out of big lambdas}
*                                                                      *
************************************************************************

Note [Floating and type abstraction]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider this:
        x = /\a. C e1 e2
We'd like to float this to
        y1 = /\a. e1
        y2 = /\a. e2
        x  = /\a. C (y1 a) (y2 a)
for the usual reasons: we want to inline x rather vigorously.

You may think that this kind of thing is rare.  But in some programs it is
common.  For example, if you do closure conversion you might get:

        data a :-> b = forall e. (e -> a -> b) :$ e

        f_cc :: forall a. a :-> a
        f_cc = /\a. (\e. id a) :$ ()

Now we really want to inline that f_cc thing so that the
construction of the closure goes away.

So I have elaborated simplLazyBind to understand right-hand sides that look
like
        /\ a1..an. body

and treat them specially. The real work is done in
GHC.Core.Opt.Simplify.Utils.abstractFloats, but there is quite a bit of plumbing
in simplLazyBind as well.

The same transformation is good when there are lets in the body:

        /\abc -> let(rec) x = e in b
   ==>
        let(rec) x' = /\abc -> let x = x' a b c in e
        in
        /\abc -> let x = x' a b c in b

This is good because it can turn things like:

        let f = /\a -> letrec g = ... g ... in g
into
        letrec g' = /\a -> ... g' a ...
        in
        let f = /\ a -> g' a

which is better.  In effect, it means that big lambdas don't impede
let-floating.

This optimisation is CRUCIAL in eliminating the junk introduced by
desugaring mutually recursive definitions.  Don't eliminate it lightly!

[May 1999]  If we do this transformation *regardless* then we can
end up with some pretty silly stuff.  For example,

        let
            st = /\ s -> let { x1=r1 ; x2=r2 } in ...
        in ..
becomes
        let y1 = /\s -> r1
            y2 = /\s -> r2
            st = /\s -> ...[y1 s/x1, y2 s/x2]
        in ..

Unless the "..." is a WHNF there is really no point in doing this.
Indeed it can make things worse.  Suppose x1 is used strictly,
and is of the form

        x1* = case f y of { (a,b) -> e }

If we abstract this wrt the tyvar we then can't do the case inline
as we would normally do.

That's why the whole transformation is part of the same process that
floats let-bindings and constructor arguments out of RHSs.  In particular,
it is guarded by the doFloatFromRhs call in simplLazyBind.

Note [Which type variables to abstract over]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Abstract only over the type variables free in the rhs wrt which the
new binding is abstracted.  Several points worth noting

(AB1) The naive approach of abstracting wrt the
      tyvars free in the Id's /type/ fails. Consider:
          /\ a b -> let t :: (a,b) = (e1, e2)
                        x :: a     = fst t
                    in ...
      Here, b isn't free in x's type, but we must nevertheless
      abstract wrt b as well, because t's type mentions b.
      Since t is floated too, we'd end up with the bogus:
           poly_t = /\ a b -> (e1, e2)
           poly_x = /\ a   -> fst (poly_t a *b*)

(AB2) We must abstract over kind variables too.  Example (#10934):
       f = /\k (f:k->*) (a:k). let t = AccFailure @ (f a) in ...
      Here we want to float 't', but we must remember to abstract over
      'k' as well, even though it is not explicitly mentioned in the RHS,
      otherwise we get
         t = /\ (f:k->*) (a:k). AccFailure @ (f a)
      which is obviously bogus.  `exprSomeFreeVars isTyVar` is deep,
      so the kind variables are picked up with the rest.

(AB3) We get the variables to abstract over by filtering down the
      the main_tvs for the original function, picking only ones
      mentioned in the abstracted body. This means:
      - they are automatically in dependency order, because main_tvs is
      - there is no issue about non-determinism
      - we don't gratuitously change order, which may help (in a tiny
        way) with CSE and/or the compiler-debugging experience

(AB4) For a recursive group, it's a bit of a pain to work out the minimal
      set of tyvars over which to abstract:
           /\ a b c.  let x = ...a... in
                      letrec { p = ...x...q...
                               q = .....p...b... } in
                      ...
      Since 'x' is abstracted over 'a', the {p,q} group must be abstracted
      over 'a' (because x is replaced by (poly_x a)) as well as 'b'.
      Remember this bizarre case too:
           x::a = x
      Here, we must abstract 'x' over 'a'.

      Why is it worth doing this?  Partly tidiness; and partly #22459
      which showed that it's harder to do polymorphic specialisation well
      if there are dictionaries abstracted over unnecessary type variables.
      See Note [Weird special case for SpecDict] in GHC.Core.Opt.Specialise

(AB5) We do dependency analysis on recursive groups prior to determining
      which variables to abstract over.
      This is useful, because ANFisation in prepareBinding may float out
      values out of a complex recursive binding, e.g.,
          letrec { xs = g @a "blah"# ((:) 1 []) xs } in ...
        ==> { prepareBinding }
          letrec { foo = "blah"#
                   bar = [42]
                   xs = g @a foo bar xs } in
          ...
      and we don't want to abstract foo and bar over @a.

      (Why is it OK to float the unlifted `foo` there?
      See Note [Core top-level string literals] in GHC.Core;
      it is controlled by GHC.Core.Opt.Simplify.Env.unitLetFloat.)

      It is also necessary to do dependency analysis, because
      otherwise (in #24551) we might get `foo = \@_ -> "missing"#` at the
      top-level, and that triggers a CoreLint error because `foo` is *not*
      manifestly a literal string.
-}

abstractFloats :: UnfoldingOpts -> TopLevelFlag -> [OutTyVar] -> SimplFloats
              -> OutExpr -> SimplM ([OutBind], OutExpr)
abstractFloats uf_opts top_lvl main_tvs floats body
  = assert (notNull body_floats) $
    assert (isNilOL (sfJoinFloats floats)) $
    do  { let sccs = concatMap to_sccs body_floats
        ; (subst, float_binds) <- mapAccumLM abstract empty_subst sccs
        ; return (float_binds, GHC.Core.Subst.substExpr subst body) }
  where
    is_top_lvl  = isTopLevel top_lvl
    body_floats = letFloatBinds (sfLetFloats floats)
    empty_subst = GHC.Core.Subst.mkEmptySubst (sfInScope floats)

    -- See wrinkle (AB5) in Note [Which type variables to abstract over]
    -- for why we need to re-do dependency analysis
    to_sccs :: OutBind -> [SCC (Id, CoreExpr, VarSet)]
    to_sccs (NonRec id e) = [AcyclicSCC (id, e, emptyVarSet)] -- emptyVarSet: abstract doesn't need it
    to_sccs (Rec prs)     = sccs
      where
        (ids,rhss) = unzip prs
        sccs = depAnal (\(id,_rhs,_fvs) -> [getName id])
                       (\(_id,_rhs,fvs) -> nonDetStrictFoldVarSet ((:) . getName) [] fvs) -- Wrinkle (AB3)
                       (zip3 ids rhss (map exprFreeVars rhss))

    abstract :: GHC.Core.Subst.Subst -> SCC (Id, CoreExpr, VarSet) -> SimplM (GHC.Core.Subst.Subst, OutBind)
    abstract subst (AcyclicSCC (id, rhs, _empty_var_set))
      = do { (poly_id1, poly_app) <- mk_poly1 tvs_here id
           ; let (poly_id2, poly_rhs) = mk_poly2 poly_id1 tvs_here rhs'
                 !subst' = GHC.Core.Subst.extendIdSubst subst id poly_app
           ; return (subst', NonRec poly_id2 poly_rhs) }
      where
        rhs' = GHC.Core.Subst.substExpr subst rhs

        -- tvs_here: see Note [Which type variables to abstract over]
        tvs_here = choose_tvs (exprSomeFreeVars isTyVar rhs')  -- (AB2)

    abstract subst (CyclicSCC trpls)
      = do { (poly_ids, poly_apps) <- mapAndUnzipM (mk_poly1 tvs_here) ids
           ; let subst' = GHC.Core.Subst.extendSubstList subst (ids `zip` poly_apps)
                 poly_pairs = [ mk_poly2 poly_id tvs_here rhs'
                              | (poly_id, rhs) <- poly_ids `zip` rhss
                              , let rhs' = GHC.Core.Subst.substExpr subst' rhs ]
           ; return (subst', Rec poly_pairs) }
      where
        (ids,rhss,_fvss) = unzip3 trpls

        -- tvs_here: see Note [Which type variables to abstract over]
        tvs_here = choose_tvs (mapUnionVarSet get_bind_fvs trpls)

        -- See wrinkle (AB4) in Note [Which type variables to abstract over]
        get_bind_fvs (id,_rhs,rhs_fvs) = tyCoVarsOfType (idType id) `unionVarSet` get_rec_rhs_tvs rhs_fvs
        get_rec_rhs_tvs rhs_fvs        = nonDetStrictFoldVarSet get_tvs emptyVarSet rhs_fvs
                                  -- nonDet is safe because of wrinkle (AB3)

        get_tvs :: Var -> VarSet -> VarSet
        get_tvs var free_tvs
           | isTyVar var      -- CoVars have been substituted away
           = extendVarSet free_tvs var
           | isCoVar var  -- CoVars can be free in the RHS, but they are never let-bound;
           = free_tvs     -- Do not call lookupIdSubst_maybe, though (#23426)
                          --    because it has a non-CoVar precondition
           | Just poly_app <- GHC.Core.Subst.lookupIdSubst_maybe subst var
           = -- 'var' is like 'x' in (AB4)
             exprSomeFreeVars isTyVar poly_app `unionVarSet` free_tvs  -- (AB2)
           | otherwise
           = free_tvs

    choose_tvs free_tvs
       = filter (`elemVarSet` free_tvs) main_tvs  -- (AB3)

    mk_poly1 :: [TyVar] -> Id -> SimplM (Id, CoreExpr)
    mk_poly1 tvs_here var
      = do { uniq <- getUniqueM
           ; let  poly_name = setNameUnique (idName var) uniq      -- Keep same name
                  poly_ty   = mkInfForAllTys tvs_here (idType var) -- But new type of course
                  poly_id   = transferPolyIdInfo var tvs_here $
                                  -- Note [transferPolyIdInfo] in GHC.Types.Id
                                  -- NB: `var` is not a join point, so no
                                  --     need to transfer join-point-hood
                              mkLocalId poly_name (idMult var) poly_ty
           ; return (poly_id, mkTyApps (Var poly_id) (mkTyVarTys tvs_here)) }
                -- In the olden days, it was crucial to copy the occInfo of the original var,
                -- because we were looking at occurrence-analysed but as yet unsimplified code!
                -- In particular, we mustn't lose the loop breakers.  BUT NOW we are looking
                -- at already simplified code, so it doesn't matter
                --
                -- It's even right to retain single-occurrence or dead-var info:
                -- Suppose we started with  /\a -> let x = E in B
                -- where x occurs once in B. Then we transform to:
                --      let x' = /\a -> E in /\a -> let x* = x' a in B
                -- where x* has an INLINE prag on it.  Now, once x* is inlined,
                -- the occurrences of x' will be just the occurrences originally
                -- pinned on x.

    mk_poly2 :: Id -> [TyVar] -> CoreExpr -> (Id, CoreExpr)
    mk_poly2 poly_id tvs_here rhs
      = (poly_id `setIdUnfolding` unf, poly_rhs)
      where
        poly_rhs = mkLams tvs_here rhs
        unf = mkVanillaUnfolding uf_opts VanillaSrc is_top_lvl False poly_rhs Nothing

        -- We want the unfolding.  Consider
        --      let
        --            x = /\a. let y = ... in Just y
        --      in body
        -- Then we float the y-binding out (via abstractFloats and addPolyBind)
        -- but 'x' may well then be inlined in 'body' in which case we'd like the
        -- opportunity to inline 'y' too.

{-
Note [Abstract over coercions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If a coercion variable (g :: a ~ Int) is free in the RHS, then so is the
type variable a.  Rather than sort this mess out, we simply bale out and abstract
wrt all the type variables if any of them are coercion variables.


Historical note: if you use let-bindings instead of a substitution, beware of this:

                -- Suppose we start with:
                --
                --      x = /\ a -> let g = G in E
                --
                -- Then we'll float to get
                --
                --      x = let poly_g = /\ a -> G
                --          in /\ a -> let g = poly_g a in E
                --
                -- But now the occurrence analyser will see just one occurrence
                -- of poly_g, not inside a lambda, so the simplifier will
                -- PreInlineUnconditionally poly_g back into g!  Badk to square 1!
                -- (I used to think that the "don't inline lone occurrences" stuff
                --  would stop this happening, but since it's the *only* occurrence,
                --  PreInlineUnconditionally kicks in first!)
                --
                -- Solution: put an INLINE note on g's RHS, so that poly_g seems
                --           to appear many times.  (NB: mkInlineMe eliminates
                --           such notes on trivial RHSs, so do it manually.)

************************************************************************
*                                                                      *
                prepareAlts
*                                                                      *
************************************************************************

prepareAlts tries these things:

1.  filterAlts: eliminate alternatives that cannot match, including
    the DEFAULT alternative.  Here "cannot match" includes knowledge
    from GADTs

2.  refineDefaultAlt: if the DEFAULT alternative can match only one
    possible constructor, then make that constructor explicit.
    e.g.
        case e of x { DEFAULT -> rhs }
     ===>
        case e of x { (a,b) -> rhs }
    where the type is a single constructor type.  This gives better code
    when rhs also scrutinises x or e.
    See GHC.Core.Utils Note [Refine DEFAULT case alternatives]

3. combineIdenticalAlts: combine identical alternatives into a DEFAULT.
   See CoreUtils Note [Combine identical alternatives], which also
   says why we do this on InAlts not on OutAlts

4. Returns a list of the constructors that cannot holds in the
   DEFAULT alternative (if there is one)

It's a good idea to do this stuff before simplifying the alternatives, to
avoid simplifying alternatives we know can't happen, and to come up with
the list of constructors that are handled, to put into the IdInfo of the
case binder, for use when simplifying the alternatives.

Eliminating the default alternative in (1) isn't so obvious, but it can
happen:

data Colour = Red | Green | Blue

f x = case x of
        Red -> ..
        Green -> ..
        DEFAULT -> h x

h y = case y of
        Blue -> ..
        DEFAULT -> [ case y of ... ]

If we inline h into f, the default case of the inlined h can't happen.
If we don't notice this, we may end up filtering out *all* the cases
of the inner case y, which give us nowhere to go!

Note [Shadowing in prepareAlts]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Note that we pass case_bndr::InId to prepareAlts; an /InId/, not an
/OutId/.  This is vital, because `refineDefaultAlt` uses `tys` to build
a new /InAlt/.  If you pass an OutId, we'll end up applying the
substitution twice: disaster (#23012).

However this does mean that filling in the default alt might be
delayed by a simplifier cycle, because an InId has less info than an
OutId.  Test simplCore/should_compile/simpl013 apparently shows this
up, although I'm not sure exactly how..
-}

prepareAlts :: OutExpr -> InId -> [InAlt] -> SimplM ([AltCon], [InAlt])
-- The returned alternatives can be empty, none are possible
--
-- Note that case_bndr is an InId; see Note [Shadowing in prepareAlts]
prepareAlts scrut case_bndr alts
  | Just (tc, tys) <- splitTyConApp_maybe (idType case_bndr)
  = do { us <- getUniquesM
       ; let (idcs1, alts1) = filterAlts tc tys imposs_cons alts
             (yes2,  alts2) = refineDefaultAlt us (idMult case_bndr) tc tys idcs1 alts1
               -- The multiplicity on case_bndr's is the multiplicity of the
               -- case expression The newly introduced patterns in
               -- refineDefaultAlt must be scaled by this multiplicity
             (yes3, idcs3, alts3) = combineIdenticalAlts idcs1 alts2
             -- "idcs" stands for "impossible default data constructors"
             -- i.e. the constructors that can't match the default case
       ; when yes2 $ tick (FillInCaseDefault case_bndr)
       ; when yes3 $ tick (AltMerge case_bndr)
       ; return (idcs3, alts3) }

  | otherwise  -- Not a data type, so nothing interesting happens
  = return ([], alts)
  where
    imposs_cons = case scrut of
                    Var v -> otherCons (idUnfolding v)
                    _     -> []

{- Note [Merging nested cases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The basic case-merge stuff is described in Note [Merge Nested Cases] in GHC.Core.Utils

We do it here in `prepareAlts` (on InAlts) rather than after (on OutAlts) for two reasons:

* It "belongs" here with `filterAlts`, `refineDefaultAlt` and `combineIdenticalAlts`.

* In test perf/compiler/T22428 I found that I was getting extra Simplifer iterations:
    1. Create a join point
    2. That join point gets inlined at all call sites, so it is now dead.
    3. Case-merge happened, but left behind some trivial bindings (see `mergeCaseAlts`)
    4. Get rid of the trivial bindings
  The first two seem reasonable.  It's imaginable that we could do better on
  (3), by making case-merge join-point-aware, but it's not trivial.  But the
  fourth is just stupid.  Rather than always do an extra iteration, it's better
  to do the transformation on the input-end of teh Simplifier.
-}

{-
************************************************************************
*                                                                      *
                mkCase
*                                                                      *
************************************************************************

mkCase tries these things

* Note [Eliminate Identity Case]
* Note [Scrutinee Constant Folding]

Note [Eliminate Identity Case]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        case e of               ===> e
                True  -> True;
                False -> False

and similar friends.  There are some tricky wrinkles:

(EIC1) Casts. We've seen this:
            case e of x { _ -> x `cast` c }
       And we definitely want to eliminate this case, to give
            e `cast` c
(EIC2) Ticks. Similarly
            case e of x { _ -> Tick t x }
       At least if the tick is 'floatable' we want to eliminate the case
       to give
            Tick t e

So `check_eq` strips off enclosing casts and ticks from the RHS of the
alternative, returning a wrapper function that will rebuild them around
the scrutinee if case-elim is successful.

(EIC3) What if there are many alternatives, all identities. If casts
  are involved they must be the same cast, to make the types line up.
  In principle there could be different ticks in each RHS, but we just
  pick the ticks from the first alternative.  (In the common case there
  is only one alternative.)

(EIC4) Join points.  Case-of-case may give (#25723)
            join $j x s = (x,s) |> co
            in ...(case f y of (x,s) -> jump $j x s)...
  This is an identity case in disguise, and we want to eliminate it,
  so that the call (f y) is a tail call; otherwise we may rebox
  the pair in every iteration of a loop.  So `expand_join_call` looks
  through a saturated call to a join point whose unfolding is a
  constructor application (perhaps with casts and ticks).  We recognise
  such a join point by its guidance, (UnfJoin ConAppJoin); see
  Note [Unfolding guidance for join points] in GHC.Core.  Testing the
  guidance is cheap, whereas looking at the unfolding template forces
  its (lazy) occurrence analysis, which made T6048 and others noticeably
  slower.

  * We only look one level deep: if the body is itself a call to
    another join point, we leave it alone.
  * A freshly born join point has (UnfJoin FreshJoin) guidance (see
    Note [Do not inline join points at birth] in GHC.Core.Opt.Simplify.Iteration),
    so this fires one Simplifier iteration later.
  * Previously we achieved this by unconditionally inlining such join
    points; but that is bad for other reasons (#28229): see (DJ3) in
    Note [Duplicating join points] in GHC.Core.Opt.Simplify.Iteration.

Note [Scrutinee Constant Folding]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     case x op# k# of _ {  ===> case x of _ {
        a1# -> e1                  (a1# inv_op# k#) -> e1
        a2# -> e2                  (a2# inv_op# k#) -> e2
        ...                        ...
        DEFAULT -> ed              DEFAULT -> ed

     where (x op# k#) inv_op# k# == x

And similarly for commuted arguments and for some unary operations.

The purpose of this transformation is not only to avoid an arithmetic
operation at runtime but to allow other transformations to apply in cascade.

Example with the "Merge Nested Cases" optimization (from #12877):

      main = case t of t0
         0##     -> ...
         DEFAULT -> case t0 `minusWord#` 1## of t1
            0##     -> ...
            DEFAULT -> case t1 `minusWord#` 1## of t2
               0##     -> ...
               DEFAULT -> case t2 `minusWord#` 1## of _
                  0##     -> ...
                  DEFAULT -> ...

  becomes:

      main = case t of _
      0##     -> ...
      1##     -> ...
      2##     -> ...
      3##     -> ...
      DEFAULT -> ...

There are some wrinkles.

Wrinkle 1:
  Do not apply caseRules if there is just a single DEFAULT alternative,
  unless the case-binder is dead. Example:
     case e +# 3# of b { DEFAULT -> rhs }
  If we applied the transformation here we would (stupidly) get
     case e of b' { DEFAULT -> let b = b' +# 3# in rhs }
  and now the process may repeat, because that let will really
  be a case. But if the original case binder b is dead, we instead get
     case e of b' { DEFAULT -> rhs }
  and there is no such problem.

  See Note [Example of case-merging and caseRules] for a compelling
  example of why this dead-binder business can be really important.


Wrinkle 2:
  The type of the scrutinee might change.  E.g.
        case tagToEnum (x :: Int#) of (b::Bool)
          False -> e1
          True -> e2
  ==>
        case x of (b'::Int#)
          DEFAULT -> e1
          1#      -> e2

Wrinkle 3:
  The case binder may be used in the right hand sides, so we need
  to make a local binding for it, if it is alive.  e.g.
         case e +# 10# of b
           DEFAULT -> blah...b...
           44#     -> blah2...b...
  ===>
         case e of b'
           DEFAULT -> let b = b' +# 10# in blah...b...
           34#     -> let b = 44# in blah2...b...

  Note that in the non-DEFAULT cases we know what to bind 'b' to,
  whereas in the DEFAULT case we must reconstruct the original value.
  But NB: we use b'; we do not duplicate 'e'.

Wrinkle 4:
  In dataToTag we might need to make up some fake binders;
  see Note [caseRules for dataToTag] in GHC.Core.Opt.ConstantFold


Note [Example of case-merging and caseRules]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The case-transformation rules are quite powerful. Here's a
subtle example from #22375.  We start with

  data T = A | B | ...
    deriving Eq

  f :: T -> String
  f x = if | x==A -> "one"
           | x==B -> "two"
           | ...

In Core after a bit of simplification we get:

    f x = case dataToTagLarge# x of a# { _DEFAULT ->
          case a# of
            _DEFAULT -> case dataToTagLarge# x of b# { _DEFAULT ->
                        case b# of
                           _DEFAULT -> ...
                           1# -> "two"
                        }
            0# -> "one"
          }

Now consider what mkCase does to these case expressions.
The case-merge transformation Note [Merge Nested Cases]
does this (affecting both pairs of cases):

    f x = case dataToTagLarge# x of a# {
             _DEFAULT -> case dataToTagLarge# x of b# {
                          _DEFAULT -> ...
                          1# -> "two"
                         }
             0# -> "one"
          }

Now Note [caseRules for dataToTag] does its work, again
on both dataToTagLarge# cases:

    f x = case x of x1 {
             _DEFAULT -> case dataToTagLarge# x1 of a# { _DEFAULT ->
                         case x of x2 {
                           _DEFAULT -> case dataToTagLarge# x2 of b# { _DEFAULT -> ... }
                           B -> "two"
                         }}
             A -> "one"
          }


The new dataToTagLarge# calls come from the "reconstruct scrutinee" part of
caseRules (note that a# and b# were not dead in the original program
before all this merging).  However, since a# and b# /are/ in fact dead
in the resulting program, we are left with redundant dataToTagLarge# calls.
But they are easily eliminated by doing caseRules again, in
the next Simplifier iteration, this time noticing that a# and b# are
dead.  Hence the "dead-binder" sub-case of Wrinkle 1 of Note
[Scrutinee Constant Folding] above.  Once we do this we get

    f x = case x of x1 {
             _DEFAULT -> case x1 of x2 { _DEFAULT ->
                         case x1 of x2 {
                            _DEFAULT -> case x2 of x3 { _DEFAULT -> ... }
                            B -> "two"
                         }}
             A -> "one"
          }

and now we can do case-merge again, getting the desired

    f x = case x of
            A -> "one"
            B -> "two"
            ...

-}

mkCase, mkCase1
   :: SimplMode
   -> InScopeSet                        -- Includes the case binder
   -> OutExpr -> OutId
   -> OutType -> [OutAlt]               -- Alternatives in standard (increasing) order
   -> SimplM OutExpr

mkCase2, mkCase3
   :: SimplMode
   -> OutExpr -> OutId
   -> OutType -> [OutAlt]               -- Alternatives in standard (increasing) order
   -> SimplM OutExpr

--------------------------------------------------
--      1. Merge Nested Cases
--         See Note [Merge Nested Cases]
--             Note [Example of case-merging and caseRules]
--             Note [Cascading case merge]
--------------------------------------------------

mkCase mode in_scope scrut outer_bndr alts_ty alts
  | sm_case_merge mode
  , Just (joins, alts') <- mergeCaseAlts scrut outer_bndr alts
  = do  { tick (CaseMerge outer_bndr)
        ; case_expr <- mkCase1 mode in_scope scrut outer_bndr alts_ty alts'
        ; return (mkLets joins case_expr) }
        -- mkCase1: don't call mkCase recursively!
        -- Firstly, there's no point, because inner alts have already had
        -- mkCase applied to them, so they won't have a case in their default
        -- Secondly, if you do, you get an infinite loop, because the bindCaseBndr
        -- in munge_rhs may put a case into the DEFAULT branch!
  | otherwise
  = mkCase1 mode in_scope scrut outer_bndr alts_ty alts

--------------------------------------------------
--      2. Eliminate Identity Case
--         See Note [Eliminate Identity Case]
--------------------------------------------------

mkCase1 mode in_scope scrut case_bndr alts_ty alts
  | alt1 : alts' <- alts                -- Identity case
  , Just wrap <- identity_alt alt1      -- `wrap`: see (EIC1) and (EIC2)
  , all (isJust . identity_alt) alts'   -- See (EIC3) in Note [Eliminate Identity Case]
  = do { tick (CaseIdentity case_bndr)
       ; return (wrap scrut) }

  | otherwise
  = mkCase2 mode scrut case_bndr alts_ty alts

  where
    identity_alt :: CoreAlt -> Maybe (CoreExpr -> CoreExpr)
    identity_alt (Alt con args rhs) = check_eq con args $
                                      expand_join_call con args rhs

    expand_join_call :: AltCon -> [Var] -> CoreExpr -> CoreExpr
    -- If the alternative looks like
    --    K alt_bndrs -> $j args    -- Saturated jump
    -- where
    --    $j xs = K ys   (perhaps with casts and ticks)
    -- return the instantiated RHS (K ys)[args/xs]; otherwise return `rhs`
    -- The `alt_bndrs` are the binders of the alternative, which
    -- may be mentioned in the args.
    -- See (EIC4) in Note [Eliminate Identity Case]
    expand_join_call (DataAlt {}) alt_bndrs rhs
      | (Var j, jargs) <- collectArgs rhs
      , CoreUnfolding { uf_guidance = UnfJoin ConAppJoin, uf_tmpl = tmpl } <- idUnfolding j
          -- Testing the guidance is cheap; the template is forced only for
          -- a ConAppJoin.  See (EIC4).  idUnfolding: none for a loop breaker
      , Just (bndrs, body) <- collect_n (length jargs) [] tmpl
      , let subst = GHC.Core.Subst.extendSubstList
                      (GHC.Core.Subst.mkEmptySubst $
                       extendInScopeSetList in_scope alt_bndrs)
                      (bndrs `zip` jargs)
      = GHC.Core.Subst.substExpr subst body
    expand_join_call _ _ rhs
      = rhs

    collect_n :: Int -> [Var] -> CoreExpr -> Maybe ([Var], CoreExpr)
    collect_n 0 bs e         = Just (reverse bs, e)
    collect_n n bs (Lam b e) = collect_n (n-1) (b:bs) e
    collect_n _ _  _         = Nothing

    check_eq :: AltCon -> [Var] -> CoreExpr -> Maybe (CoreExpr -> CoreExpr)
    -- (check_eq con args e) return True if
    --       e   looks like   (Tick (Cast (Tick (con args))))
    -- where (con args) is the LHS of the alternative
    -- In that case it returns (\e. Tick (Cast (Tick e))),
    -- a wrapper function that can rebuild the tick/cast stuff
    -- See (EIC1) and (EIC2) in Note [Eliminate Identity Case]
    check_eq alt_con args (Cast e co)         -- See (EIC1)
      = do { guard (not (any (`elemVarSet` tyCoVarsOfCo co) args))
           ; wrap <- check_eq alt_con args e
           ; return (flip mkCast co . wrap) }
    check_eq alt_con args (Tick t e)          -- See (EIC2)
      = do { guard (tickishFloatable t)
           ; wrap <- check_eq alt_con args e
           ; return (Tick t . wrap) }
    check_eq alt_con args e
      | is_id alt_con args e = Just (\e -> e)
      | otherwise            = Nothing

    is_id :: AltCon -> [Var] -> CoreExpr -> Bool
    is_id _ _  (Var v) | v == case_bndr = True
    is_id (LitAlt lit') _ (Lit lit)     = lit == lit'
    is_id (DataAlt con) args rhs
      | Var v <- rhs   -- Optimisation only
      , null arg_tys
      , null args      = v == dataConWorkId con
      | otherwise      = cheapEqExpr' tickishFloatable lhs rhs
      where
        lhs = mkConApp2 con arg_tys args
    is_id _ _ _ = False

    arg_tys = tyConAppArgs (idType case_bndr)

--------------------------------------------------
--      2. Scrutinee Constant Folding
--         See Note [Scrutinee Constant Folding]
--------------------------------------------------

mkCase2 mode scrut bndr alts_ty alts
  | -- See Note [Scrutinee Constant Folding]
    case alts of
      [Alt DEFAULT _ _] -> isDeadBinder bndr -- see wrinkle 1
      _                 -> True
  , sm_case_folding mode
  , Just (scrut', tx_con, mk_orig) <- caseRules (smPlatform mode) scrut
  = do { bndr' <- newId (fsLit "lwild") ManyTy (exprType scrut')

       ; alts' <- mapMaybeM (tx_alt tx_con mk_orig bndr') alts
                  -- mapMaybeM: discard unreachable alternatives
                  -- See Note [Unreachable caseRules alternatives]
                  -- in GHC.Core.Opt.ConstantFold

       ; mkCase3 mode scrut' bndr' alts_ty $
         add_default (re_sort alts')
       }

  | otherwise
  = mkCase3 mode scrut bndr alts_ty alts
  where
    -- We need to keep the correct association between the scrutinee and its
    -- binder if the latter isn't dead. Hence we wrap rhs of alternatives with
    -- "let bndr = ... in":
    --
    --     case v + 10 of y        =====> case v of y'
    --        20      -> e1                 10      -> let y = 20      in e1
    --        DEFAULT -> e2                 DEFAULT -> let y = y' + 10 in e2
    --
    -- This wrapping is done in tx_alt; we use mk_orig, returned by caseRules,
    -- to construct an expression equivalent to the original one, for use
    -- in the DEFAULT case

    tx_alt :: (AltCon -> Maybe AltCon) -> (Id -> CoreExpr) -> Id
           -> CoreAlt -> SimplM (Maybe CoreAlt)
    tx_alt tx_con mk_orig new_bndr (Alt con bs rhs)
      = case tx_con con of
          Nothing   -> return Nothing
          Just con' -> do { bs' <- mk_new_bndrs new_bndr con'
                          ; return (Just (Alt con' bs' rhs')) }
      where
        rhs' | isDeadBinder bndr = rhs
             | otherwise         = bindNonRec bndr orig_val rhs

        orig_val = case con of
                      DEFAULT    -> mk_orig new_bndr
                      LitAlt l   -> Lit l
                      DataAlt dc -> mkConApp2 dc (tyConAppArgs (idType bndr)) bs

    mk_new_bndrs new_bndr (DataAlt dc)
      | not (isNullaryRepDataCon dc)
      = -- For non-nullary data cons we must invent some fake binders
        -- See Note [caseRules for dataToTag] in GHC.Core.Opt.ConstantFold
        do { us <- getUniquesM
           ; let (ex_tvs, arg_ids) = dataConRepInstPat us (idMult new_bndr) dc
                                        (tyConAppArgs (idType new_bndr))
           ; return (ex_tvs ++ arg_ids) }
    mk_new_bndrs _ _ = return []

    re_sort :: [CoreAlt] -> [CoreAlt]
    -- Sort the alternatives to re-establish
    -- GHC.Core Note [Case expression invariants]
    re_sort alts = sortBy cmpAlt alts

    add_default :: [CoreAlt] -> [CoreAlt]
    -- See Note [Literal cases]
    add_default (Alt (LitAlt {}) bs rhs : alts) = Alt DEFAULT bs rhs : alts
    add_default alts                            = alts

{- Note [Literal cases]
~~~~~~~~~~~~~~~~~~~~~~~
If we have
  case tagToEnum (a ># b) of
     False -> e1
     True  -> e2

then caseRules for TagToEnum will turn it into
  case tagToEnum (a ># b) of
     0# -> e1
     1# -> e2

Since the case is exhaustive (all cases are) we can convert it to
  case tagToEnum (a ># b) of
     DEFAULT -> e1
     1#      -> e2

This may generate slightly better code (although it should not, since
all cases are exhaustive) and/or optimise better.  I'm not certain that
it's necessary, but currently we do make this change.  We do it here,
NOT in the TagToEnum rules (see "Beware" in Note [caseRules for tagToEnum]
in GHC.Core.Opt.ConstantFold)
-}

--------------------------------------------------
--      Catch-all
--------------------------------------------------
mkCase3 _mode scrut bndr alts_ty alts
  = return (Case scrut bndr alts_ty alts)


{- *********************************************************************
*                                                                      *
                Join points
*                                                                      *
********************************************************************* -}

-- See Note [Exitification] and Note [Do not inline exit join points] in
-- GHC.Core.Opt.Exitify
-- This lives here (and not in Id) because occurrence info is only valid on
-- InIds, so it's crucial that isExitJoinId is only called on freshly
-- occ-analysed code. It's not a generic function you can call anywhere.
isExitJoinId :: Var -> Bool
isExitJoinId id = isJoinId id && isExitJoinOcc (idOccInfo id)

{- Note [Return type for join points]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider

   (join j :: Char -> Int -> Int) 77
   (     j x = \y. y + ord x    )
   (in case v of                )
   (     A -> j 'x'             )
   (     B -> j 'y'             )
   (     C -> <blah>            )

The simplifier pushes the "apply to 77" continuation inwards to give

   join j :: Char -> Int
        j x = (\y. y + ord x) 77
   in case v of
        A -> j 'x'
        B -> j 'y'
        C -> <blah> 77

Notice that the "apply to 77" continuation went into the RHS of the
join point.  And that meant that the return type of the join point
changed!!

In short, when we push the continuation into the RHS of `j` we get an entirely
different `j`!  So it's not surprising that we need to take care. We do the
adjustment in `joinPointAdjuster`, which does three things:

  * Adjusts the type, as above
  * Adjusts the multiplicity; see Note [Scaling join point arguments].
  * Zaps the results of earlier analyses (demand and CPR signatures, demand
    info, arity, call arity); see Note [Zapping analysis results for join points]

UNLESS (common case) the continuation is a `Stop` in which case no adjustment
is needed at all.

Then `simplNonRecJoinBndr` and `simplRecJoinBndrs` are given "adjuster
function", which uses `adjustJoinPointType` to do the type-changing thing.

Note [Zapping analysis results for join points]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
See also: Note [Return type for join points].

When the Simplifier pushes a non-trivial continuation into the RHS of a join
point, we get an entirely different join point, and the results of earlier
analyses, recorded in its IdInfo, may become wrong (#28257).  Example:
   (join { j x = \y. case y of (a,b) -> \z. blah } in stuff) arg
Pushing (ApplyTo arg) into the RHS gives
   join { j x = case arg of (a,b) -> \z. blah } in stuff
The trouble is that the analysis results count `y`, the argument that used
to be supplied by the context.  Specifically:

* Demand signature (`idDmdSig`).  Demand analysis may give `j` a signature
  <L><1L>, where the <1L> is for `y`.  After pushing in (ApplyTo arg), the
  <1L> would apply to `z`, which is totally bogus; and the free-variable
  demands of the signature do not mention `arg`.

* CPR signature (`idCprSig`).  It describes what the RHS returns, and
  pushing in a continuation changes that too.

* Demand info (`idDemandInfo`), the demand that the join point's /use sites/
  place on it.  Its call demand counts `y` too: it might be C(1,C(1,L)),
  where the inner C(1,..) is for `y`.  After pushing in (ApplyTo arg), that
  one-shot call card would apply to `z`.  Now `findRhsArity` uses the
  call cards of the demand info (see
  `useSiteCallCards`), so it would wrongly treat \z as one-shot, and give the
  join point too large an arity; and that in turn could make an enclosing
  function look cheap, and so be eta-expanded over expensive work.

* Call arity (`idCallArity`).  Just like the demand info: it counts `y`, and
  `useSiteCallCards` consults it as well as the demand info. In any case, call
  arity is short lived: see Note [Zapping call arity] in GHC.Core.Opt.CallArity

* Arity (`idArity`).  The arity of a join point may exceed its join arity
  ((JP2b) in Note [Invariants on join points] in GHC.Core); here `j`
  might have arity 2, for `x` and `y`.  After pushing in (ApplyTo arg) the
  arity 2 would cover `x` and `z`, which is wrong because of the expensive
  `case` before \z.

  `tryEtaExpandRhs`, called shortly after `joinPointAdjuster`, in any case
  recomputes the arity of `j` from its new RHS, so zapping arity information
  is benign; but see (ZJ3).

Rather than try to adjust all this, we simply discard the lot whenever we
push a non-trivial continuation into the RHS; see `joinPointAdjuster`.

Wrinkles

(ZJ1) We discard these fields even when the continuation is just a cast, when
  the arity (say) would still be correct.  That loses little.  The arity of
  a non-recursive or self-recursive join point is recomputed from scratch
  anyway.  Only in a mutually recursive group might a join point get a
  smaller arity than it could, and the next Simplifier iteration (which has
  nothing to push in) will fix that up.

(ZJ2) We do /not/ discard the rest of the IdInfo.  The occurrence info and
  the inline pragma are unaffected by pushing in the continuation; and for
  the RULEs and the stable unfolding we push the continuation into them too;
  see Note [Rules and unfolding for join points] in
  GHC.Core.Opt.Simplify.Iteration.

(ZJ3) Zapping arity information is not /totally/ benign. In a /mutually/
  recursive group
       joinrec { j1 x = ...j2...; j2 x = ...j1... } in ...
  `findRhsArity` iterates to a fixpoint only for the binder in hand.  When
  dealing with `j1` it looks up `j2` with `idArityType`, which will get the
  zapped arity.  It take another Simplifier iteration to propagate; see
  (AA3) in Note [Arity analysis] in GHC.Core.Opt.Arity.

Note [Scaling join point arguments]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider a join point which is linear in its variable, in some context E:

E[join j :: a %1 -> a
       j x = x
  in case v of
       A -> j 'x'
       B -> <blah>]

The simplifier changes to:

join j :: a %1 -> a
     j x = E[x]
in case v of
     A -> j 'x'
     B -> E[<blah>]

If E uses its argument in a nonlinear way (e.g. a case['Many]), then
this is wrong: the join point has to change its type to a -> a.
Otherwise, we'd get a linearity error.

See also Note [Return type for join points] and Note [Join points and case-of-case].
-}

joinPointAdjuster :: SimplCont -> OutId -> OutId
-- Adjust the type and IdInfo of a join point, given the continuation `cont`
-- that we are about to push into its RHS
joinPointAdjuster cont join_id
  | contIsStop cont
  = -- Common case: we are not pushing anything into the RHS,
    -- so the type and IdInfo need no adjustment
    assertPpr (adjusted_type `eqTypeIgnoringMultiplicity` idType join_id)
              (ppr join_id <+> dcolon <+> ppr (idType join_id) $$ ppr cont) $
    join_id

  | otherwise
  = join_id `setIdType`       adjusted_type
            `setIdDmdSig`     nopSig
            `setIdCprSig`     topCprSig
            `setIdDemandInfo` topDmd
            `setIdArity`      0
            `setIdCallArity`  0
    -- Zap the results of earlier analyses:
    --    see Note [Zapping analysis results for join points]
  where
    -- See Note [Return type for join points]
    adjusted_type = adjustJoinPointType join_id mult res_ty
    mult          = contHoleScaling cont
    res_ty        = contResultType cont


adjustJoinPointType :: Id       -- Old join-point Id
                    -> Mult
                    -> Type     -- New result type
                    -> Type     -- Adjusted join-point Id type
-- (adjustJoinPointType join_id mult new_res_ty) does two things:
--
--   1. Compute the new return-type for the join point
--      See Note [Return type for join points]
-- including...
--   2. Adjust the multiplicity of arrows in the join-point type,
--      directed by 'mult'. See Note [Scaling join point arguments]
--
-- INVARIANT: If any of the first n binders are foralls, those tyvars
-- cannot appear in the original result type. See isValidJoinPointType.
adjustJoinPointType join_id mult new_res_ty
  = assert (isJoinId join_id) $
    go join_arity orig_ty
  where
    join_arity = idJoinArity join_id
    orig_ty    = idType join_id
    res_torc   = typeTypeOrConstraint new_res_ty :: TypeOrConstraint

    go :: JoinArity -> Type -> Type
    go n ty
      | n == 0
      = new_res_ty

      | Just (arg_bndr, body_ty) <- splitPiTy_maybe ty
      , let body_ty' = go (n-1) body_ty
      = case arg_bndr of
          Named b                          -> mkForAllTy b body_ty'
          Anon (Scaled arg_mult arg_ty) af -> mkFunTy af' arg_mult' arg_ty body_ty'
              where
                -- Using "!": See Note [Bangs in the Simplifier]
                -- mkMultMul: see Note [Scaling join point arguments]
                !arg_mult' = arg_mult `mkMultMul` mult

                -- the new_res_ty might be ConstraintLike while the original
                -- one was TypeLike.  So we may need to adjust the FunTyFlag.
                -- (see #23952)
                !af' = mkFunTyFlag (funTyFlagArgTypeOrConstraint af) res_torc

      | otherwise
      = pprPanic "adjustJoinPointType" (ppr join_arity <+> ppr orig_ty)
