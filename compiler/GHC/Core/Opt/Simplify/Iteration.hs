{-
(c) The AQUA Project, Glasgow University, 1993-1998

\section[Simplify]{The main module of the simplifier}
-}


{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE MultiWayIf #-}

module GHC.Core.Opt.Simplify.Iteration ( simplTopBinds, simplExpr, simplImpRules ) where

import GHC.Prelude

import GHC.Driver.Flags

import GHC.Core
import GHC.Core.Opt.Simplify.Monad
import GHC.Core.Opt.ConstantFold
import GHC.Core.Opt.Stats ( Tick(..) )
import GHC.Core.Opt.Simplify.Env
import GHC.Core.Opt.Simplify.Inline
import GHC.Core.Opt.Simplify.Utils
import GHC.Core.Opt.OccurAnal ( occurAnalyseExpr, zapLambdaBndrs )
import GHC.Core.Make
import GHC.Core.Coercion hiding ( substCo, substCoVar )
import qualified GHC.Core.Coercion as Coercion
import GHC.Core.Reduction
import GHC.Core.Coercion.Opt    ( optCoercion )
import GHC.Core.Type hiding ( substCo, substTy, substTyVar, extendTvSubst, extendCvSubst )
import GHC.Core.TyCo.Compare( eqType )
import GHC.Core.TyCo.Subst( isEmptyTvSubst )
import GHC.Core.FamInstEnv      ( topNormaliseType_maybe )
import GHC.Core.DataCon
import GHC.Core.Ppr     ( pprCoreExpr )
import GHC.Core.Unfold
import GHC.Core.Unfold.Make
import GHC.Core.Utils
import GHC.Core.Opt.Arity ( ArityType, exprArity, arityTypeBotSigs_maybe
                          , exprIsDeadEnd
                          , typeArity, arityTypeArity, etaExpandAT )
import GHC.Core.SimpleOpt ( exprIsConApp_maybe, joinPointBind_maybe )
import GHC.Core.FVs     ( mkRuleInfo {- exprsFreeIds -} )
import GHC.Core.Rules   ( lookupRule, getRules )
import GHC.Core.Multiplicity

import GHC.Hs.Extension

import GHC.Types.Literal   ( litIsLifted ) --, mkLitInt ) -- temporarily commented out. See #8326
import GHC.Types.SourceText
import GHC.Types.Id
import GHC.Types.Id.Info
import GHC.Types.InlinePragma
import GHC.Types.Name   ( mkSystemVarName, isExternalName, getOccFS )
import GHC.Types.Demand
import GHC.Types.Unique ( hasKey )
import GHC.Types.Basic
import GHC.Types.Var.Env ( extendInScopeSet )
import GHC.Types.Tickish

import GHC.Builtin.WiredIn.Prim( realWorldStatePrimTy )
import GHC.Builtin.KnownKeys( runRWKey, seqHashKey )
import GHC.Builtin.WiredIn.Ids( seqId )

import qualified GHC.Data.List.Infinite as Inf
import GHC.Data.List.Infinite ( Infinite(..) )
import GHC.Data.Maybe   ( orElse, mapMaybe )
import GHC.Data.FastString
import GHC.Data.OrdList ( OrdList, nilOL, unitOL, isNilOL, appOL, snocOL )
import GHC.Unit.Module ( moduleName )
import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Utils.Constants (debugIsOn)
import GHC.Utils.Monad  ( mapAccumLM, liftIO )
import GHC.Utils.Logger
import GHC.Utils.Misc

import Control.Monad

{-
The guts of the simplifier is in this module, but the driver loop for
the simplifier is in GHC.Core.Opt.Pipeline

Note [The big picture]
~~~~~~~~~~~~~~~~~~~~~~
The general shape of the simplifier is this:

  simplExpr :: SimplEnv -> InExpr -> SimplCont -> SimplM (SimplFloats, OutExpr)
  simplBind :: SimplEnv -> InBind -> SimplM (SimplFloats, SimplEnv)

 * SimplEnv contains
     - Simplifier mode
     - Ambient substitution
     - InScopeSet

 * SimplFloats contains
     - Let-floats (which includes ok-for-spec case-floats)
     - Join floats
     - InScopeSet (including all the floats)

 * Expressions
      simplExpr :: SimplEnv -> InExpr -> SimplCont
                -> SimplM (SimplFloats, OutExpr)
   The result of simplifying an /expression/ is (floats, expr)
      - A bunch of floats (let bindings, join bindings)
      - A simplified expression.
   The overall result is effectively (let floats in expr)

 * Bindings
      simplBind :: SimplEnv -> InBind -> SimplM (SimplFloats, SimplEnv)
   The result of simplifying a binding is
     - A bunch of floats, the last of which is the simplified binding
       There may be auxiliary bindings too; see prepareRhs
     - An environment suitable for simplifying the scope of the binding

   The floats may also be empty, if the binding is inlined unconditionally;
   in that case the returned SimplEnv will have an augmented substitution.

   The returned floats and env both have an in-scope set, and they are
   guaranteed to be the same.

Eta expansion
~~~~~~~~~~~~~~
For eta expansion, we want to catch things like

        case e of (a,b) -> \x -> case a of (p,q) -> \y -> r

If the \x was on the RHS of a let, we'd eta expand to bring the two
lambdas together.  And in general that's a good thing to do.  Perhaps
we should eta expand wherever we find a (value) lambda?  Then the eta
expansion at a let RHS can concentrate solely on the PAP case.

Note [In-scope set as a substitution]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
As per Note [Lookups in in-scope set], an in-scope set can act as
a substitution. Specifically, it acts as a substitution from variable to
variables /with the same unique/.

Why do we need this? Well, during the course of the simplifier, we may want to
adjust inessential properties of a variable. For instance, when performing a
beta-reduction, we change

    (\x. e) u ==> let x = u in e

We typically want to add an unfolding to `x` so that it inlines to (the
simplification of) `u`.

We do that by adding the unfolding to the binder `x`, which is added to the
in-scope set. When simplifying occurrences of `x` (every occurrence!), they are
replaced by their “updated” version from the in-scope set, hence inherit the
unfolding. This happens in `SimplEnv.substId`.

Another example. Consider

   case x of y { Node a b -> ...y...
               ; Leaf v   -> ...y... }

In the Node branch want y's unfolding to be (Node a b); in the Leaf branch we
want y's unfolding to be (Leaf v). We achieve this by adding the appropriate
unfolding to y, and re-adding it to the in-scope set. See the calls to
`addBinderUnfolding` in `Simplify.addAltUnfoldings` and elsewhere.

It's quite convenient. This way we don't need to manipulate the substitution all
the time: every update to a binder is automatically reflected to its bound
occurrences.

Note [Bangs in the Simplifier]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Both SimplFloats and SimplEnv do *not* generally benefit from making
their fields strict. I don't know if this is because of good use of
laziness or unintended side effects like closures capturing more variables
after WW has run.

But the end result is that we keep these lazy, but force them in some places
where we know it's beneficial to the compiler.

Similarly environments returned from functions aren't *always* beneficial to
force. In some places they would never be demanded so forcing them early
increases allocation. In other places they almost always get demanded so
it's worthwhile to force them early.

Would it be better to through every allocation of e.g. SimplEnv and decide
wether or not to make this one strict? Absolutely! Would be a good use of
someones time? Absolutely not! I made these strict that showed up during
a profiled build or which I noticed while looking at core for one reason
or another.

The result sadly is that we end up with "random" bangs in the simplifier
where we sometimes force e.g. the returned environment from a function and
sometimes we don't for the same function. Depending on the context around
the call. The treatment is also not very consistent. I only added bangs
where I saw it making a difference either in the core or benchmarks. Some
patterns where it would be beneficial aren't convered as a consequence as
I neither have the time to go through all of the core and some cases are
too small to show up in benchmarks.



************************************************************************
*                                                                      *
\subsection{Bindings}
*                                                                      *
************************************************************************
-}

simplTopBinds :: SimplEnv -> [InBind] -> SimplM (SimplFloats, SimplEnv)
-- See Note [The big picture]
simplTopBinds env0 binds0
  = do  {       -- Put all the top-level binders into scope at the start
                -- so that if a rewrite rule has unexpectedly brought
                -- anything into scope, then we don't get a complaint about that.
                -- It's rather as if the top-level binders were imported.
                -- See Note [Glomming] in "GHC.Core.Opt.OccurAnal".
        -- See Note [Bangs in the Simplifier]
        ; !env1 <- {-#SCC "simplTopBinds-simplRecBndrs" #-} simplRecBndrs env0 (bindersOfBinds binds0)
        ; (floats, env2) <- {-#SCC "simplTopBinds-simpl_binds" #-} simpl_binds env1 binds0
        ; freeTick SimplifierDone
        ; return (floats, env2) }
  where
        -- We need to track the zapped top-level binders, because
        -- they should have their fragile IdInfo zapped (notably occurrence info)
        -- That's why we run down binds and bndrs' simultaneously.
        --
    simpl_binds :: SimplEnv -> [InBind] -> SimplM (SimplFloats, SimplEnv)
    simpl_binds env []           = return (emptyFloats env, env)
    simpl_binds env (bind:binds) = do { (float,  env1) <- simpl_bind env bind
                                      ; (floats, env2) <- simpl_binds env1 binds
                                      -- See Note [Bangs in the Simplifier]
                                      ; let !floats1 = float `addFloats` floats
                                      ; return (floats1, env2) }

    simpl_bind env (Rec pairs)
      = simplRecBind env (BC_Let TopLevel Recursive) pairs
    simpl_bind env (NonRec b r)
      = do { let bind_cxt = BC_Let TopLevel NonRecursive
           ; (env', b') <- addBndrRules env b (lookupRecBndr env b) bind_cxt
           ; simplRecOrTopPair env' bind_cxt b b' r }

{-
************************************************************************
*                                                                      *
        Lazy bindings
*                                                                      *
************************************************************************

simplRecBind is used for
        * recursive bindings only
-}

simplRecBind :: SimplEnv -> BindContext
             -> [(InId, InExpr)]
             -> SimplM (SimplFloats, SimplEnv)
simplRecBind env0 bind_cxt pairs0
  = do  { (env1, triples) <- mapAccumLM add_rules env0 pairs0
        ; let new_bndrs = map sndOf3 triples
        ; (rec_floats, env2) <- enterRecGroupRHSs env1 new_bndrs $ \env ->
                                go env triples

           -- In rec_floats, all the `sfBinds` bindings are `FloatLet`s
        ; return (mkRecFloats rec_floats, env2) }
  where
    add_rules :: SimplEnv -> (InBndr,InExpr) -> SimplM (SimplEnv, (InBndr, OutBndr, InExpr))
        -- Add the (substituted) rules to the binder
    add_rules env (bndr, rhs)
        = do { (env', bndr') <- addBndrRules env bndr (lookupRecBndr env bndr) bind_cxt
             ; return (env', (bndr, bndr', rhs)) }

    go env [] = return (emptyFloats env, env)

    go env ((old_bndr, new_bndr, rhs) : pairs)
        = do { (float, env1) <- simplRecOrTopPair env bind_cxt
                                                  old_bndr new_bndr rhs
             ; (floats, env2) <- go env1 pairs
             ; return (float `addFloats` floats, env2) }

{-
simplOrTopPair is used for
        * recursive bindings (whether top level or not)
        * top-level non-recursive bindings

It assumes the binder has already been simplified, but not its IdInfo.
-}

simplRecOrTopPair :: SimplEnv
                  -> BindContext
                  -> InId -> OutBndr -> InExpr  -- Binder and rhs
                  -> SimplM (SimplFloats, SimplEnv)
-- Invariant: in the returned SimplFloats, all the `sfBinds` are `FloatLet`s
simplRecOrTopPair env bind_cxt old_bndr new_bndr rhs
  | Just env' <- preInlineLetUnconditionally env (bindContextLevel bind_cxt)
                                             old_bndr rhs env
  = {-#SCC "simplRecOrTopPair-pre-inline-uncond" #-}
    simplTrace "SimplBindr:inline-uncond1" (ppr old_bndr) $
    do { tick (PreInlineUnconditionally old_bndr)
       ; return ( emptyFloats env, env' ) }

  | otherwise
  = case bind_cxt of
      BC_Join is_rec cont -> simplTrace "SimplBind:join" (ppr old_bndr) $
                             simplJoinBind is_rec cont
                                           (old_bndr,env) (new_bndr,env) (rhs,env)

      BC_Let top_lvl is_rec -> simplTrace "SimplBind:normal" (ppr old_bndr) $
                               simplLazyBind top_lvl is_rec
                                             (old_bndr,env) (new_bndr,env) (rhs,env)

simplTrace :: String -> SDoc -> SimplM a -> SimplM a
simplTrace herald doc thing_inside = do
  logger <- getLogger
  if logHasDumpFlag logger Opt_D_verbose_core2core
    then logTraceMsg logger herald doc thing_inside
    else thing_inside

--------------------------
simplLazyBind :: TopLevelFlag -> RecFlag
              -> (InId, SimplEnv)       -- InBinder, and static env for its unfolding (if any)
              -> (OutId, SimplEnv)      -- OutBinder, and SimplEnv after simplifying that binder
                                        -- The OutId has IdInfo (notably RULES),
                                        -- except arity, unfolding
              -> (InExpr, SimplEnv)     -- The RHS and its static environment
              -> SimplM (SimplFloats, SimplEnv)
-- Precondition: Ids only, no TyVars; not a JoinId
-- Precondition: rhs obeys the let-can-float invariant
simplLazyBind top_lvl is_rec (bndr,unf_se) (bndr1,env) (rhs,rhs_se)
  = assert (isId bndr )
    assertPpr (not (isJoinId bndr)) (ppr bndr) $
    -- pprTrace "simplLazyBind" ((ppr bndr <+> ppr bndr1) $$ ppr rhs $$ ppr (seIdSubst rhs_se)) $
    do  { let   !rhs_env     = rhs_se `setInScopeFromE` env -- See Note [Bangs in the Simplifier]
                (tvs, body) = case collectTyAndValBinders rhs of
                                (tvs, [], body)
                                  | surely_not_lam body -> (tvs, body)
                                _                       -> ([], rhs)

                surely_not_lam (Lam {})     = False
                surely_not_lam (Tick t e)
                  | not (tickishFloatable t) = surely_not_lam e
                   -- eta-reduction could float
                surely_not_lam _            = True
                        -- Do not do the "abstract tyvar" thing if there's
                        -- a lambda inside, because it defeats eta-reduction
                        --    f = /\a. \x. g a x
                        -- should eta-reduce.

        ; (body_env, tvs') <- {-#SCC "simplBinders" #-} simplBinders rhs_env tvs
                -- See Note [Floating and type abstraction] in GHC.Core.Opt.Simplify.Utils

        -- Simplify the RHS
        ; let rhs_cont = mkRhsStop (substTy body_env (exprType body))
                                   is_rec (idDemandInfo bndr)
        ; (body_floats0, body0) <- {-#SCC "simplExprF" #-} simplExprF body_env body rhs_cont

        -- ANF-ise a constructor or PAP rhs
        ; (body_floats2, body2) <- {-#SCC "prepareBinding" #-}
                                   prepareBinding env top_lvl is_rec
                                               bndr1 (contResultType rhs_cont)
                                               body_floats0 body0

        ; (rhs_floats, body3) <- abstractFloats env top_lvl tvs' body_floats2 body2

        ; let env1 = env `setInScopeFromF` rhs_floats
        ; rhs' <- rebuildLam env1 tvs' body3 rhs_cont
        ; (bind_float, env2) <- completeBind (BC_Let top_lvl is_rec) (bndr,unf_se) (bndr1,rhs',env1)
        ; return (rhs_floats `addFloats` bind_float, env2) }

--------------------------
simplJoinBind :: RecFlag
              -> SimplCont
              -> (InId, SimplEnv)       -- InBinder, with static env for its unfolding
              -> (OutId, SimplEnv)      -- OutBinder; SimplEnv has the binder in scope
                                        -- The OutId has IdInfo, except arity, unfolding
              -> (InExpr, SimplEnv)     -- The right hand side and its env
              -> SimplM (SimplFloats, SimplEnv)
simplJoinBind is_rec cont (old_bndr, unf_se) (new_bndr, env) (rhs, rhs_se)
  = do  { let rhs_env = rhs_se `setInScopeFromE` env
        ; rhs' <- simplJoinRhs rhs_env old_bndr rhs cont
        ; completeBind (BC_Join is_rec cont) (old_bndr, unf_se) (new_bndr, rhs', env) }

--------------------------
simplAuxBind :: SimplEnv
             -> Id            -- Binder; not a JoinId
             -> OutExpr       -- Simplified RHS
             -> SimplM (SimplFloats, SimplEnv)
-- A specialised variant of completeBindX used to construct non-recursive
-- auxiliary bindings, notably in knownCon.
--
-- The binder comes from a case expression (case binder or alternative)
-- and so does not have rules, unfolding, inline pragmas etc.
--
-- Preconditions (both checked by assertions):
--   * bndr is an Id, and not a JoinId
--   * rhs satisfies the let-can-float invariant, even if bndr is dead
--     (we must not discard, say, a diverging RHS of unlifted type)

simplAuxBind env bndr new_rhs
  | assertPpr (isId bndr && not (isJoinId bndr)) (ppr bndr) $
    assertPpr (not (needsCaseBinding (exprType new_rhs) new_rhs))
              (text "simplAuxBind: let-can-float" <+> ppr bndr $$ ppr new_rhs) $
    False   -- This guard just checks the preconditions
  = absurd

  | isDeadBinder bndr   -- Not uncommon; e.g. case (a,b) of c { (p,q) -> p }
  = return (emptyFloats env, env)    --  Here c is dead, and we avoid
                                     --  creating the binding c = (a,b)


  -- Next we have a fast-path for cases that would be inlined unconditionally by
  -- completeBind: but it seems not uncommon, and it turns to be a little more
  -- efficient (in compile time allocations) to do it here.
  -- Effectively this is just a vastly-simplified postInlineUnconditionally
  --   See Note [Post-inline for single-use things] in GHC.Core.Opt.Simplify.Utils
  -- We could instead use postInlineUnconditionally itself, but I think it's simpler
  --   and more direct to focus on the "hot" cases.
  -- e.g. auxiliary bindings have no NOLINE pragmas, RULEs, or stable unfoldings
  | exprIsTrivial new_rhs  -- Short-cut for let x = y in ...
    || case (idOccInfo bndr) of
          OneOcc{ occ_n_br = 1, occ_in_lam = NotInsideLam } -> True
          _                                                 -> False
  = return ( emptyFloats env
           , extendCvIdSubst env bndr new_rhs )  -- bndr can be a CoVar

  | otherwise
  = do  { -- ANF-ise the RHS
          let !occ_fs = getOccFS bndr
        ; (anf_floats, rhs1) <- prepareRhs env NotTopLevel occ_fs new_rhs
        ; unless (isNilOL anf_floats) (tick LetFloatFromLet)
        ; let rhs_floats = emptyFloats env `addLetFloats` anf_floats

          -- Simplify the binder and complete the binding
        ; (env1, new_bndr) <- simplNonRecBndr (env `setInScopeFromF` rhs_floats) bndr
        ; (bind_float, env2) <- completeBind (BC_Let NotTopLevel NonRecursive)
                                             (bndr, env) (new_bndr, rhs1, env1)

        ; return (rhs_floats `addFloats` bind_float, env2) }
  where
    absurd = panic "simplAuxBind"  -- The guard is always False



{- *********************************************************************
*                                                                      *
           Cast worker/wrapper
*                                                                      *
************************************************************************

Note [Cast worker/wrapper]
~~~~~~~~~~~~~~~~~~~~~~~~~~
When we have a binding
   x = e |> co
we want to do something very similar to worker/wrapper:
   $wx = e
   x = $wx |> co

We call this making a cast worker/wrapper in tryCastWorkerWrapper.

The main motivaiton is that x can be inlined freely.  There's a chance
that e will be a constructor application or function, or something
like that, so moving the coercion to the usage site may well cancel
the coercions and lead to further optimisation.  Example:

     data family T a :: *
     data instance T Int = T Int

     foo :: Int -> Int -> Int
     foo m n = ...
        where
          t = T m
          go 0 = 0
          go n = case t of { T m -> go (n-m) }
                -- This case should optimise

A second reason for doing cast worker/wrapper is that the worker/wrapper
pass after strictness analysis can't deal with RHSs like
     f = (\ a b c. blah) |> co
Instead, it relies on cast worker/wrapper to get rid of the cast,
leaving a simpler job for demand-analysis worker/wrapper.  See #19874.

Wrinkles

(CWW1) We must /not/ do cast w/w on
     f = g |> co
   otherwise it'll just keep repeating forever! You might think this
   is avoided because the call to tryCastWorkerWrapper is guarded by
   preInlineUnconditionally, but I'm worried that a loop-breaker or an
   exported Id might say False to preInlineUnconditionally.

(CWW2) We need to be careful with inline/noinline pragmas:
       rec { {-# NOINLINE f #-}
             f = (...g...) |> co
           ; g = ...f... }
   This is legitimate -- it tells GHC to use f as the loop breaker
   rather than g.  Now we do the cast thing, to get something like
       rec { $wf = ...g...
           ; f = $wf |> co
           ; g = ...f... }
   Where should the NOINLINE pragma go?  If we leave it on f we'll get
     rec { $wf = ...g...
         ; {-# NOINLINE f #-}
           f = $wf |> co
         ; g = ...f... }
   and that is bad: the whole point is that we want to inline that
   cast!  We want to transfer the pragma to $wf:
      rec { {-# NOINLINE $wf #-}
            $wf = ...g...
          ; f = $wf |> co
          ; g = ...f... }
   c.f. Note [Worker/wrapper for NOINLINE functions] in GHC.Core.Opt.WorkWrap.

(CWW3) We should still do cast w/w even if `f` is INLINEABLE.  E.g.
      {- f: Stable unfolding (arity 2) = <stable-big> -}
      f = (\xy. <big-body>) |> co
   Then we want to w/w to
      {- $wf: Stable unfolding = <stable-big> |> sym co -}
      $wf = \xy. <big-body>
      f = $wf |> co
   Notice that the stable unfolding moves to the worker!  Now demand analysis
   will work fine on $wf, whereas it has trouble with the original f.
   c.f. Note [Worker/wrapper for INLINABLE functions] in GHC.Core.Opt.WorkWrap.

(CWW4) We should /not/ do cast w/w for INLINE functions (hence `hasInlineUnfolding`
   in `tryCastWorkerWrapper`) because they'll definitely be inlined anyway, cast
   and all.

   Moreover, if we do cast w/w for an INLINE function with arity zero, we get
   something really silly: we inline that "worker" right back into the wrapper!
   In fact it is Much Worse than a no-op, because we have then lost the stable
   unfolding --- aargh (see #26903).  E.g. similar example to (CWW3)
      {- g: Stable unfolding (arity 0) = <stable-big> -}   NB arity 0!
      g = (\xy. <big-body>) |> co
   If we w/w to this:
      {- $wg: Stable unfolding (arity 0) = <stable-big> |> sym co -}
      $wg = \xy. <big-body>
      g = $wg |> co
   then we'll inline $wg at the call site in `g` giving
      {- $wg: Stable unfolding (arity 0) = <stable-big> |> sym co -}
      $wg = \xy. <big-body>
      g = (<stable-big> |> sym co) |> co
   and now we'll drop `$wg` as dead and we have lost the unfolding on `g`.
   (We could /also/ give the binding `g = $wf |> co` a stable unfolding. Then
   things would work right; but there is also no point in doing the cast
   worker/wrapper in the first place.)

   NB: you might wonder about a loop-breaker with an INLINE pragma; after all, a
   loop breaker won't "definitely be inlined anyway", so arguably we should not
   disable cast w/w/ for it.  But a Rec group can /look/ recursive at an early
   stage, and subsequently /become/ non-recursive after some simplification.
   (This is common in instance decls; see Note [Checking for INLINE loop breakers]
   in GHC.Core.Lint.)  So the danger is that we'll permanently lose that stable
   unfolding that we specifically wanted (#26903).  Simple solution: disable cast
   w/w for /any/ INLINE function.  See the defn
   of `GHC.Types.Id.Info.hasInlineUnfolding`.

   The danger is that an INLINE pragma on a genuninely-recursive function
   will kill worker-wrapper.  Well, so be it.  They are pretty suspicious anyway;
   see Note [Checking for INLINE loop breakers].

All these wrinkles are exactly like worker/wrapper for strictness analysis:
  f is the wrapper and must inline like crazy
  $wf is the worker and must carry f's original pragma
See Note [Worker/wrapper for INLINABLE functions]
and Note [Worker/wrapper for NOINLINE functions] in GHC.Core.Opt.WorkWrap.

See #17673, #18093, #18078, #19890.

Note [Preserve strictness in cast w/w]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In the Note [Cast worker/wrapper] transformation, keep the strictness info.
Eg
        f = e `cast` co    -- f has strictness SSL
When we transform to
        f' = e             -- f' also has strictness SSL
        f = f' `cast` co   -- f still has strictness SSL

Its not wrong to drop it on the floor, but better to keep it.

Note [Preserve RuntimeRep info in cast w/w]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We must not do cast w/w when the presence of the coercion is needed in order
to determine the runtime representation.

Example:

  Suppose we have a type family:

    type F :: RuntimeRep
    type family F where
      F = LiftedRep

  together with a type `ty :: TYPE F` and a top-level binding

    a :: ty |> TYPE F[0]

  The kind of `ty |> TYPE F[0]` is `LiftedRep`, so `a` is a top-level lazy binding.
  However, were we to apply cast w/w, we would get:

    b :: ty
    b = ...

    a :: ty |> TYPE F[0]
    a = b `cast` GRefl (TYPE F[0])

  Now we are in trouble because `ty :: TYPE F` does not have a known runtime
  representation, because we need to be able to reduce the nullary type family
  application `F` to find that out.

Conclusion: only do cast w/w when doing so would not lose the RuntimeRep
information. That is, when handling `Cast rhs co`, don't attempt cast w/w
unless the kind of the type of rhs is concrete, in the sense of
Note [Concrete types] in GHC.Tc.Utils.Concrete.
-}

tryCastWorkerWrapper :: SimplEnv -> BindContext
                     -> InId -> OutId -> OutExpr
                     -> SimplM (SimplFloats, SimplEnv)
-- See Note [Cast worker/wrapper]
-- Binder /can/ be a JoinId
tryCastWorkerWrapper env bind_cxt old_bndr bndr (Cast rhs co)
  | BC_Let top_lvl is_rec <- bind_cxt  -- Not join points
  , not (isDFunId bndr) -- nor DFuns; cast w/w is no help, and we can't transform
                        --            a DFunUnfolding in mk_worker_unfolding
  , not (exprIsTrivial rhs)          -- Not x = y |> co; see (CWW1)
  , not (hasInlineUnfolding info)    -- Not INLINE things: see (CWW4)
  , typeHasFixedRuntimeRep work_ty   -- Don't peel off a cast if doing so would
                                     -- lose the underlying runtime representation.
                                     -- See Note [Preserve RuntimeRep info in cast w/w]
  , not (isOpaquePragma (idInlinePragma old_bndr)) -- Not for OPAQUE bindings
                                                   -- See Note [OPAQUE pragma]
  = do  { uniq <- getUniqueM
        ; let work_name = mkSystemVarName uniq occ_fs
              work_id   = mkLocalIdWithInfo work_name ManyTy work_ty work_info

        ; (rhs_floats, work_rhs)
              <- prepareBinding env top_lvl is_rec work_id work_ty (emptyFloats env) rhs

        ; work_unf <- mk_worker_unfolding top_lvl work_id work_rhs
        ; let  work_id_w_unf = work_id `setIdUnfolding` work_unf
               floats   = rhs_floats `addLetFloat` NonRec work_id_w_unf work_rhs
               triv_rhs = Cast (Var work_id_w_unf) co

        ; if postInlineUnconditionally env bind_cxt old_bndr bndr triv_rhs
             -- Almost always True, because the RHS is trivial
             -- In that case we want to eliminate the binding fast
             -- We conservatively use postInlineUnconditionally so that we
             -- check all the right things
          then do { tick (PostInlineUnconditionally bndr)
                  ; return ( floats
                           , extendIdSubst (setInScopeFromF env floats) old_bndr $
                             DoneEx triv_rhs NotJoinPoint ) }

          else do { wrap_unf <- mkLetUnfolding env top_lvl VanillaSrc bndr triv_rhs
                  ; let bndr' = bndr `setInlinePragma` mkCastWrapperInlinePrag (idInlinePragma bndr)
                                `setIdUnfolding`  wrap_unf
                        floats' = floats `addLetFloat` NonRec bndr' triv_rhs
                  ; return ( floats', setInScopeFromF env floats' ) } }
  where
    -- Force the occ_fs so that the old Id is not retained in the new Id.
    !occ_fs = getOccFS bndr
    work_ty = coercionLKind co
    info   = idInfo bndr
    work_arity = arityInfo info `min` typeArity work_ty

    work_info = vanillaIdInfo `setDmdSigInfo`     dmdSigInfo info
                              `setCprSigInfo`     cprSigInfo info
                              `setDemandInfo`     demandInfo info
                              `setInlinePragInfo` inlinePragInfo info
                              `setArityInfo`      work_arity
           -- We do /not/ want to transfer OccInfo, Rules
           -- Note [Preserve strictness in cast w/w]
           -- and (CWW2) of Note [Cast worker/wrapper]

    ----------- Worker unfolding -----------
    -- Stable case: if there is a stable unfolding we have to compose with (Sym co);
    --   the next round of simplification will do the job
    -- Non-stable case: use work_rhs
    -- See (CWW4) of Note [Cast worker/wrapper]
    mk_worker_unfolding top_lvl work_id work_rhs
      = case realUnfoldingInfo info of -- NB: the real one, even for loop-breakers
           unf@(CoreUnfolding { uf_tmpl = unf_rhs, uf_src = src })
             | isStableSource src -> return (unf { uf_tmpl = mkCast unf_rhs (mkSymCo co) })
           _ -> mkLetUnfolding env top_lvl VanillaSrc work_id work_rhs

tryCastWorkerWrapper env _ _ bndr rhs  -- All other bindings
  = do { traceSmpl "tcww:no" (vcat [ text "bndr:" <+> ppr bndr
                                   , text "rhs:" <+> ppr rhs ])
        ; return (mkFloatBind env (NonRec bndr rhs)) }

mkCastWrapperInlinePrag :: InlinePragma GhcTc -> InlinePragma GhcTc
-- See Note [Cast worker/wrapper]
mkCastWrapperInlinePrag prag = prag
  `setInlinePragmaSource` src_txt
  `setInlinePragmaSaturation` AnySaturation
  `setInlinePragmaActivation` wrap_act
  -- 1. 'Activation' is conditionally updated
  --    See Note [Wrapper activation]
  --       in GHC.Core.Opt.WorkWrap
  -- 2. 'InlineSpec' is also preserved
  --    See Note [Worker/wrapper for INLINABLE functions]
  --       in GHC.Core.Opt.WorkWrap
  -- 3. 'RuleMatchInfo' is (and must be) unaffected
  where
    -- See Note [Wrapper activation] in GHC.Core.Opt.WorkWrap
    -- But simpler, because we don't need to disable during InitialPhase
    wrap_act | isNeverActive fn_act = activateDuringFinal
             | otherwise            = fn_act
    fn_act  = inlinePragmaActivation prag
    src_txt = SourceText $ fsLit "{-# INLINE"

{- *********************************************************************
*                                                                      *
           prepareBinding, prepareRhs, makeTrivial
*                                                                      *
********************************************************************* -}

prepareBinding :: SimplEnv -> TopLevelFlag -> RecFlag
               -> Id       -- Used only for its OccName; can be InId or OutId
               -> OutType  -- The type of the RHS
               -> SimplFloats -> OutExpr
               -> SimplM (SimplFloats, OutExpr)
-- In (prepareBinding ... bndr floats rhs), the binding is really just
--    bndr = let floats in rhs
-- Maybe we can ANF-ise this binding and float out; e.g.
--    bndr = let a = f x in K a a (g x)
-- we could float out to give
--    a    = f x
--    tmp  = g x
--    bndr = K a a tmp
-- That's what prepareBinding does
-- Precondition: binder is not a JoinId
-- Postcondition: returns a SimplFloats that contains only let-bindings;
--                see Note [doFloatFromRhs]
prepareBinding env top_lvl is_rec bndr rhs_ty rhs_floats rhs
  = do { -- Never float join-floats out of a non-join let-binding (which this is)
         -- So wrap the body in the join-floats right now
         -- Hence: rhs_floats1 consists only of let-floats
         let (rhs_floats1, rhs1) = wrapJoinFloatsX rhs_floats rhs

         -- rhs_env: add to in-scope set the binders from rhs_floats
         -- so that prepareRhs knows what is in scope in rhs
       ; let rhs_env = env `setInScopeFromF` rhs_floats1
             -- Force the occ_fs so that the old Id is not retained in the new Id.
             !occ_fs = getOccFS bndr

       -- Now ANF-ise the remaining rhs
       ; (anf_lets, rhs2) <- prepareRhs rhs_env top_lvl occ_fs rhs1

       -- Finally, decide whether or not to float
       ; case doFloatFromRhs env top_lvl is_rec rhs_floats1 anf_lets rhs2 of
           Just floats'  -- Float!
             -> do { unless (isEmptyFloatBinds (sfBinds floats')) $
                     tick LetFloatFromLet
                   ; return (floats', rhs2) }

           Nothing -- Abandon floating altogether; revert to original rhs
                   -- Since we have already built rhs1, we just need to add
                   -- rhs_floats1 to it
             -> do { rhs' <- simplWrapFloats (seMode env) rhs_floats1 rhs1 rhs_ty
                   ; return (emptyFloats env, rhs') } }

{- Note [prepareRhs]
~~~~~~~~~~~~~~~~~~~~
prepareRhs takes a putative RHS, checks whether it's a PAP or
constructor application and, if so, converts it to ANF, so that the
resulting thing can be inlined more easily.  Thus
        x = (f a, g b)
becomes
        t1 = f a
        t2 = g b
        x = (t1,t2)

We also want to deal well cases like this
        v = (f e1 `cast` co) e2
Here we want to make e1,e2 trivial and get
        x1 = e1; x2 = e2; v = (f x1 `cast` co) v2
That's what the 'go' loop in prepareRhs does
-}

prepareRhs :: HasDebugCallStack
           => SimplEnvIS -> TopLevelFlag
           -> FastString    -- Base for any new variables
           -> OutExpr
           -> SimplM (OrdList OutBind, OutExpr)
-- Transforms a RHS into a better RHS by ANF'ing args
-- for expandable RHSs: constructors and PAPs
-- e.g        x = Just e
-- becomes    a = e               -- 'a' is fresh
--            x = Just a
-- See Note [prepareRhs]
prepareRhs env top_lvl occ rhs0
  | is_expandable = anfise rhs0
  | otherwise     = return (nilOL, rhs0)
  where
    -- We can't use exprIsExpandable because the WHOLE POINT is that
    -- we want to treat (K <big>) as expandable, because we are just
    -- about "anfise" the <big> expression.  exprIsExpandable would
    -- just say no!
    is_expandable = go rhs0 0
       where
         go (Var fun) n_val_args       = isExpandableApp fun n_val_args
         go (App fun arg) n_val_args
           | isTypeArg arg             = go fun n_val_args
           | otherwise                 = go fun (n_val_args + 1)
         go (Cast rhs _)  n_val_args   = go rhs n_val_args
         go (Tick _ rhs)  n_val_args   = go rhs n_val_args
         go _             _            = False

    anfise :: OutExpr -> SimplM (OrdList OutBind, OutExpr)
    anfise (Cast rhs co)
        = do { (floats, rhs') <- anfise rhs
             ; return (floats, Cast rhs' co) }
    anfise (App fun (Type ty))
        = do { (floats, rhs') <- anfise fun
             ; return (floats, App rhs' (Type ty)) }
    anfise (App fun arg)
        = do { (floats1, fun') <- anfise fun
             ; (floats2, arg') <- makeTrivial env top_lvl topDmd occ arg
             ; return (floats1 `appOL` floats2, App fun' arg') }
    anfise (Var fun)
        = return (nilOL, Var fun)

    anfise (Tick t rhs)
        -- We want to be able to float bindings past this tick.
        -- Non-scoping ticks don't care.
        | tickishHasNoScope t
        = do { (floats, rhs') <- anfise rhs
             ; return (floats, Tick t rhs') }

        -- On the other hand, for scoping ticks we need to be able to
        -- copy them on the floats, which in turn is only allowed if
        -- we can obtain non-counting ticks.
        | (not (tickishCounts t) || tickishCanSplit t)
        = do { (floats, rhs') <- anfise rhs
             ; let tickIt (id, expr) = (id, mkTick (mkNoCount t) expr)
                   floats' = mapLetFloats floats tickIt
             ; return (floats', Tick t rhs') }

    anfise other = return (nilOL, other)

makeTrivialArg :: HasDebugCallStack => SimplEnvIS -> ArgSpec
               -> SimplM (OrdList OutBind, ArgSpec)
makeTrivialArg env arg@(ValArg { as_arg = e, as_dmd = dmd })
  = do { (floats, e') <- makeTrivial env NotTopLevel dmd (fsLit "arg") e
       ; return (floats, arg { as_arg = e' }) }
makeTrivialArg _ arg@(TyArg {})
  = return (nilOL, arg)

makeTrivial :: HasDebugCallStack
            => SimplEnvIS -> TopLevelFlag -> Demand
            -> FastString  -- ^ A "friendly name" to build the new binder from
            -> OutExpr
            -> SimplM (OrdList OutBind, OutExpr)
-- Binds the expression to a variable, if it's not trivial, returning the variable
-- For the Demand argument, see Note [Keeping demand info in StrictArg Plan A]
makeTrivial env top_lvl dmd occ_fs expr
  | exprIsTrivial expr                          -- Already trivial
  || not (bindingOk top_lvl expr expr_ty)       -- Cannot trivialise
                                                --   See Note [Cannot trivialise]
  = return (nilOL, expr)

  | Cast expr' co <- expr
  = do { (floats, triv_expr) <- makeTrivial env top_lvl dmd occ_fs expr'
       ; return (floats, Cast triv_expr co) }

  | otherwise -- 'expr' is not of form (Cast e co)
  = do  { (floats, expr1) <- prepareRhs env top_lvl occ_fs expr
        ; uniq <- getUniqueM
        ; let name = mkSystemVarName uniq occ_fs
              var  = mkLocalIdWithInfo name ManyTy expr_ty id_info

        -- Now something very like completeBind,
        -- but without the postInlineUnconditionally part
        ; (arity_type, expr2) <- tryEtaExpandRhs env (BC_Let top_lvl NonRecursive) var expr1
          -- Technically we should extend the in-scope set in 'env' with
          -- the 'floats' from prepareRHS; but they are all fresh, so there is
          -- no danger of introducing name shadowing in eta expansion

        ; unf <- mkLetUnfolding env top_lvl VanillaSrc var expr2

        ; let final_id = addLetBndrInfo var arity_type unf
              bind     = NonRec final_id expr2

        ; traceSmpl "makeTrivial" (vcat [text "final_id" <+> ppr final_id, text "rhs" <+> ppr expr2 ])
        ; return ( assertPpr (not (needsCaseBinding expr_ty expr2)) (ppr bind) $
                         -- See bindingOk and Note [Cannot trivialise]
                   floats `snocOL` bind, Var final_id ) }
  where
    id_info = vanillaIdInfo `setDemandInfo` dmd
    expr_ty = exprType expr

bindingOk :: TopLevelFlag -> CoreExpr -> Type -> Bool
-- True iff we can have a let-binding of this expression at this level
-- Precondition: the type is the type of the expression
-- See Note [Cannot trivialise]
bindingOk top_lvl expr expr_ty
  | isTopLevel top_lvl = exprIsTopLevelBindable expr expr_ty
  | otherwise          = not (needsCaseBinding expr_ty expr)

{- Note [Cannot trivialise]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
The goal of makeTrivial (when called from prepareRhs) is to transform
    x = Just (f y)
into
    x = let z = f y in Just z
and thence, by floating, into
    z = f y
    x = Just z
so that x is bound to a value.  It returns only let-bindings, so
sometimes it cannot trivialise its argument, and must return it unchanged.

(CT1) Nested bindings.  Suppose that (f y) had type Int#, with a different data
  constructor Just' :: Int# -> T.  Then we cannot let-bind (f y), because that
  would violate the let-can-float invariant (unless (f y) is ok-for-speculation).
  We could case-bind it instead, to get
       x = case f y of r -> Just' r
  but there is no point: x is no more of a value than it was before.  So we
  lose nothing by not trivialising (f y); CorePrep will case-bind it anyway.
  Hence the needsCaseBinding test in bindingOk.  (See also #27910.)

  makeTrivialArg, called from mkDupableCont, may therefore return a non-trivial
  argument, which may then be duplicated into several branches.  That duplicates
  code but not work, since only one branch is executed.

(CT2) Top-level bindings.  Consider:
     f :: Int -> Addr#

     foo :: Bar
     foo = Bar (f 3)

  Then we can't ANF-ise foo, even though we'd like to, because
  we can't make a top-level binding for the Addr# (f 3). And if
  so we don't want to turn it into
     foo = let x = f 3 in Bar x
  because we'll just end up inlining x back, and that makes the
  simplifier loop.  Better not to ANF-ise it at all.

  Literal strings are an exception.

     foo = Ptr "blob"#

  We want to turn this into:

     foo1 = "blob"#
     foo = Ptr foo1

  See Note [Core top-level string literals] in GHC.Core.

************************************************************************
*                                                                      *
          Completing a lazy binding
*                                                                      *
************************************************************************

completeBind
  * deals only with Ids, not TyVars
  * takes an already-simplified binder and RHS
  * is used for both recursive and non-recursive bindings
  * is used for both top-level and non-top-level bindings

It does the following:
  - tries discarding a dead binding
  - tries PostInlineUnconditionally
  - add unfolding [this is the only place we add an unfolding]
  - add arity
  - extend the InScopeSet of the SimplEnv

It does *not* attempt to do let-to-case.  Why?  Because it is used for
  - top-level bindings (when let-to-case is impossible)
  - many situations where the "rhs" is known to be a WHNF
                (so let-to-case is inappropriate).

Nor does it do the atomic-argument thing
-}

completeBind :: BindContext
             -> (InId, SimplEnv)           -- Old binder, and the static envt in which to simplify
                                           --   its stable unfolding (if any)
             -> (OutId, OutExpr, SimplEnv) -- New binder and rhs; can be a JoinId.
                                           -- And the SimplEnv with that OutId in scope.
             -> SimplM (SimplFloats, SimplEnv)
-- completeBind may choose to do its work
--      * by extending the substitution (e.g. let x = y in ...)
--      * or by adding to the floats in the envt
--
-- Binder /can/ be a JoinId
-- Precondition: rhs obeys the let-can-float invariant
completeBind bind_cxt (old_bndr, unf_se) (new_bndr, new_rhs, env)
 | isCoVar old_bndr
 = case new_rhs of
     Coercion co -> return (emptyFloats env, extendCvSubst env old_bndr co)
     _           -> return (mkFloatBind env (NonRec new_bndr new_rhs))

 | otherwise
 = assert (isId new_bndr) $
   do { let old_info = idInfo old_bndr
            old_unf  = realUnfoldingInfo old_info

         -- Do eta-expansion on the RHS of the binding
         -- See Note [Eta-expanding at let bindings] in GHC.Core.Opt.Simplify.Utils
      ; (new_arity, eta_rhs) <- tryEtaExpandRhs env bind_cxt new_bndr new_rhs

        -- Simplify the unfolding; see Note [Environment for simplLetUnfolding]
      ; new_unfolding <- simplLetUnfolding (unf_se `setInScopeFromE` env)
                            bind_cxt old_bndr
                            eta_rhs (idType new_bndr) new_arity old_unf

      ; let new_bndr_w_info = addLetBndrInfo new_bndr new_arity new_unfolding
        -- See Note [In-scope set as a substitution]

      ; if postInlineUnconditionally env bind_cxt old_bndr new_bndr_w_info eta_rhs

        then -- Inline and discard the binding
             do  { tick (PostInlineUnconditionally old_bndr)
                 ; let unf_rhs = maybeUnfoldingTemplate new_unfolding `orElse` eta_rhs
                          -- See Note [Use occ-anald RHS in postInlineUnconditionally]
                 ; simplTrace "PostInlineUnconditionally" (ppr new_bndr <+> ppr unf_rhs) $
                   return ( emptyFloats env
                          , extendIdSubst env old_bndr $
                            DoneEx unf_rhs (idJoinPointHood new_bndr)) }
                -- Use the substitution to make quite, quite sure that the
                -- substitution will happen, since we are going to discard the binding

        else -- Keep the binding; do cast worker/wrapper
--             simplTrace "completeBind" (vcat [ text "bndrs" <+> ppr old_bndr <+> ppr new_bndr
--                                             , text "eta_rhs" <+> ppr eta_rhs ]) $
             tryCastWorkerWrapper env bind_cxt old_bndr new_bndr_w_info eta_rhs }

addLetBndrInfo :: OutId -> ArityType -> Unfolding -> OutId
addLetBndrInfo new_bndr new_arity_type new_unf
  = new_bndr `setIdInfo` info5
  where
    new_arity = arityTypeArity new_arity_type
    info1 = idInfo new_bndr `setArityInfo` new_arity

    -- Unfolding info: Note [Setting the new unfolding]
    info2 = info1 `setUnfoldingInfo` new_unf

    -- Demand info: Note [Setting the demand info]
    info3 | isEvaldUnfolding new_unf
          = lazifyDemandInfo info2 `orElse` info2
          | otherwise
          = info2

    -- Bottoming bindings: see Note [Bottoming bindings]
    info4 = case arityTypeBotSigs_maybe new_arity_type of
        Nothing -> info3
        Just (ar, str_sig, cpr_sig) -> assert (ar == new_arity) $
                                       info3 `setDmdSigInfo` str_sig
                                             `setCprSigInfo` cpr_sig

     -- Zap call arity info. We have used it by now (via
     -- `tryEtaExpandRhs`), and the simplifier can invalidate this
     -- information, leading to broken code later (e.g. #13479)
    info5 = zapCallArityInfo info4


{- Note [Bottoming bindings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose we have
   let x = error "urk"
   in ...(case x of <alts>)...
or
   let f = \y. error (y ++ "urk")
   in ...(case f "foo" of <alts>)...

Then we'd like to drop the dead <alts> immediately.  So it's good to
propagate the info that x's (or f's) RHS is bottom to x's (or f's)
IdInfo as rapidly as possible.

We use tryEtaExpandRhs on every binding, and it turns out that the
arity computation it performs (via GHC.Core.Opt.Arity.findRhsArity) already
does a simple bottoming-expression analysis.  So all we need to do
is propagate that info to the binder's IdInfo.

This showed up in #12150; see comment:16.

There is a second reason for settting  the strictness signature. Consider
   let -- f :: <[S]b>
       f = \x. error "urk"
   in ...(f a b c)...
Then, in GHC.Core.Opt.Arity.findRhsArity we'll use the demand-info on `f`
to eta-expand to
   let f = \x y z. error "urk"
   in ...(f a b c)...

But now f's strictness signature has too short an arity; see
GHC.Core.Opt.DmdAnal Note [idArity varies independently of dmdTypeDepth].
Fortuitously, the same strictness-signature-fixup code
gives the function a new strictness signature with the right number of
arguments.  Example in stranal/should_compile/EtaExpansion.

Note [Setting the demand info]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If the unfolding is a value, the demand info may
go pear-shaped, so we nuke it.  Example:
     let x = (a,b) in
     case x of (p,q) -> h p q x
Here x is certainly demanded. But after we've nuked
the case, we'll get just
     let x = (a,b) in h a b x
and now x is not demanded (I'm assuming h is lazy)
This really happens.  Similarly
     let f = \x -> e in ...f..f...
After inlining f at some of its call sites the original binding may
(for example) be no longer strictly demanded.
The solution here is a bit ad hoc...

Note [Use occ-anald RHS in postInlineUnconditionally]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose we postInlineUnconditionally 'f in
  let f = \x -> x True in ...(f blah)...
then we'd like to inline the /occ-anald/ RHS for 'f'.  If we
use the non-occ-anald version, we'll end up with a
    ...(let x = blah in x True)...
and hence an extra Simplifier iteration.

We already /have/ the occ-anald version in the Unfolding for
the Id.  Well, maybe not /quite/ always.  If the binder is Dead,
postInlineUnconditionally will return True, but we may not have an
unfolding because it's too big. Hence the belt-and-braces `orElse`
in the defn of unf_rhs.  The Nothing case probably never happens.

Note [Environment for simplLetUnfolding]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We need to be rather careful about the static environment in which
we simplify a stable unfolding.  Consider (#24242):

  f x = let y_Xb = ... in
        let step1_Xb {Stable unfolding = ....y_Xb...} = rhs in
         ...

Note that `y_Xb` and `step1_Xb` have the same unique (`Xb`). This can happen;
see Note [Shadowing in Core] in GHC.Core, and Note [Shadowing in the Simplifier].
This is perfectly fine. The `y_Xb` in the stable unfolding of the non-
recursive binding for `step1` refers, of course, to `let y_Xb = ....`.
When simplifying the binder `step1_Xb` we'll give it a new unique, and
extend the static environment with [Xb :-> step1_Xc], say.

But when simplifying step1's stable unfolding, we must use static environment
/before/ simplifying the binder `step1_Xb`; that is, a static envt that maps
[Xb :-> y_Xb], /not/ [Xb :-> step1_Xc].

That is why we pass around a pair `(InId, SimplEnv)` for the binder, keeping
track of the right environment for the unfolding of that InId.  See the type
of `simplLazyBind`, `simplJoinBind`, `completeBind`.

This only matters when we have
  - A non-recursive binding for f
  - has a stable unfolding
  - and that unfolding mentions a variable y
  - that has the same unique as f.
So triggering  a bug here is really hard!

************************************************************************
*                                                                      *
\subsection[Simplify-simplExpr]{The main function: simplExpr}
*                                                                      *
************************************************************************

The reason for this OutExprStuff stuff is that we want to float *after*
simplifying a RHS, not before.  If we do so naively we get quadratic
behaviour as things float out.

To see why it's important to do it after, consider this (real) example:

        let t = f x
        in fst t
==>
        let t = let a = e1
                    b = e2
                in (a,b)
        in fst t
==>
        let a = e1
            b = e2
            t = (a,b)
        in
        a       -- Can't inline a this round, cos it appears twice
==>
        e1

Each of the ==> steps is a round of simplification.  We'd save a
whole round if we float first.  This can cascade.  Consider

        let f = g d
        in \x -> ...f...
==>
        let f = let d1 = ..d.. in \y -> e
        in \x -> ...f...
==>
        let d1 = ..d..
        in \x -> ...(\y ->e)...

Only in this second round can the \y be applied, and it
might do the same again.
-}

simplExpr :: SimplEnv -> CoreExpr -> SimplM CoreExpr
simplExpr !env (Type ty) -- See Note [Bangs in the Simplifier]
  = do { ty' <- simplType env ty  -- See Note [Avoiding space leaks in OutType]
       ; return (Type ty') }

simplExpr env expr
  = simplExprC env expr (mkBoringStop expr_out_ty)
  where
    expr_out_ty :: OutType
    expr_out_ty = substTy env (exprType expr)
    -- NB: Since 'expr' is term-valued, not (Type ty), this call
    --     to exprType will succeed.  exprType fails on (Type ty).

simplExprC :: SimplEnv
           -> InExpr     -- A term-valued expression, never (Type ty)
           -> SimplCont
           -> SimplM OutExpr
        -- Simplify an expression, given a continuation
simplExprC env expr cont
  = -- pprTrace "simplExprC" (ppr expr $$ ppr cont) $
    do  { (floats, expr') <- simplExprF env expr cont
        ; -- pprTrace "simplExprC ret" (ppr expr $$ ppr expr') $
          -- pprTrace "simplExprC ret3" (ppr (seInScope env')) $
          -- pprTrace "simplExprC ret4" (ppr (seLetFloats env')) $
          simplWrapFloats (seMode env) floats expr' (contResultType cont) }

--------------------------------------------------
simplExprF :: SimplEnv
           -> InExpr     -- A term-valued expression, never (Type ty)
           -> SimplCont
           -> SimplM (SimplFloats, OutExpr)

simplExprF !env e !cont -- See Note [Bangs in the Simplifier]
  = -- pprTrace "simplExprF" (vcat
    --  [ ppr e
    --  , text "cont =" <+> ppr cont
    --  , text "inscope =" <+> ppr (seInScope env)
    --  , text "tvsubst =" <+> ppr (seTvSubst env)
    --  , text "idsubst =" <+> ppr (seIdSubst env)
    --  , text "cvsubst =" <+> ppr (seCvSubst env)
    --  ]) $
    simplExprF1 env e cont

simplExprF1 :: HasDebugCallStack
            => SimplEnv -> InExpr -> SimplCont
            -> SimplM (SimplFloats, OutExpr)

simplExprF1 _ (Type ty) cont
  = pprPanic "simplExprF: type" (ppr ty <+> text"cont: " <+> ppr cont)
    -- simplExprF does only with term-valued expressions
    -- The (Type ty) case is handled separately by simplExpr
    -- and by the other callers of simplExprF

simplExprF1 env (Var v)        cont = {-#SCC "simplInId" #-} simplInId env v cont
simplExprF1 env (Lit lit)      cont = {-#SCC "rebuild" #-} rebuild env (Lit lit) cont
simplExprF1 env (Tick t expr)  cont = {-#SCC "simplTick" #-} simplTick env t expr cont
simplExprF1 env (Coercion co)  cont = {-#SCC "simplCoercionF" #-} simplCoercionF env co cont

simplExprF1 env (Cast body co) cont
  = do  { co1 <- simplCoercion env co
        ; simplExprF env body (pushCast env co1 cont) }

simplExprF1 env (App fun arg) cont
  = {-#SCC "simplExprF1-App" #-} case arg of
      Type ty -> do { -- The argument type will (almost) certainly be used
                      -- in the output program, so just force it now.
                      -- See Note [Avoiding space leaks in OutType]
                      arg' <- simplType env ty

                      -- But use substTy, not simplType, to avoid forcing
                      -- the hole type; it will likely not be needed.
                      -- See Note [The hole type in ApplyToTy]
                    ; let hole' = substTy env (exprType fun)

                    ; simplExprF env fun $
                      ApplyToTy { sc_arg_ty  = arg'
                                , sc_hole_ty = hole'
                                , sc_cont    = cont } }
      _       ->
          -- Crucially, sc_hole_ty is a /lazy/ binding.  It will
          -- be forced only if we need to run contHoleType.
          -- When these are forced, we might get quadratic behavior;
          -- this quadratic blowup could be avoided by drilling down
          -- to the function and getting its multiplicities all at once
          -- (instead of one-at-a-time). But in practice, we have not
          -- observed the quadratic behavior, so this extra entanglement
          -- seems not worthwhile.
        simplExprF env fun $
        ApplyToVal { sc_arg = ContEx env arg MRefl, sc_dup = NoDup
                   , sc_hole_ty = substTy env (exprType fun)
                   , sc_cont = cont }

simplExprF1 env expr@(Lam {}) cont
  = {-#SCC "simplExprF1-Lam" #-}
    simplLam env (zapLambdaBndrs expr n_args) cont
        -- zapLambdaBndrs: the issue here is under-saturated lambdas
        --   (\x1. \x2. e) arg1
        -- Here x1 might have "occurs-once" occ-info, because occ-info
        -- is computed assuming that a group of lambdas is applied
        -- all at once.  If there are too few args, we must zap the
        -- occ-info, UNLESS the remaining binders are one-shot
  where
    n_args = countArgs cont
        -- NB: countArgs counts all the args (incl type args)
        -- and likewise drop counts all binders (incl type lambdas)

simplExprF1 env (Case scrut bndr _ []) cont
  = -- An empty case diverges, so discard the continuation
    -- See (TC4) in Note [Trimming the continuation for bottoming functions]
    simplExprF env scrut (Select { sc_bndr = bndr, sc_alts = []
                                 , sc_env = UnSimplified env
                                 , sc_cont = contStop cont })

simplExprF1 env expr@(Case scrut bndr _ alts) cont
  | Just (inner, outer) <- splitContForNoCaseCase env cont
       -- See (COC-INV) in Note [sm_case_case: switching off case continuations]
  = do { (floats, expr') <- simplExprF env expr inner
       ; rebuildWithFloats env floats expr' outer }

  | otherwise
  = {-#SCC "simplExprF1-Case" #-}
    simplExprF env scrut (Select { sc_bndr = bndr, sc_alts = alts
                                 , sc_env = UnSimplified env, sc_cont = cont })

-- Let-expressions

-- Try to eiminate the let altogether
simplExprF1 env (Let (NonRec bndr rhs) body) cont
  | Type ty <- rhs    -- First deal with type lets (let a = Type ty in e)
  = {-#SCC "simplExprF1-NonRecLet-Type" #-}
    assert (isTyVar bndr) $
    do { ty' <- simplType env ty
       ; simplExprF (extendTvSubst env bndr ty') body cont }

  | Just env' <- preInlineLetUnconditionally env NotTopLevel bndr rhs env
    -- Because of the let-can-float invariant, it's ok to
    -- inline freely, or to drop the binding if it is dead.
  = do { simplTrace "SimplBindr:inline-uncond2" (ppr bndr) $
         tick (PreInlineUnconditionally bndr)
       ; simplExprF env' body cont }

simplExprF1 env expr@(Let {}) cont
  | Just (inner, outer) <- splitContForNoCaseCase env cont
       -- See (COC-INV) in Note [sm_case_case: switching off case continuations]
  = do { (floats, expr') <- simplExprF env expr inner
       ; rebuildWithFloats env floats expr' outer }

-- Now check for a join point.  It's better to do the preInlineUnconditionally
-- test first, because joinPointBinding_maybe has to eta-expand, so a trivial
-- binding like { j = j2 |> co } would first be eta-expanded and then inlined
-- Better to test preInlineUnconditionally first.
--
-- Must be after the seCaseCase stuff:  todo: explain why
--   Example GHC.Internal.Debug
simplExprF1 env (Let bind body) cont
  | Just bind' <- joinPointBind_maybe bind
  = simplJoinPointBind env bind' body cont

-- Non-recursive let
simplExprF1 env (Let (NonRec bndr rhs) body) cont
  = {-#SCC "simplNonRecE" #-}
    simplNonRecE env FromLet bndr (rhs, env) body cont

-- Recursive let
simplExprF1 env (Let (Rec pairs) body) cont
  = {-#SCC "simplRecE" #-}
    simplRecE env pairs body cont


splitContForNoCaseCase :: SimplEnv -> SimplCont
                       -> Maybe (SimplCont, SimplCont)
-- When seCaseCase is off, this function splits `cont` into (inner, outer),
-- where `inner` has only applications, and `outer` is non-trivial
splitContForNoCaseCase env cont
  | seCaseCase env = Nothing
  | otherwise      = splitContArgs cont

{- Note [Avoiding space leaks in OutType]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Since the simplifier is run for multiple iterations, we need to ensure
that any thunks in the output of one simplifier iteration are forced
by the evaluation of the next simplifier iteration. Otherwise we may
retain multiple copies of the Core program and leak a terrible amount
of memory (as in #13426).

The simplifier is naturally strict in the entire "Expr part" of the
input Core program, because any expression may contain binders, which
we must find in order to extend the SimplEnv accordingly. But types
do not contain binders and so it is tempting to write things like

    simplExpr env (Type ty) = return (Type (substTy env ty))   -- Bad!

This is Bad because the result includes a thunk (substTy env ty) which
retains a reference to the whole simplifier environment; and the next
simplifier iteration will not force this thunk either, because the
line above is not strict in ty.

So instead our strategy is for the simplifier to fully evaluate
OutTypes when it emits them into the output Core program, for example

    simplExpr env (Type ty) = do { ty' <- simplType env ty     -- Good
                                 ; return (Type ty') }

where the only difference from above is that simplType calls seqType
on the result of substTy.

However, SimplCont can also contain OutTypes and it's not necessarily
a good idea to force types on the way in to SimplCont, because they
may end up not being used and forcing them could be a lot of wasted
work. T5631 is a good example of this.

- For ApplyToTy's sc_arg_ty, we force the type on the way in because
  the type will almost certainly appear as a type argument in the
  output program.

- For the hole types in Stop and ApplyToTy, we force the type when we
  emit it into the output program, after obtaining it from
  contResultType. (The hole type in ApplyToTy is only directly used
  to form the result type in a new Stop continuation.)

- In particular, the type annotation on a Case is forced by returnCase in
  GHC.Core.Opt.Simplify.Utils, where the Case is finally built (via mkCase, or
  directly).  Its callers
  should not force it themselves: e.g. simplWrapFloats is given the type of the
  body, but needs it only if there is a case-float, and forcing it in other
  cases can do a lot of unnecessary work.
-}

---------------------------------
-- Simplify a join point, adding the context.
-- Context goes *inside* the lambdas. IOW, if the join point has arity n, we do:
--   \x1 .. xn -> e => \x1 .. xn -> E[e]
-- Note that we need the arity of the join point, since e may be a lambda
-- (though this is unlikely). See Note [Join points and case-of-case].
simplJoinRhs :: SimplEnv -> InId -> InExpr -> SimplCont
             -> SimplM OutExpr
simplJoinRhs env bndr expr cont
  | JoinPoint arity <- idJoinPointHood bndr
  =  do { let (join_bndrs, join_body) = collectNBinders arity expr
              mult = contHoleScaling cont
        ; (env', join_bndrs') <- simplLamBndrs env (map (scaleVarBy mult) join_bndrs)
        ; join_body' <- simplExprC env' join_body cont
        ; return $ mkLams join_bndrs' join_body' }

  | otherwise
  = pprPanic "simplJoinRhs" (ppr bndr)

---------------------------------
simplType :: SimplEnv -> InType -> SimplM OutType
        -- Kept monadic just so we can do the seqType
        -- See Note [Avoiding space leaks in OutType]
simplType env ty
  = -- pprTrace "simplType" (ppr ty $$ ppr (seTvSubst env)) $
    seqType new_ty `seq` return new_ty
  where
    new_ty = substTy env ty

---------------------------------
simplCoercionF :: SimplEnv -> InCoercion -> SimplCont
               -> SimplM (SimplFloats, OutExpr)
simplCoercionF env co cont
  = do { co' <- simplCoercion env co
       ; rebuild env (Coercion co') cont }

simplCoercion :: SimplEnv -> InCoercion -> SimplM OutCoercion
simplCoercion env co
  = seqCo opt_co `seq` return opt_co
  where
    -- See Note [Optimising coercions]
    -- NB: substCo has a short-cut when both type and coercion substs are empty
    opt_co | subst_only  = Coercion.substCo subst co
           | otherwise   = optCoercion opts subst co

    subst = getTCvSubst env
    opts  = seOptCoercionOpts env
    subst_only = isEmptyTvSubst subst || reSimplifying env

{- Note [Optimising coercions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Some programs have very big coercions and we'd like to avoid repeatedly
re-optimising them:

* If the type-substitution is empty (common when no further transformations
  are taking place) then there is generally no point in re-optimising.
  If there is a type substitution, however, Refls may appear.
  Example where this isEmptyTCvSubst test really helped: T5030.

  Actually, if this is a "freshly-made" coercion (one built in the previous
  iteration of the Simplifier, or a previous pass) then perhaps optimisations
  /could/ occur; but we check for reflexivity in `rebuild_go`, and that's the
  big win. Otherwise having a bigger-than necessary coercion is no so bad.

  And right at the start, we might have a big coercion coming out of the typechecker, and
  we should have a go at running the coercion optimiser on it, even if there is no type
  substitution. We rely on doing this in the simple optimiser.

* If (reSimplifying env) is True, we are in the body of an inlined function
  so we (conservatively) and we don't want to simplify again; doing so repeatedly
  risks non-linear behaviour.  See Note [Inline depth] in GHC.Core.Opt.Simplify.Env.

  But if the inlining did a type substitution maybe we should re-optimise?


-}

-----------------------------------
-- | Push a TickIt context outwards past applications and cases, as
-- long as this is a non-scoping tick, to let case and application
-- optimisations apply.

simplTick :: SimplEnv -> CoreTickish -> InExpr -> SimplCont
          -> SimplM (SimplFloats, OutExpr)
simplTick env tickish expr cont
  -- A scoped tick turns into a continuation, so that we can spot
  -- (scc t (\x . e)) in simplLam and eliminate the scc.  If we didn't do
  -- it this way, then it would take two passes of the simplifier to
  -- reduce ((scc t (\x . e)) e').
  -- NB, don't do this with counting ticks, because if the expr is
  -- bottom, then rebuildCall will discard the continuation.

--------------------------
--  | not (tickishHasNoScope tickish) && not (tickishCounts tickish)
--  = simplExprF env expr (TickIt tickish cont)
-- XXX: we cannot do this, because the simplifier assumes that
-- the context can be pushed into a case with a single branch. e.g.
--    scc<f>  case expensive of p -> e
-- becomes
--    case expensive of p -> scc<f> e
--
-- So I'm disabling this for now.  It just means we will do more
-- simplifier iterations that necessary in some cases.
--------------------------

  -- For soft-scoped ticks, we are allowed to float in new cost, so we simply
  -- push the continuation inside the tick.  This has the effect of moving the
  -- tick to the outside of a case or application context, allowing the normal
  -- 'case' and 'application' optimisations to fire.
  --
  -- We return the tick as a FloatTick, /outside/ the floats from `expr`.
  -- So all the code that was covered by the tick (including the floats,
  -- notably single-alternative case floats) remains covered, as soft scope
  -- requires; and yet `expr'` is exposed to the caller, e.g. for
  -- case-of-known-constructor in rebuildWithFloats.
  -- See Note [Using FloatBinds in SimplFloats]
  | tickishHasSoftScope tickish
  = do { (floats, expr') <- simplExprF env expr cont
       ; return (unitOL (FloatTick tickish) `addFloatBindsF` floats, expr') }

  -- Push tick inside if the context looks like this will allow us to
  -- do a case-of-case - see Note [case-of-scc-of-case]
  | Select {} <- cont, Just expr' <- push_tick_inside
  = simplExprF env expr' cont

  -- We don't want to move the tick, but we might still want to allow
  -- floats to pass through with appropriate wrapping (or not, see
  -- wrap_floats below)
  --- | not (tickishCounts tickish) || tickishCanSplit tickish
  -- = wrap_floats

  | otherwise
  = no_floating_past_tick

 where

  -- Try to push tick inside a case, see Note [case-of-scc-of-case].
  push_tick_inside =
    case expr0 of
      Case scrut bndr ty alts
             -> Just $ Case (tickScrut scrut) bndr ty (map tickAlt alts)
      _other -> Nothing
   where (ticks, expr0) = stripTicksTop movable (Tick tickish expr)
         movable t      = not (tickishCounts t) ||
                          tickishHasNoScope t ||
                          tickishCanSplit t
         tickScrut e    = foldr mkTick e ticks
         -- Alternatives get annotated with all ticks that scope in some way,
         -- but we don't want to count entries.
         tickAlt (Alt c bs e) = Alt c bs (foldr mkTick e ts_scope)
         ts_scope         = map mkNoCount $
                            filter (not . tickishHasNoScope) ticks

  no_floating_past_tick =
    do { let (inc,outc) = splitCont cont
       ; expr2 <- simplExprC env expr inc
       ; let tickish' = simplTickish env tickish
       ; rebuild env (mkTick tickish' expr2) outc
       }

-- Alternative version that wraps outgoing floats with the tick.  This
-- results in ticks being duplicated, as we don't make any attempt to
-- eliminate the tick if we re-inline the binding (because the tick
-- semantics allows unrestricted inlining of HNFs), so I'm not doing
-- this any more.  FloatOut will catch any real opportunities for
-- floating.
--
--  wrap_floats =
--    do { let (inc,outc) = splitCont cont
--       ; (env', expr') <- simplExprF (zapFloats env) expr inc
--       ; let tickish' = simplTickish env tickish
--       ; let wrap_float (b,rhs) = (zapIdDmdSig (setIdArity b 0),
--                                   mkTick (mkNoCount tickish') rhs)
--              -- when wrapping a float with mkTick, we better zap the Id's
--              -- strictness info and arity, because it might be wrong now.
--       ; let env'' = addFloats env (mapFloats env' wrap_float)
--       ; rebuild env'' expr' (TickIt tickish' outc)
--       }


  simplTickish env tickish
    | Breakpoint ext bid ids <- tickish
          = Breakpoint ext bid (mapMaybe (getDoneId . substId env) ids)
    | otherwise = tickish

  -- Push type application and coercion inside a tick
  splitCont :: SimplCont -> (SimplCont, SimplCont)
  splitCont cont@(ApplyToTy { sc_cont = tail }) = (cont { sc_cont = inc }, outc)
    where (inc,outc) = splitCont tail
  splitCont cont@(CastIt { sc_cont = tail }) = (cont { sc_cont = inc }, outc)
    where (inc,outc) = splitCont tail
  splitCont cont@(Select { sc_alts = [], sc_cont = tail })
    -- An empty case can go inside the tick; see (COC-EMPTY) in Note
    -- [sm_case_case: switching off case continuations].  Its continuation `tail` is a
    -- Stop (see the invariant on Select), so nothing else goes inside.
    = (cont { sc_cont = inc }, outc)
    where (inc,outc) = splitCont tail
  splitCont other = (mkBoringStop (contHoleType other), other)

  getDoneId (DoneId id)  = Just id
  getDoneId (DoneEx (Var id) _) = Just id
  getDoneId (DoneEx e _) = getIdFromTrivialExpr_maybe e -- Note [substTickish] in GHC.Core.Subst
  getDoneId other = pprPanic "getDoneId" (ppr other)

-- Note [case-of-scc-of-case]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- It's pretty important to be able to transform case-of-case when
-- there's an SCC in the way.  For example, the following comes up
-- in nofib/real/compress/Encode.hs:
--
--        case scctick<code_string.r1>
--             case $wcode_string_r13s wild_XC w1_s137 w2_s138 l_aje
--             of _ { (# ww1_s13f, ww2_s13g, ww3_s13h #) ->
--             (ww1_s13f, ww2_s13g, ww3_s13h)
--             }
--        of _ { (ww_s12Y, ww1_s12Z, ww2_s130) ->
--        tick<code_string.f1>
--        (ww_s12Y,
--         ww1_s12Z,
--         PTTrees.PT
--           @ GHC.Types.Char @ GHC.Types.Int wild2_Xj ww2_s130 r_ajf)
--        }
--
-- We really want this case-of-case to fire, because then the 3-tuple
-- will go away (indeed, the CPR optimisation is relying on this
-- happening).  But the scctick is in the way - we need to push it
-- inside to expose the case-of-case.  So we perform this
-- transformation on the inner case:
--
--   scctick c (case e of { p1 -> e1; ...; pn -> en })
--    ==>
--   case (scctick c e) of { p1 -> scc c e1; ...; pn -> scc c en }
--
-- So we've moved a constant amount of work out of the scc to expose
-- the case.  We only do this when the continuation is interesting: in
-- for now, it has to be another Case (maybe generalise this later).

{-
************************************************************************
*                                                                      *
\subsection{The main rebuilder}
*                                                                      *
************************************************************************
-}

rebuildWithFloats :: SimplEnv -> SimplFloats -> OutExpr -> SimplCont
                  -> SimplM (SimplFloats, OutExpr)
-- (rebuildWithFloats env floats expr cont) rebuilds (let floats in expr)
-- with continuation `cont`.  Used when seCaseCase is off, and by the
-- `Case` equation of simplOutExpr.
-- The only reason it differs from wrapFloats-then-rebuild is when
-- we can do case-of-known-constructor:
--     case (let <binds> in Just e) of Just x -> rhs
--     --> let <binds> in let x=e in rhs
-- See (COC3) in Note [sm_case_case: switching off case continuations]
rebuildWithFloats env floats expr cont
  | Select { sc_bndr = bndr, sc_alts = alts, sc_env = se, sc_cont = cont' } <- cont
  , isEmptyJoinFloats (sfJoins floats)
  , let env1 = zapSubstEnv env `setInScopeFromF` floats
  , Just do_it <- knownConCase_maybe (snd (mkAltEnv env1 se)) expr bndr alts cont'
  = do { (floats2, res) <- do_it
       ; return (floats `addFloats` floats2, res) }

  | otherwise
  = do { expr' <- simplWrapFloats (seMode env) floats expr (contHoleType cont)
       ; rebuild env expr' cont }

rebuild :: SimplEnv -> OutExpr -> SimplCont -> SimplM (SimplFloats, OutExpr)
rebuild env expr cont = rebuild_go (zapSubstEnv env) expr cont

rebuild_go :: HasDebugCallStack
           => SimplEnvIS -> OutExpr -> SimplCont -> SimplM (SimplFloats, OutExpr)
-- SimplEnvIS: at this point the substitution in the SimplEnv is irrelevant;
-- only the in-scope set matters, plus the flags.
rebuild_go env expr cont
  = assertPpr (checkSimplEnvIS env) (pprBadSimplEnvIS env) $
    case cont of
      Stop {}          -> return (emptyFloats env, expr)
      TickIt t cont    -> rebuild_go env (mkTick t expr) cont
      CastIt { sc_co = co, sc_opt = opt, sc_cont = cont }
        | isReflexiveCo co'  -- Worth trying this because casts can
                             -- get stacked up by simplCast
        -> rebuild_go env expr cont
        | otherwise
        -> rebuild_go env (mkCast expr co') cont
           -- NB: mkCast implements the (Coercion co |> g) optimisation
        where
          co' = optOutCoercion env co opt

      Select { sc_bndr = bndr, sc_alts = alts, sc_env = se, sc_cont = cont }
        -> rebuildCase (mkAltEnv env se) expr bndr alts cont

      StrictArg { sc_fun = fun, sc_cont = cont, sc_fun_ty = fun_ty }
        -> rebuildCall env (addValArgTo fun expr fun_ty) cont

      StrictBind { sc_bndr = b, sc_body = body, sc_env = se
                 , sc_cont = cont, sc_from = from_what }
        -> completeBindX body_env from_what b expr body cont
        where
          (_saf, body_env) = mkAltEnv env se
          -- In the Simplified case, it's always a OkDup, so we accept that
          -- `completeBindX` may re-simplify `body`

      ApplyToTy  { sc_arg_ty = ty, sc_cont = cont}
        -> rebuild_go env (App expr (Type ty)) cont

      ApplyToVal { sc_arg = arg, sc_cont = cont, sc_hole_ty = fun_ty }
        -> do { arg' <- simplArg env fun_ty arg
              ; rebuild_go env (App expr arg') cont }

completeBindX :: SimplEnv
              -> FromWhat
              -> InId -> OutExpr   -- Non-recursively bind this Id to this (simplified) expression
                                   -- (the let-can-float invariant may not be satisfied)
              -> InExpr            -- In this body
              -> SimplCont         -- Consumed by this continuation
              -> SimplM (SimplFloats, OutExpr)
completeBindX env from_what bndr rhs body cont
  | FromBeta arg_levity <- from_what
  , needsCaseBindingL arg_levity rhs -- Enforcing the let-can-float-invariant
  = do { (env1, bndr1)   <- simplNonRecBndr env bndr  -- Lambda binders don't have rules
                            -- See Note [Core binder IdInfo invariants] in GHC.Core
       ; (floats, expr') <- simplNonRecBody env1 from_what body cont
       -- Do not float floats past the Case binder below
       ; let res_ty = contResultType cont
       ; expr'' <- simplWrapFloats (seMode env) floats expr' res_ty
       ; case_expr <- returnCase rhs bndr1 res_ty [Alt DEFAULT [] expr'']
       ; return (emptyFloats env, case_expr) }

  | otherwise -- Make a let-binding
  = do  { (env1, bndr1) <- simplNonRecBndr env bndr
        ; (env2, bndr2) <- addBndrRules env1 bndr bndr1 (BC_Let NotTopLevel NonRecursive)

        ; (rhs_floats, rhs1)
              <- prepareBinding env NotTopLevel NonRecursive
                                bndr2 (idType bndr2) (emptyFloats env) rhs
              -- NB: it makes a surprisingly big difference (5% in compiler allocation
              -- in T9630) to pass 'env' rather than 'env1'.  It's fine to pass 'env',
              -- because this is completeBindX, so bndr is not in scope in the RHS.

        ; let env3 = env2 `setInScopeFromF` rhs_floats
        ; (bind_float, env4) <- completeBind (BC_Let NotTopLevel NonRecursive)
                                             (bndr,env) (bndr2, rhs1, env3)
              -- Must pass env1 to completeBind in case simplBinder had to clone,
              -- and extended the substitution with [bndr :-> new_bndr]

        -- Simplify the body
        ; (body_floats, body') <- simplNonRecBody env4 from_what body cont

        ; let all_floats = rhs_floats `addFloats` bind_float `addFloats` body_floats
        ; return ( all_floats, body' ) }


{- *********************************************************************
*                                                                      *
                Arguments
*                                                                      *
********************************************************************* -}

simplArg :: SimplEnvIS              -- ^ Used only for its InScopeSet
         -> OutType                 -- ^ Type of the function applied to this arg
         -> SimplClo                -- ^ The argument
         -> SimplM OutExpr
-- Simplify an argument in a boring context
-- c.f. the lazy-argument case of `rebuildCall`, which does the same,
--      but with a more informative Stop continuation
-- See Note [The argument of ApplyToVal] in GHC.Core.Opt.Simplify.Utils
simplArg _ _ (DoneEx arg _) = return arg  -- See Note [Avoid repeated simplification]
simplArg _ _ (DoneId v)     = return (Var v)
simplArg env fun_ty (ContEx arg_se arg mco)
  = simplExprC (arg_se `setInScopeFromE` env) arg $
    addCastMCo mco (mkBoringStop (funArgTy fun_ty))


{- *********************************************************************
*                                                                      *
                Lambdas
*                                                                      *
********************************************************************* -}

simplNonRecBody :: SimplEnv -> FromWhat
                -> InExpr -> SimplCont
                -> SimplM (SimplFloats, OutExpr)
simplNonRecBody env from_what body cont
  = case from_what of
      FromLet     -> simplExprF env body cont
      FromBeta {} -> simplLam   env body cont

simplLam :: SimplEnv -> InExpr -> SimplCont
         -> SimplM (SimplFloats, OutExpr)

simplLam env (Lam bndr body) cont = simpl_lam env bndr body cont
simplLam env expr            cont = simplExprF env expr cont

simpl_lam :: HasDebugCallStack
          => SimplEnv -> InBndr -> InExpr -> SimplCont
          -> SimplM (SimplFloats, OutExpr)

-- Type beta-reduction
simpl_lam env bndr body (ApplyToTy { sc_arg_ty = arg_ty, sc_cont = cont })
  = do { tick (BetaReduction bndr)
       ; simplLam (extendTvSubst env bndr arg_ty) body cont }

-- Value beta-reduction
-- This works for /coercion/ lambdas too
simpl_lam env bndr body (ApplyToVal { sc_arg = arg, sc_cont = cont
                                    , sc_hole_ty = fun_ty})
  | Just env' <- preInlineBetaUnconditionally env arg_levity bndr arg
  = simplTrace "SimplBindr:inline-uncond3"
         (ppr bndr <+> text ":=" <+> ppr arg) $
    do { tick (BetaReduction bndr)
       ; tick (PreInlineUnconditionally bndr)
       ; simplLam env' body cont }

  | otherwise
  = do { tick (BetaReduction bndr)
       ; let from_what = FromBeta arg_levity

       ; case arg of
           ContEx arg_env arg_expr MRefl
             -- Optimisation: when there is no wrapping coercion use simplNonRecE
             -- so that the clever floating out of let-bindings can take place
             -- in this round of the Simplifier
             -> simplNonRecE env from_what bndr (arg_expr, arg_env) body cont

           _ -> do { arg' <- simplArg env fun_ty arg
                   ; completeBindX env from_what bndr arg' body cont }
       }
  where
    arg_levity
      | isForAllTy fun_ty = assertPpr (isCoVar bndr) (ppr bndr) Unlifted
      | otherwise         = typeLevity (funArgTy fun_ty)
      -- Example:  (\(cv::a ~# b). blah) co
      -- The type of (\cv.blah) can be (forall cv. ty); see GHC.Core.Utils.mkLamType

      -- Using fun_ty: see Note [Dark corner with representation polymorphism]
      -- e.g  (\r \(a::TYPE r) \(x::a). blah) @LiftedRep @Int arg
      --      When we come to `x=arg` we must choose lazy/strict correctly
      --      It's wrong to err in either direction
      --      But fun_ty is an OutType, so is fully substituted


-- Discard a non-counting tick on a lambda.  This may change the
-- cost attribution slightly (moving the allocation of the
-- lambda elsewhere), but we don't care: optimisation changes
-- cost attribution all the time.
simpl_lam env bndr body (TickIt tickish cont)
  | not (tickishCounts tickish)
  = simpl_lam env bndr body cont

-- Not enough args, so there are real lambdas left to put in the result
simpl_lam env bndr body cont
  = do  { let (inner_bndrs, inner_body) = collectBinders body
        ; (env', bndrs') <- simplLamBndrs env (bndr:inner_bndrs)
        ; body'   <- simplExpr env' inner_body
        ; new_lam <- rebuildLam env' bndrs' body' cont
        ; rebuild env new_lam cont }
  -- Subtle point: rebuild with env, not env': the lambda binders are not in
  -- scope outside the lambda, and should not end up in the in-scope set of the
  -- floats we return.  Why not?  Because a too-large in-scope set can lead to
  -- gratuitous renaming, and a non-empty substitution makes `substTy` do real
  -- work.  This happens, for example, if the function has a stable unfolding
  -- that uses the same binders, and cost 9% in compile time in T14683.

-------------
simplLamBndr :: SimplEnv -> InBndr -> SimplM (SimplEnv, OutBndr)
-- Historically this had a special case for when a lambda-binder
-- could have a stable unfolding;
-- see Historical Note [Case binders and join points]
-- But now it is much simpler! We now only remove unfoldings.
-- See (CBI1) in Note [Core binder IdInfo invariants]
simplLamBndr env bndr = simplBinder env (zapIdUnfolding bndr)

simplLamBndrs :: SimplEnv -> [InBndr] -> SimplM (SimplEnv, [OutBndr])
simplLamBndrs env bndrs = mapAccumLM simplLamBndr env bndrs

------------------
simplNonRecE :: HasDebugCallStack
             => SimplEnv
             -> FromWhat
             -> InId               -- The binder, always an Id
                                   -- Never a join point
                                   -- The static env for its unfolding (if any) is the first parameter
             -> (InExpr, SimplEnv) -- Rhs of binding (or arg of lambda)
             -> InExpr             -- Body of the let/lambda
             -> SimplCont
             -> SimplM (SimplFloats, OutExpr)

-- simplNonRecE is used for
--  * from=FromLet:  a non-top-level non-recursive non-join-point let-expression
--  * from=FromBeta: a binding arising from a beta reduction
--
-- simplNonRecE env b (rhs, rhs_se) body k
--   = let env in
--     cont< let b = rhs_se(rhs) in body >
--
-- It deals with strict bindings, via the StrictBind continuation,
-- which may abort the whole process.
--
-- from_what=FromLet => the RHS satisfies the let-can-float invariant
-- Otherwise it may or may not satisfy it.

simplNonRecE env from_what bndr (rhs, rhs_se) body cont
  | assertPpr (isId bndr && not (isJoinId bndr)) (ppr bndr) True
  , Just rhs_cont <- useStrictBind env from_what bndr rhs body cont
  = -- Evaluate RHS strictly
    simplExprF (rhs_se `setInScopeFromE` env) rhs rhs_cont

  | otherwise  -- Evaluate RHS lazily
  = do { (env1, bndr1)    <- simplNonRecBndr env bndr
       ; (env2, bndr2)    <- addBndrRules env1 bndr bndr1 (BC_Let NotTopLevel NonRecursive)
       ; (floats1, env3)  <- simplLazyBind NotTopLevel NonRecursive
                                           (bndr,env) (bndr2,env2) (rhs,rhs_se)
       ; (floats2, expr') <- simplNonRecBody env3 from_what body cont
       ; return (floats1 `addFloats` floats2, expr') }

------------------
simplRecE :: SimplEnv
          -> [(InId, InExpr)]
          -> InExpr
          -> SimplCont
          -> SimplM (SimplFloats, OutExpr)

-- simplRecE is used for
--  * non-top-level recursive lets in expressions
-- Precondition: not a join-point binding
simplRecE env pairs body cont
  = do  { let bndrs = map fst pairs
        ; massert (all (not . isJoinId) bndrs)
        ; env1 <- simplRecBndrs env bndrs
                -- NB: bndrs' don't have unfoldings or rules
                -- We add them as we go down
        ; (floats1, env2)  <- simplRecBind env1 (BC_Let NotTopLevel Recursive) pairs
        ; (floats2, expr') <- simplExprF env2 body cont
        ; return (floats1 `addFloats` floats2, expr') }


useStrictBind :: SimplEnv -> FromWhat -> InId -> InExpr
              -> InExpr -> SimplCont -> Maybe SimplCont
-- Can we evaluate the RHS of this let-binding strictly?
-- If so, return (Just rhs_cont), where `rhs_cont` is the continuation in
-- which to simplify the RHS.  It is usually a StrictBind continuation.
-- See (SB3) in Note [StrictBind]
useStrictBind env from_what bndr rhs body cont
  -- If we are coming from a beta-reduction (FromBeta) we must
  -- establish the let-can-float invariant, so we must go via StrictBind
  -- If not, the invariant holds already, and it's optional.
  | FromBeta Unlifted <- from_what
  = Just strict_bind

  -- Not if the demand is non-strict
  | not (isStrUsedDmd dmd_info)
  = Nothing

  -- Not if the RHS is ok-for-spec; no benefit. In particular if the RHS is a
  -- value lambda, we return Nothing: only thunks use StrictBind
  | exprOkForSpeculation rhs
  = Nothing

  -- If the binder is bottom, discard the body altogether
  -- See (SB6) in Note [StrictBind]
  | isDeadEndAppSig (dmdSigInfo info) 0
  = Just (mkEmptyCaseCont (substTy env (idType bndr)) cont)

  -- Not if case-of-case is off
  -- See (SB1) in Note [StrictBind]
  | not (seCaseCase env)
  = Nothing

  | FromBeta Lifted <- from_what
  = Just strict_bind

  -- Not for things with RULES or INLINE or NOINLINE
  -- See (SB3) in Note [StrictBind]
  | hasRulesOrInline info
  = Nothing

  | otherwise
  = Just strict_bind

  where
    strict_bind = StrictBind { sc_bndr = bndr, sc_body = body, sc_from = from_what
                             , sc_env = UnSimplified env, sc_cont = cont }
    info     = idInfo bndr
    dmd_info = demandInfo info

{- Note [Dark corner with representation polymorphism]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In `simplNonRecE`, the call to `needsCaseBinding` or to `isStrictId` will fail
if the binder does not have a fixed runtime representation, e.g. if it is of kind (TYPE r).
So we are careful to call `isStrictId` on the OutId, not the InId, in case we have
     ((\(r::RuntimeRep) \(x::TYPE r). blah) Lifted arg)
That will lead to `simplNonRecE env (x::TYPE r) arg`, and we can't tell
if x is lifted or unlifted from that.

We only get such redexes from the compulsory inlining of a wired-in,
representation-polymorphic function like `rightSection` (see
GHC.Types.Id.Make).  Mind you, SimpleOpt should probably have inlined
such compulsory inlinings already, but belt and braces does no harm.

Plus, it turns out that GHC.Driver.Main.hscCompileCoreExpr calls the
Simplifier without first calling SimpleOpt, so anything involving
GHCi or TH and operator sections will fall over if we don't take
care here.

************************************************************************
*                                                                      *
                     Join points
*                                                                      *
********************************************************************* -}

{- Note [Rules and unfolding for join points]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose we have

   simplExpr (join j x = rhs                         ) cont
             (      {- RULE j (p:ps) = blah -}       )
             (      {- StableUnfolding j = blah -}   )
             (in blah                                )

Then we will push 'cont' into the rhs of 'j'.  But we should *also* push
'cont' into the RHS of
  * Any RULEs for j, e.g. generated by SpecConstr
  * Any stable unfolding for j, e.g. the result of an INLINE pragma

Simplifying rules and stable-unfoldings happens a bit after
simplifying the right-hand side, so we remember whether or not it
is a join point, and what 'cont' is, in a value of type MaybeJoinCont

#13900 was caused by forgetting to push 'cont' into the RHS
of a SpecConstr-generated RULE for a join point.
-}

simplJoinPointBind :: SimplEnv -> InBind
                     -> InExpr -> SimplCont
                     -> SimplM (SimplFloats, OutExpr)
simplJoinPointBind env (NonRec bndr rhs) body cont
   = assert (isJoinId bndr ) $
     wrapJoinCont env cont $ \ env cont ->
     do { -- We push join_cont into the join RHS and the body;
          -- and wrap wrap_cont around the whole thing
        ; let mult   = contHoleScaling cont
              res_ty = contResultType cont
        ; (env1, bndr1)    <- simplNonRecJoinBndr env bndr mult res_ty
        ; (env2, bndr2)    <- addBndrRules env1 bndr bndr1 (BC_Join NonRecursive cont)
        ; (floats1, env3)  <- simplJoinBind NonRecursive cont (bndr,env) (bndr2,env2) (rhs,env)
        ; (floats2, body') <- simplExprF env3 body cont
        ; return (floats1 `addFloats` floats2, body') }

simplJoinPointBind env (Rec pairs) body cont
  = wrapJoinCont env cont $ \ env cont ->
    do { let bndrs  = map fst pairs
             mult   = contHoleScaling cont
             res_ty = contResultType cont
       ; env1 <- simplRecJoinBndrs env bndrs mult res_ty
               -- NB: bndrs' don't have unfoldings or rules
               -- We add them as we go down
       ; (floats1, env2)  <- simplRecBind env1 (BC_Join Recursive cont) pairs
       ; (floats2, body') <- simplExprF env2 body cont
       ; return (floats1 `addFloats` floats2, body') }

--------------------
wrapJoinCont :: SimplEnv -> SimplCont
             -> (SimplEnv -> SimplCont -> SimplM (SimplFloats, OutExpr))
             -> SimplM (SimplFloats, OutExpr)
-- Deal with making the continuation duplicable if necessary,
-- and with the no-case-of-case situation.
wrapJoinCont env cont thing_inside
  | contIsStop cont        -- Fast path: no need for fancy footwork
  = thing_inside env cont

  | otherwise
    -- Normal case; see Note [Join points and case-of-case]
    -- Case-of-case should be /on/ here, else we should not
    -- be in wrapJoinCont in the first place
  = do { (floats1, cont')  <- mkDupableCont env cont
       ; (floats2, result) <- thing_inside (env `setInScopeFromF` floats1) cont'
       ; return (floats1 `addFloats` floats2, result) }

--------------------
trimJoinCont :: Id         -- Used only in error message
             -> JoinPointHood
             -> SimplCont -> SimplCont
-- Drop outer context from join point invocation (jump)
-- See Note [Join points and case-of-case]

trimJoinCont _ NotJoinPoint cont
  = cont -- Not a jump
trimJoinCont var (JoinPoint arity) cont
  = trim arity cont
  where
    trim 0 cont@(Stop {})
      = cont
    trim 0 cont
      = mkBoringStop (contResultType cont)
    trim n cont@(ApplyToVal { sc_cont = k })
      = cont { sc_cont = trim (n-1) k }
    trim n cont@(ApplyToTy { sc_cont = k })
      = cont { sc_cont = trim (n-1) k } -- join arity counts types!
    trim _ cont
      = pprPanic "completeCall" $ ppr var $$ ppr cont


{- Note [sm_case_case: switching off case continuations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Normally when we come across a `case` expression, we just push a `Select`
continuation onto the continuation, roughly like this.
   simplExprF (Case scrut alts) cont
     = simplExprF scrut (Select alts cont)

There are two reasons that we might NOT want to do this

1. Loss of full laziness.  The case-of-case transformation can hide
   opportunities for let-floating (aka full laziness). For example
       rec { f = \y. case (expensive x) of (a,b) -> blah }
   We might hope to float the (expensive x) out of the \y-loop.
   But if we inline `expensive` we might get
      \y. case (case x of I# x' -> body) of (a,b) -> blah
   Now if we do case-of-case we get
       \y. case x if I# x2 ->
           case body of (a,b) -> blah

   Sadly, at this point `body` mentions `x2`, so we can't float it out of the \y-loop.

2. Pushing a `case` inside a `let` can prevent a join point from being
   discovered (#27737).  For example
      case (letrec j x y = ... in id (j p q)) of blah
   Here `j` is not /yet/ a join point, because it is not tail called, but it
   well become one after we inline `id`.  But if we push that `case` inwards
   at the same time as inlinine `id` we'll get
      letrec j x y = ... in case (j p q) of blah
   and now `j` /still/ isn't a join point, and will never become one.  This
   matters in practice: #27737

Solution in both cases: in the "gentle" simplification phase that precedes the
first float-out transformation, never push a `Select` continuation.  So we
do not push the `case` inwards.  This behaiour is controlled by the `sm_case_case`
field of `SimplMode`, interrogated via `seCaseCase`.

Some specifics, for when `sm_case_case` is False:

(COC-INV) When `sm_case_case` is False we obey the following invariant:
             The SimplCont never contains
                - Select (except an empty-case Select; see (COC-EMPTY))
                - StrictBind
                - StrictArg
    This is achieved by testing `seCaseCase` just before pushing any of
    those three constructors. Why StrictBind and StrictArg?  Because
    they mess with evaluation order in the same way that Select does.

(COC1) The (COC-INV) also solves #25055, where we pushed a `case` inside `runRW`:
           case (runRW# (\s. body)) of (a,b) -> blah
         --->
           runRW# (\s. case body of (a,b) -> blah)
  Again, we don't want to this when `sm_case_case` is False, but that falls
  out as a simple consequence of (COC-INV)

(COC2) Supose `sm_case_case` is False, and we are simplifying

    case (join j x = <j-rhs> in
          case y of
             A -> j 1
             B -> j 2
             C -> e) of <outer-alts>

  Usually, we'd push the outer continuation (case . of <outer-alts>) into
  both the RHS and the body of the join point j.  But since we aren't doing
  case-of-case we could end up with this totally bogus result

      join x = case <j-rhs> of <outer-alts> in
      case (case y of
               A -> j 1
               B -> j 2
               C -> e) of <outer-alts>

   Again, (COC-INV) neatly avoid this bogosity: we never push a Select
   onto the continuation.  This is much nicer than switching off case-of-case
   specifically (which we used to do).

(COC-EMPTY) There is one exception to (COC-INV): the SimplCont may contain an
  /empty-case/ continuation (Select { sc_alts = [] }), even when `sm_case_case`
  is False.  Its `sc_cont` is always a Stop (see the invariant on Select).
  `splitContArgs` treats it just like a Stop, and so it is pushed inwards,
  along with any cast or application in front of it.  Nothing is lost thereby:
  an empty case does no work.

  Why is this important?  Consider
           case (case e of alts) of {}
  If we don't push the outer case inwards we end up with (case (...) of {}),
  and it's harder for Lint to see that the empty alternatives are OK; see
  (NAL3) in Note [No alternatives lint check] in GHC.Core.Lint, and test T22439a.

  The empty case may be under a cast:
           case ((case e of alts) |> co) of {}
  and we push the cast and the empty case into `alts`.  See test T22439h.

  We push an empty case into the body of a join point, and into its right-hand
  side, for the same reason; see `wrapJoinCont`.  An empty case is always
  dupable (see `contIsDupable`), even if its StaticEnv is UnSimplified: it
  has no alternatives to duplicate, and its continuation is a Stop.

  Likewise the runRW# rule in `simplOutId` (see (COC1)) pushes an empty case
  into the argument of runRW#, giving
           runRW# (\s. case e s of {})
  rather than (case runRW# (\s. e s) of {}).  The latter is harder for Lint,
  because `exprIsDeadEnd` does not look inside the lambda.  Test: T22439l.

  Likewise `simplTick` pushes an empty case inside a scoped tick, such as an
  SCC: see `splitCont` in `simplTick`.  Otherwise, if the ticked expression
  is not syntactically a case, we would get
           case (scc<c> (let x = e in case y of alts)) of {}
  which, again, it is hard for Lint to see is OK.  It is fine to put an empty
  case inside an SCC: it has no code, so no costs get attributed to the wrong
  cost centre.  And it is cheap, because the continuation of an empty case is
  always a Stop (see the invariant on Select).  Test: T22439e, in profiling ways.

  Where do empty-case continuations come from?  From an empty case in the
  input (see (TC4) in Note [Trimming the continuation for bottoming functions]),
  and from `mkEmptyCaseCont` (used by `mkBottomCont` and `useStrictBind`).

Note [Join points and case-of-case]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When we perform the case-of-case transform (or otherwise push continuations
inward), we want to treat join points specially. Since they're always
tail-called and we want to maintain this invariant, we can do this (for any
evaluation context E):

  K[join j = e
    in case ... of
         A -> jump j 1
         B -> jump j 2
         C -> f 3]

    -->

  join j = K[e]
  in case ... of
       A -> jump j 1
       B -> jump j 2
       C -> K[f 3]

As is evident from the example, there are two components to this behavior:

  (wrapJoinCont) When entering the RHS of a join point, copy the context inside.
  (trimJoinCont) When a join point is invoked, discard the outer context.

We need to be very careful here to remain consistent---neither part is
optional!

We need to make the continuation K duplicable (since we are duplicating it)
with mkDupableCont.



************************************************************************
*                                                                      *
                     Variables
*                                                                      *
************************************************************************

Note [zapSubstEnv]
~~~~~~~~~~~~~~~~~~
When simplifying something that has already been simplified, be sure to
zap the SubstEnv.  This is VITAL.  Consider
     let x = e in
     let y = \z -> ...x... in
     \ x -> ...y...

We'll clone the inner \x, adding x->x' in the id_subst Then when we
inline y, we must *not* replace x by x' in the inlined copy!!

Note [Simplifying data constructor applications]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For applications of a data constructor worker, much of the work done for
an ordinary function application is a waste of effort:
* Workers are global, so there is no need to look in the substitution
* They never inline, obviously
* They have no rewrite rules
* We know their argument strictness without looking at their type
So `simplInId` takes a short cut:

(SDC1) If the constructor is completely lazy (`dataConRepIsLazy`: all
  arguments are lifted and none has a bang), there is nothing for
  `rebuildCall` to do, so we zoom straight to `rebuild`, which just
  rebuilds the call in a very straightforward way.

  This is not just a nicety: `rebuildCall` costs noticeably more per
  argument than `rebuild` (ArgInfo, ArgSpecs, argInfoExpr, closures), and
  some programs have a /lot/ of data constructors (compiler/perf/T9961 is
  an example).  Sending lazy constructors through `rebuildCall` made T9961
  allocate about 3% more, even with the specialised SimpleArgInfo of (SDC2).

(SDC2) Otherwise we go straight to `rebuildCall`, skipping `simplOutId`,
  with a `SimpleArgInfo` built by `dataConArgInfo`.  `SimpleArgInfo` is a
  specialised form of `ArgInfo`, with far fewer fields: a worker has no
  rules, no unfolding discounts, never diverges, and its argument strictness
  is given by `dataConRepArgCbvInfos`.  `rebuildCall` has a separate, much
  simpler, equation for it.

  We want `rebuildCall`, rather than `rebuild`, for its StrictArg treatment
  of arguments that are evaluated: strict fields (see Note [Strict fields
  in Core]), and unlifted arguments (#28169).  E.g. we want
      K (case x of (a,b) -> a)    -->   case x of (a,b) -> K a
      I# (case x of (a,b) -> a#)  -->   case x of (a,b) -> I# a#
  See Note [ArgCbvInfo] in GHC.Core.DataCon.

(SDC3) An /unsaturated/ worker application is a partial application, and
  hence a value: it does not evaluate its arguments, not even the strict
  ones.  E.g. with  data T = MkT !Int Int
      MkT (case x of (a,b) -> a)    -/->   case x of (a,b) -> MkT a
  because the latter is bottom if x is, whereas the former is not.  So
  `dataConArgInfo` ignores the bangs if the call is unsaturated, just as
  `mkArgInfo` ignores the demand signature of an ordinary function.  But an
  argument of /unlifted/ type is evaluated even by an unsaturated call, so
  that still gets the StrictArg treatment.
  See Note [Strict arguments in ArgInfo] in GHC.Core.Opt.Simplify.Utils.

Note [Data constructor wrappers are treated as lazy]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A data constructor wrapper is not inlined until FinalPhase; see
Note [Activation for data constructor wrappers] in GHC.Types.Id.Make.
Until then, how should we treat a call like this?
    $WS (case x of { A -> e1; B -> e2 })
where   data T = S !Int | ...    and the wrapper $WS is
    $WS = \(a::Int). case a of I# b -> S b
The wrapper is strict in its argument, so we could give it the StrictArg
treatment, and push the call into the branches of the case.  But both ways
of doing that work badly (see Note [Duplicating StrictArg]):

* Plan A duplicates the call, giving
      case x of { A -> $WS e1; B -> $WS e2 }
  That is exactly what we are trying not to do: see Note [Duplicating join
  points] and #28229.

* Plan B makes a join point
      join $j (a::Int) = $WS a in case x of { A -> $j e1; B -> $j e2 }
  But now we pass a /boxed/ Int to $j.  Moreover ($WS a) is not a constructor
  application once the wrapper is inlined, so $j gets inlined after all, and
  we are back with Plan A.

So instead `dataConWrapArgInfo` treats /all/ the arguments of a wrapper as lazy,
even the banged and unlifted ones (DCW1). The call is left untouched until the
wrapper is inlined, in FinalPhase.  That gives
    case (case x of { A -> e1; B -> e2 }) of I# b -> S b
and now case-of-case, on the /worker/ S, gives
    join $j (b::Int#) = S b in case x of { A -> ...$j b1...; B -> ...$j b2... }
Now the join point takes an unboxed argument, and its RHS is a constructor
application, which we keep until worker/wrapper has run; see (DJ2)(c) and (DJ3)
in Note [Duplicating join points].  Test: T28229a.

Nothing is lost by waiting: FinalPhase precedes demand analysis and
worker/wrapper; and `exprIsConApp_maybe` sees through an un-inlined wrapper,
so case-of-known-constructor is not delayed.

Wrinkle

(DCW1) We even treat the /unlifted/ arguments of a wrapper as lazy, although
  they are certainly evaluated before the call.  "Lazy" here just means that
  we simplify the argument where it is, with no StrictArg continuation; and
  that is always sound.  Giving it a StrictArg would lead to a join point
  whose RHS is a wrapper application, with the same problems as Plan B above.

(DCW2) So, as documented in this Note, the Simplifier deliberately ignores the
  wrapper's demand signature.  And so does the demand analyser!  See
  Note [DmdAnal for DataCon wrappers] in GHC.Core.Opt.DmdAnal.  So maybe nothing
  really needs the wrappers to have a demand signature at all.  For now, however,
  they still do, perhaps never really looked at.

Note [Bare variables]
~~~~~~~~~~~~~~~~~~~~~
A very common case is an occurrence of a variable `x`, with no arguments;
for example any lambda-bound or case-bound variable.  If `simplOutId` finds
that no rule fires and `x` does not inline, there is usually nothing for
`rebuildCall` to do: there are no arguments to simplify.  So we take a
short cut straight to `rebuild`, and avoid building an ArgInfo.

We must take the long way round, via `rebuildCall`, if
  * `x` has rewrite rules, because `rebuildCall` tries the rules again:
    Plan (AFTER) in Note [When to apply rewrite rules].
  * `x` is a bottoming thunk, because `rebuildCall` trims the continuation:
    see Note [Trimming the continuation for bottoming functions].

A variable applied to arguments always goes via `rebuildCall` with a general
`ArgInfo`, even if it has no rules, no unfolding, and a vanilla demand
signature (e.g. a lambda-bound function).  We could use a `SimpleArgInfo` for
such a call, as we do for a data constructor worker; but a `SimpleArgInfo`
always uses Plan B in Note [Duplicating StrictArg], which loses the benefits
of Plan A (e.g. call-pattern specialisation, #3116) for a recursive function
called in its own right-hand side, where it has no unfolding.
-}

simplInId :: SimplEnv -> InId -> SimplCont -> SimplM (SimplFloats, OutExpr)
simplInId env var cont
  | Just dc <- isDataConWorkId_maybe var  -- See Note [Simplifying data constructor applications]
  = if dataConRepIsLazy dc
    then rebuild env (Var var) cont                                   -- (SDC1)
    else rebuildCall (zapSubstEnv env) (dataConArgInfo dc cont) cont  -- (SDC2)

  | otherwise
  = assertPpr (not (isCoVar var)) (ppr var) $
    case substId env var of
      ContEx se e mco
        -> simplExprF (se `setInScopeFromE` env) e (pushCastMCo env mco cont)
        -- Don't trimJoinCont; haven't already simplified e,
        -- so the cont is not embodied in e

      DoneId out_id
        -> simplOutId zapped_env out_id cont'
        where
          cont' = trimJoinCont out_id (idJoinPointHood out_id) cont

      DoneEx e mb_join
        -> simplOutExpr zapped_env e cont'
        where
          cont' = trimJoinCont var mb_join cont
  where
    zapped_env =  zapSubstEnv env  -- See Note [zapSubstEnv]


---------------------------------------------------------
simplOutExpr :: HasDebugCallStack
             => SimplEnvIS -> OutExpr -> SimplCont -> SimplM (SimplFloats, OutExpr)
-- A teeny-tiny simplifier for an OutExpr, which parsimonously avoids re-simplifying
-- the entire things all over again
-- See Note [Re-simplifying an OutExpr]
simplOutExpr env expr cont
  | assertPpr (checkSimplEnvIS env) (pprBadSimplEnvIS env) $
    contIsStop cont
  = rebuild_go env expr cont

simplOutExpr env expr@(Var v) cont
  | isDataConWorkId v = rebuild_go env expr cont  -- See (RSO2)
  | otherwise         = simplOutId env v cont

simplOutExpr env (App fun (Type ty)) cont  -- See (RSO1)
  = simplOutExpr env fun (ApplyToTy { sc_arg_ty = ty
                                    , sc_hole_ty = exprType fun, sc_cont = cont })

simplOutExpr env (App fun arg) cont  -- See (RSO1)
  = simplOutExpr env fun (ApplyToVal { sc_arg = DoneEx arg NotJoinPoint
                                     , sc_dup = NoDup
                                     , sc_hole_ty = exprType fun, sc_cont = cont })

simplOutExpr env (Cast e co) cont -- See (RSO1)
  = simplOutExpr env e (pushCast env co cont)

simplOutExpr env expr@(Lam {}) cont  -- See (RSO3)
  | hasImmediateArg cont = reSimplifyOutExpr env expr cont  -- Beta-reduce
  | otherwise            = rebuild_go env expr cont         -- No arg, just rebuild

simplOutExpr env expr@(Case {}) cont  -- See (RSO4)
  -- Push the leading arguments of `cont` (if any) into the alternatives now,
  -- rather than leaving a ((case ...) arg) redex for the next iteration.
  -- But push only the arguments, never the rest of the continuation:
  -- see (RSO4) in Note [Re-simplifying an OutExpr]
  | not (hasArgs cont)   -- hasArgs, not hasImmediateArg: a cast that pushCast
                         -- could not push through the arguments may precede them
  = rebuild_go env expr cont

  | otherwise  -- Some arguments: push them inwards
  = do { (floats, expr') <- reSimplifyOutExpr env expr inner
       ; case mb_outer of
           Nothing    -> return (floats, expr')
           Just outer -> rebuildWithFloats env floats expr' outer }
  where
    (inner, mb_outer)
       = case splitContArgs cont of
           Nothing             -> (cont,  Nothing)  -- `cont` is all arguments
           Just (inner, outer) -> (inner, Just outer)

simplOutExpr env expr@(Let {}) cont
  = -- For now just give up, but we could probably do better
    rebuild_go env expr cont

simplOutExpr env expr@(Tick {}) cont
  = rebuild_go env expr cont
simplOutExpr env expr@(Coercion {}) cont
  = rebuild_go env expr cont
simplOutExpr env expr@(Lit {}) cont
  = rebuild_go env expr cont

simplOutExpr _env expr@(Type {}) cont
  = pprPanic "simplOutExpr:Type" (ppr expr $$ ppr cont)

---------------------------------------
reSimplifyOutExpr :: SimplEnvIS -> OutExpr -> SimplCont -> SimplM (SimplFloats, OutExpr)
-- See (RSO3) Note [Re-simplifying an OutExpr]
reSimplifyOutExpr env expr cont
  = simplExprF env (occurAnalyseExpr expr) cont

{- Note [Re-simplifying an OutExpr]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
simplOutExpr is given an already-simplified expression `expr` (an OutExpr,
typically from a `DoneEx` in the substitution) and a continuation `cont`.
* If `expr` is headed by a function, we may want to inline it
* If `expr` is a lambda and `cont` has arguments, we want to beta-reduce
* If `expr` is a `case` and `cont` has arguments, we want to push the
  arguments of `cont` into the alternatives.
Otherwise the next Simplifier iteration would have to do
these things, and extra iterations are expensive (T13056).

We could simply do this:
   simplOutExpr env expr k = simplExprF env expr k
We have zapped the substitution, and it's sound to re-simplify. And that
is indeed what `reSimplifyOutExpr` does.  But:

(RSO1) If `expr` is (fun arg), then `arg` is already simplified, so it'll
  save work to push it as a /simplified/ ApplyToVal.  So it makes sense
  to work down an application chain (including getting past type args
  and casts) to find those value applications.

(RSO2) If we find that the function at the head is a data constructor
  the whole exercise was really in vain, so we can short-cut to `rebuild`
  rather than go via `rebuildCall`.

(RSO3) If we do find (\x.e) arg, we should re-occurrence-analyse (\x.e),
  because its occurrence info may be stale: the Simplifier may have duplicated
  occurrences of binders inside `expr` (by case-of-case, say) without updating
  the binders' OccInfo.  Compare Note [Occurrence-analyse after rule firing].

(RSO4) For a `case`, we do roughly this:
            simplOutExpr (case e of alts) cont
              = reSimplifyOutExpr (case e of alts) cont
  But we can easily get a terrible blow-up this way. Suppose we have
      f1 = case f0 of {alts1}; f2 = case f1 of {alts2}; f3 = case f2 of {alts3}
  where each `fi` is bound by `knownCon` (so its RHS is already an OutExpr
  and preInlineUnconditionally never sees it), occurs once, and so becomes a
  `DoneEx` via postInlineUnconditionally.  When we inline `f1` into `f2` we'll
  see    simplOutExpr (case f0 of {alts1}) (Select {alts2})
  If we push that Select into alts1 we'll get N^2 cases.  Now that becomes `f2`,
  which we inline into `f3` so we get N^3 cases.  Something like this
  really happens in T15630.

  The easiest way to stop this is only to push arguments inwards in the
  Case equation for `simplOutExpr`, by splitting the continuation using
  `splitContArgs`.

  We only do this continuation-splitting when we hit a `case`. Consider
     m1 = \x. blah
     mw = m1 |> co    -- Inlined via postInlineUnconditionally DoneEx
     h  = \y. case mw |> (sym co) y of { ... }
  This should really behave just like
     h = \y. case m1 y of { ... }
  and probably inline m1. When we inline the DoneEx on mw (having pushed
  and cancelled the (sym co) we'll get
   simplOutExpr (Var m1) (ApplyTo y (Select ...))
  Now to inline the `m1` we /need to see the Select/, else the context looks
  totally boring.  Moreover, if `m1` happens to return a constructor, we'd
  like to do `knownCon` on it.  T18304, T18282, T20261 are examples.
-}

---------------------------------------------------------
simplOutId :: SimplEnvIS -> OutId -> SimplCont -> SimplM (SimplFloats, OutExpr)

---------- The runRW# rule ------
-- See Note [Simplification of runRW#] in GHC.CoreToSTG.Prep.
--
-- runRW# :: forall (r :: RuntimeRep) (o :: TYPE r). (State# RealWorld -> o) -> o
-- K[ runRW# @rr @hole_ty arg ]   -->   runRW @rr' @ty' (\s. K[ arg s ])
simplOutId env fun cont
  | fun `hasKey` runRWKey
  , ApplyToTy  { sc_cont = cont1 } <- cont
  , ApplyToTy  { sc_cont = cont2 } <- cont1
  , ApplyToVal { sc_cont = cont3, sc_arg = arg_clo, sc_hole_ty = fun_ty } <- cont2
  = case splitContForNoCaseCase env cont3 of
      Nothing -> do { e' <- simplRunRW env fun arg_clo fun_ty cont3
                    ; return (emptyFloats env, e') }
      Just (ink,outk) -> do { e' <- simplRunRW env fun arg_clo fun_ty ink
                            ; rebuild env e' outk }

-- Normal case for (f e1 .. en)
simplOutId env fun cont
  = -- Try rewrite rules: Plan (BEFORE) in Note [When to apply rewrite rules]
    do { rule_base <- getSimplRules
       ; let rules_for_me = getRules rule_base fun
             out_args     = contOutArgs env cont :: [OutExpr]
       ; mb_match <- if not (null rules_for_me) &&
                        (isClassOpId fun || activeUnfolding (seMode env) fun)
                     then tryRules env rules_for_me fun out_args
                     else return Nothing
       ; case mb_match of {
             Just (RM { rm_rule = rule, rm_rhs = rhs
                      , rm_args = rhs_args, rm_floats = float_bs })
                  -> simplExprF env rhs' $
                     dropContArgs (ruleArity rule) cont
                  where
                    rhs' = GHC.Core.Make.wrapFloats float_bs $
                           mkApps rhs rhs_args
           ; Nothing ->

    -- Try inlining
    do { logger <- getLogger
       ; mb_inline <- tryInlining env logger fun cont
       ; case mb_inline of{
            Just expr -> do { checkedTick (UnfoldingDone fun)
                            ; simplExprF env expr cont } ;
            Nothing ->

    -- Neither worked, so just rebuild
    if    not (hasArgs cont)                   -- No arguments
       && null rules_for_me                    -- No rules to try AFTER
       && not (isDeadEndSig (idDmdSig fun))    -- No continuation to trim
    then rebuild env (Var fun) cont            -- See Note [Bare variables]
    else rebuildCall env (mkArgInfo env fun rules_for_me cont) cont
    } } } }

simplRunRW :: SimplEnv
           -> OutId        -- runRW#
           -> SimplClo     -- Main value argument `e` of runRW#
           -> OutType      -- Type of (runRW# @k @ty), always t1->t2
           -> SimplCont    -- Continuation to push into body of `e`
           -> SimplM OutExpr
simplRunRW env fun arg_clo fun_ty cont
  -- Do this even if (contIsStop cont), or if seCaseCase is off.
  -- See Note [No eta-expansion in runRW#]
  = do { let (arg_env, arg, arg_mco)
                = case arg_clo of
                    ContEx se e mco -> (se `setInScopeFromE` env, e, mco)
                    DoneEx e _      -> (env, e,     MRefl)
                    DoneId v        -> (env, Var v, MRefl)

             overall_res_ty = contResultType cont

       -- If the argument is a literal lambda already, take a short cut
       -- This isn't just efficiency:
       --    * If we don't do this we get a beta-redex every time, so the
       --      simplifier keeps doing more iterations.
       --    * Even more important: see Note [No eta-expansion in runRW#]
       --
       -- But only if there is no pending cast on the argument (#27962);
       -- if there is, the general case below deals with it properly
       ; arg' <- case arg of
           Lam s body
             | MRefl <- arg_mco
             -> do { (env', s') <- simplBinder arg_env s
                   ; body' <- simplExprC env' body cont
                   ; return (Lam s' body') }
                   -- Important: do not try to eta-expand this lambda
                   -- See Note [No eta-expansion in runRW#]

           _ -> do { s' <- newId (fsLit "s") ManyTy realWorldStatePrimTy
                   ; let (m,_,_) = splitFunTy fun_ty
                         env'  = arg_env `addNewInScopeIds` [s']
                         hole_ty = mkVisFunTy m realWorldStatePrimTy overall_res_ty
                         cont' = pushCastMCo env' arg_mco $
                                 ApplyToVal { sc_arg  = DoneId s'
                                            , sc_dup  = dup
                                            , sc_cont = cont
                                            , sc_hole_ty = hole_ty }
                                 -- cont' applies to s', then K
                         -- The argument (Var s') is small, but cont may not be
                         -- dupable; see (AV2) in Note [The argument of ApplyToVal]
                         dup | contIsDupable cont = OkDup
                             | otherwise          = NoDup
                   ; body' <- simplExprC env' arg cont'
                   ; return (Lam s' body') }

       ; let rr'   = getRuntimeRep overall_res_ty
             call' = mkApps (Var fun) [mkTyArg rr', mkTyArg overall_res_ty, arg']
       ; return call' }

---------------------------------------------------------
--      Dealing with a call site

rebuildCall :: SimplEnvIS -> ArgInfo -> SimplCont
            -> SimplM (SimplFloats, OutExpr)
-- SimplEnvIS: at this point the substitution in the SimplEnv is irrelevant;
-- it is usually empty, and regardless should be ignored.
-- Only the in-scope set matters, plus the seMode flags

-- NB: rebuildCall takes the ArgInfo apart once, and then loops with `go`,
-- passing only the pieces that change from one argument to the next.
-- We only re-package an ArgInfo when we need one, for a StrictArg
-- continuation.  This saves allocating a fresh ArgInfo record for every
-- argument, which is measurable (e.g. compiler/perf/T9961).
-- Similarly `go` loops over the [Demand] in the RemainingArgDmds; the
-- Divergence (which says what happens when they run out) does not change.
---------- Data constructor workers and wrappers ------------
-- A specialised, much simpler, version of the general case below
-- See (SDC2) in Note [Simplifying data constructor applications]
-- and Note [Data constructor wrappers are treated as lazy]
rebuildCall env info@(SimpleArgInfo { ai_app = app0, ai_arg_cbvs = cbvs0 }) cont0
  = assertPpr (checkSimplEnvIS env) (pprBadSimplEnvIS env) $
    go app0 cbvs0 cont0
  where
    -- `app` is the function applied to the arguments so far
    go :: OutExpr -> Infinite ArgCbvInfo -> SimplCont -> SimplM (SimplFloats, OutExpr)
    go app cbvs (ApplyToTy { sc_arg_ty = arg_ty, sc_cont = cont })
      = go (App app (Type arg_ty)) cbvs cont

    go app cbvs@(Inf cbv cbvs')
       (ApplyToVal { sc_arg = arg, sc_hole_ty = fun_ty, sc_cont = cont })
      | ArgCbv <- cbv             -- Strict field or unlifted arg; ArgRepPoly is lazy
                                  -- See Note [Strict arguments in ArgInfo]
                                  -- in GHC.Core.Opt.Simplify.Utils
      , ContEx arg_env arg_expr arg_mco <- arg
      , seCaseCase env            -- Only when case-of-case is on; see (COC-INV) in
                                  -- Note [sm_case_case: switching off case continuations]
      = simplExprF (arg_env `setInScopeFromE` env) arg_expr $
        addCastMCo arg_mco $
        StrictArg { sc_fun = info { ai_app = app, ai_arg_cbvs = cbvs }
                  , sc_fun_ty = fun_ty
                  , sc_dup = NoDup
                  , sc_cont = cont }

      | otherwise
      = do  { arg' <- simplArg env fun_ty arg
            ; go (App app arg') cbvs' cont }

    go app _ cont   -- Functions in SimpleArgInfo do not have RULES
      = rebuild env app cont


---------- The general case ------------
rebuildCall env info@(ArgInfo { ai_fun_id = fun, ai_args = rev_args0, ai_rules = rules
                              , ai_encl = encl, ai_discs = discs0
                              , ai_arg_cbvs = cbvs0
                              , ai_dmds = dmd_ty0@(DmdType { dt_env = dmd_env0
                                                           , dt_args = dmds0 }) })
            cont0
  = assertPpr (checkSimplEnvIS env) (pprBadSimplEnvIS env $$ ppr info) $
    go rev_args0 dmds0 cbvs0 discs0 cont0
  where
    go :: [ArgSpec] -> [Demand] -> Infinite ArgCbvInfo -> Infinite Int -> SimplCont
       -> SimplM (SimplFloats, OutExpr)

    ---------- Bottoming applications --------------
    go rev_args [] _ _ cont
      | isDeadEndDiv (de_div dmd_env0)  -- c.f. splitArgDmd
      -- When we run out of demands, it means that the call is definitely bottom.
      -- See (TC2) in Note [Trimming the continuation for bottoming functions]
      = rebuild env (argInfoExpr fun rev_args) (mkBottomCont cont)

    ---------- Simplify type applications --------------
    go rev_args dmds cbvs discs (ApplyToTy { sc_arg_ty = arg_ty, sc_hole_ty = hole_ty, sc_cont = cont })
      = go (TyArg { as_arg_ty = arg_ty, as_hole_ty = hole_ty } : rev_args) dmds cbvs discs cont

    ---------- Simplify value arguments --------------------
    go rev_args dmds cbvs@(Inf cbv cbvs') discs@(Inf _ discs')
       (ApplyToVal { sc_arg = arg, sc_hole_ty = fun_ty, sc_cont = cont })
      | ContEx arg_env arg_expr arg_mco <- arg
      , seCaseCase env            -- Only when case-of-case is on; see (COC-INV) in
                                  -- Note [sm_case_case: switching off case continuations]
      , is_strict                 -- Strict arguments
      = simplExprF (arg_env `setInScopeFromE` env) arg_expr $
        addCastMCo arg_mco $
        StrictArg { sc_fun = info { ai_args = rev_args, ai_discs = discs
                                  , ai_arg_cbvs = cbvs
                                  , ai_dmds = dmd_ty0 { dt_args = dmds } }
                  , sc_fun_ty = fun_ty
                  , sc_dup = NoDup
                  , sc_cont = cont }
                    -- Note [Shadowing in the Simplifier]

      | otherwise      -- Lazy, or already simplified arguments
      -- DO NOT float anything outside, hence simplExprC
      -- There is no benefit (unlike in a let-binding), and we'd
      -- have to be very careful about bogus strictness through
      -- floating a demanded let.
      = do  { arg' <- case arg of
                 DoneEx arg _ -> return arg      -- See Note [Avoid repeated simplification]
                 DoneId v     -> return (Var v)  -- ..ditto..
                 ContEx arg_se arg_expr arg_mco
                   -> simplExprC (arg_se `setInScopeFromE` env) arg_expr $
                      addCastMCo arg_mco $
                      Stop (funArgTy fun_ty) (lazyArgCallCtxt encl discs)
                           (subDemandIfEvaluated dmd)   -- c.f. mkLazyArgStop
            ; go (ValArg { as_arg = arg', as_hole_ty = fun_ty, as_dmd = dmd } : rev_args)
                 dmds' cbvs' discs' cont }
      where
        !(dmd, dmds') = case dmds of
                          dmd : dmds' -> (dmd, dmds')
                          []          -> (topDmd, [])
                             -- Not bottoming (see first equation of `go`),
                             -- so the default demand is topDmd
                          -- Bang: avoid allocating thunks for dmd and dmds'

        -- See Note [Strict arguments in ArgInfo] in GHC.Core.Opt.Simplify.Utils
        is_strict = case cbv of
                      ArgCbv -> True               -- (SA1): unlifted argument
                      _      -> isStrUsedDmd dmd   -- (SA2): strict function

    ---------- No further useful info, revert to generic rebuild ------------
    go rev_arg_specs _ _ _ cont
      | null rules
      = rebuild env (argInfoExpr fun rev_arg_specs) cont
      | otherwise  -- Try rules again: Plan (AFTER) in Note [When to apply rewrite rules]
      = do { let arg_specs = reverse rev_arg_specs
           ; mb_match <- tryRules env rules fun (map argSpecArg arg_specs)
           ; case mb_match of
               Just rule_match -> fireRuleAFTER env rule_match arg_specs cont
               Nothing         -> rebuild env (argInfoExpr fun rev_arg_specs) cont }

-----------------------------------
tryInlining :: SimplEnv -> Logger -> OutId -> SimplCont -> SimplM (Maybe OutExpr)
tryInlining env logger var cont
  | Just expr <- callSiteInline env logger var lone_variable arg_infos interesting_cont
  = do { dump_inline expr cont
       ; return (Just expr) }

  | otherwise
  = return Nothing

  where
    (lone_variable, arg_infos, call_cont) = contArgs env cont
    interesting_cont = interestingCallContext env call_cont

    log_inlining doc
      = liftIO $ logDumpFile logger (mkDumpStyle alwaysQualify)
           Opt_D_dump_inlinings
           "" FormatText doc

    dump_inline unfolding cont
      | not (logHasDumpFlag logger Opt_D_dump_inlinings) = return ()
      | not (logHasDumpFlag logger Opt_D_verbose_core2core)
      = when (isExternalName (idName var)) $
            log_inlining $
              sep [text "Inlining done:", nest 4 (ppr var)]
            --  $$ nest 2 (vcat
            --       [ text "Simplifier phase:" <+> ppr (sePhase env)
            --       , text "Unfolding activation:" <+> ppr (idInlineActivation var)
            --       ])
      | otherwise
      = log_inlining $
           sep [text "Inlining done: " <> ppr var,
                nest 4 (vcat [text "Inlined fn: " <+> nest 2 (ppr unfolding),
                              text "Cont:  " <+> ppr cont])]


{- Note [When to apply rewrite rules]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Should we apply rewrite rules before simplifying the arguments, or after?
Each is highly desirable in some cases, and in fact we do both!

  - Plan (BEFORE) selectively, in `simplOutId`
    See Note [tryRules: plan (BEFORE)]

  - Plan (AFTER) always, in the finishing-up case of `rebuildCall`
    See Note [tryRules: plan (AFTER)]

Historical note.  Pre-2025, GHC only did tryRules once, when it had simplified
enough arguments to saturate all the RULEs it had in hand.  But alas, if a new
unrelated RULE showed up (but did not fire), it could nevertheless change the
simplifier's behaviour a bit; and that messed up deterministic compilation
(#25170).  (This was particularly nasty if the rule wasn't even transitively
below the module being compiled.)  Current solution: ensure that adding a new,
unrelated rule that never fires does not change the simplifier behaviour.  End
of historical note.

Note [tryRules: plan (BEFORE)]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
It is sometimes desirable to apply RULES before simplifying the function
arguments.  We do so in `simplOutId`.

We do so /selectively/ (see (BF2)), in two particular cases:

* Class ops
     (+) dNumInt e2 e3
  If we rewrite ((+) dNumInt) to plusInt, we can take advantage of the
  latter's strictness when simplifying e2, e3.  Moreover, if
      (+) dNumInt e2 e3   -->    (\x y -> ....) e2 e3
  Frequently `x` is used just once in the body of the (\x y -> ...).
  If `e2` is un-simplified we can preInlineUnconditinally and that saves
  simplifying `e2` twice. See Note [Avoid repeated simplification].

* Specialisation RULES.  In general we try to arrange that inlining is disabled
  (via a pragma) if a rewrite rule should apply, so that the rule has a decent
  chance to fire before we inline the function.

  But it turns out that (especially when type-class specialisation or
  SpecConstr is involved) it is very helpful for the the rewrite rule to
  "win" over inlining when both are active at once: see #21851, #22097.

  So if the Id has an unfolding, we want to try RULES before we try inlining.

Wrinkles:

(BF1) Each un-simplified argument has its own static environment, stored
  in its `ApplyToVal` nodes.   So we can't just match on the un-simplified
  arguments: we  have to apply that static environment as a substitution
  first!  This is done lazily in `GHC.Core.Opt.Simplify.Utils.contOutArgs`,
  so it'll be done just enough to allow the rule to match, or not.

(BF2) The "selectively" in Plan (BEFORE) is a bit ad-hoc:

  * We want Plan (BEFORE) for class ops (see above in this Note)

  * But we do NOT want Plan (BEFORE) for primops, because the constant-folding
    rules are quite complicated and expensive, and we don't want to try them
    twice.  Moreover the benefts of Plan (BEFORE), described in the Note, don't
    apply to primops.

Note [tryRules: plan (AFTER)]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
It's very desirable to try RULES once the arguments have been simplified,
because doing so ensures that rule cascades work in one pass. We do this
in the finishing-up case of `rebuildCall`.

Consider
   {-# RULES g (h x) = k x
             f (k x) = x #-}
   ...f (g (h x))...
Then we want to rewrite (g (h x)) to (k x) and only then try f's rules. If
we match f's rules against the un-simplified RHS, it won't match.  This
makes a particularly big difference for

* Superclass selectors
        op ($p1 ($p2 (df d)))
  We want all this to unravel in one sweep

* Constant folding
        +# 3# (+# 4# 5#)
  We want this to happen in one pass

Note [Avoid repeated simplification]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
One way in which we can get exponential (or at least quadratic) behaviour is if we
simplify a big expression, and then re-simplify it -- and then this happens in a
deeply-nested way.  So we must be jolly careful about re-simplifying an expression
(#26989).

Example:
  f BIG, where f has a RULE
Then
 * We simplify BIG before trying the rule; but the rule does not fire
   (forcing this simplification is why we have the RULE in this example)
 * We inline f = \x. g x, in `simpl_lam`
 * So if `simpl_lam` did preInlineBetaUnconditionally we get (g BIG)
 * Now if g has a RULE we'll simplify BIG again, and this whole thing can
   iterate.
 * However, if `f` did not have a RULE, so that BIG has /not/ already been
   simplified, we /want/ to do preInlineBetaUnconditionally in simpl_lam.

So we go to some effort to avoid repeatedly simplifying the same thing.
Suppose we are in the Plan (AFTER) case of rule application, for a rule
      RULE forall x,y.  f (x,y) = ...x...
and a call
      f (e1,e2)
Then:

* The (sc_arg :: SimplClo) field of ApplyToVal records if the argument
  has been simplified: it is a DoneEx if so, and a ContEx if not.
  See Note [The argument of ApplyToVal] in GHC.Core.Opt.Simplify.Utils.

* The rule fires returning
     RuleMatch { rm_rhs = (\x y. ...x..), rm_args = [ e1, e2 ] }
  We assume that `rm_rhs` has been occ-anal'd by whoever generates
  the `RuleMatch`.  (We do this once and for all when the rule is born;
  see Note [OccInfo in unfoldings and rules].)

  Note that `rm_args` are fragments of the (possibly-already-simplified) arguments,
  of the call, whereas `rm_rhs` comes from the rule itself.  Keeping this distinction
  is the reason that `RuleMatch` separates the two.

* `fireRuleAFTER` uses `pushOutArgs` to push [ e1, e2 ] back onto the
  continuation as (DoneEx e1) and (DoneEx e2).

* Beta-reduction fires (in `simpl_lam`) for the \x.

* Suppose `x` occurs many times.  Then we want to behave like `let x=e1 in ..`,
  but we use `simplArg`, which in turn uses the DoneEx to avoid
  re-simplifying `e1`.

* Suppose `x` occurs just once or not at all; then the call to
  `preInlineBetaUnconditionally` in `simpl_lam` will fire, and extend the
  substitution with the very same SimplClo
      x :-> DoneEx e1

* At the /occurrence/ of `x`, the function `simplInId` calls `simplOutExpr`
  on `e1`.  Calling `simplOutExpr` is critical: it knows that we have already
  simplified `e1` so we must be cautious about doing so again.

  The conservative case for `simplOutExpr` is just to call `rebuild_go`, which
  avoids re-simplifying `e1`.  But if `e1` turns out to be a lambda, and there
  are some arguments, we have a new beta redex so we occurrence-analyse and
  zoom off to `simplLam`.

* We go to some efforts to avoid unnecessarily simplifying ApplyToVal,
  in at least two places
    - In simplCast/addCoerce, where we check for isReflCo
    - We sometimes try rewrite RULES befoe simplifying arguments;
      see Note [tryRules: plan (BEFORE)]

You might wonder (#13379) if the same thing can happen for a deeply-nested
application like
   f (f (f ....) ) )

The danger is that we may
  - Simplify the  (big) function argument
  - Decide to inline the function
  - Then preInilneUnconditionally the argument
  - And then re-simplified the big argument

But in fact we try inlining /before/ simplifying arguments at all, so this can't
really arise.  The main way that we get /simplified/ argument on the stack is
through rule application. Once they are there then the above scenario can
happen. But then the mechanism above prevents gratuitous re-simplification.

Wrinkles:

(SR1) All that said /postInlineUnconditionally/ (called in `completeBind`) does
    fire in the above (f BIG) situation.  See Note [Post-inline for single-use
    things] in Simplify.Utils.  This certainly risks repeated simplification,
    but in practice seems to be a small win.

Note [Shadowing in the Simplifier]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
This part of the simplifier may return an expression that has shadowing.
(See Note [Shadowing in Core] in GHC.Core.hs.) Consider
        f (...(\a -> e)...) (case y of (a,b) -> e')
where f is strict in its second arg
If we simplify the innermost one first we get (...(\a -> e)...)
Simplifying the second arg makes us float the case out, so we end up with
        case y of (a,b) -> f (...(\a -> e)...) e'
So the output does not have the no-shadowing invariant.  However, there is
no danger of getting name-capture, because when the first arg was simplified
we used an in-scope set that at least mentioned all the variables free in its
static environment, and that is enough.

We can't just do innermost first, or we'd end up with a dual problem:
        case x of (a,b) -> f e (...(\a -> e')...)

I spent hours trying to recover the no-shadowing invariant, but I just could
not think of an elegant way to do it.  The simplifier is already knee-deep in
continuations.  We have to keep the right in-scope set around; AND we have
to get the effect that finding (error "foo") in a strict arg position will
discard the entire application and replace it with (error "foo").  Getting
all this at once is TOO HARD!

See also Note [Shadowing in prepareAlts] in GHC.Core.Opt.Simplify.Utils.

Note [No eta-expansion in runRW#]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When we see `runRW# (\s. blah)` we must not attempt to eta-expand that
lambda.  Why not?  Because
* `blah` can mention join points bound outside the runRW#
* eta-expansion uses arityType, and
* `arityType` cannot cope with free join Ids:

So the simplifier spots the literal lambda, and simplifies inside it.
It's a very special lambda, because it is the one the OccAnal spots and
allows join points bound /outside/ to be called /inside/.

See Note [No free join points in arityType] in GHC.Core.Opt.Arity

************************************************************************
*                                                                      *
                Rewrite rules
*                                                                      *
************************************************************************
-}

fireRuleAFTER :: SimplEnv -> RuleMatch
              -> [ArgSpec] -> SimplCont
              -> SimplM (SimplFloats, CoreExpr)
fireRuleAFTER env rule_match arg_specs cont
  | RM { rm_rule = rule, rm_rhs = rhs, rm_args = rhs_args
       , rm_floats = float_bs } <- rule_match
  = do { let env' = env `addNewInScopeIds` floatsBinders float_bs
       ; addFloatBinds (contHoleScaling cont) float_bs $
         simplExprF env' rhs $
         pushOutArgs (exprType rhs) rhs_args $
         pushArgSpecs (drop (ruleArity rule) arg_specs) cont }


tryRules :: SimplEnv -> [CoreRule]
         -> OutId -> [OutExpr]
         -> SimplM (Maybe RuleMatch)

tryRules env rules fn args
  | Just rule_match <- lookupRule ropts in_scope_env
                                  act_fun fn args rules
    -- Fire a rule for the function
  = do { logger <- getLogger
       ; checkedTick (RuleFired (ruleName (rm_rule rule_match)))
       ; dump logger rule_match
       ; return (Just rule_match) }

  | otherwise  -- No rule fires
  = do { logger <- getLogger
       ; nodump logger  -- This ensures that an empty file is written
       ; return Nothing }

  where
    ropts        = seRuleOpts env :: RuleOpts
    in_scope_env = getUnfoldingInRuleMatch env :: InScopeEnv
    act_fun      = activeRule (seMode env) :: ActivationGhc -> Bool

    printRuleModule rule
      = parens (maybe (text "BUILTIN")
                      (pprModuleName . moduleName)
                      (ruleModule rule))

    dump logger (RM { rm_rule = rule, rm_rhs = rhs, rm_args = rule_args })
      | logHasDumpFlag logger Opt_D_dump_rule_rewrites
      = log_rule Opt_D_dump_rule_rewrites "Rule fired" $ vcat
          [ text "Rule:" <+> ftext (ruleName rule)
          , text "Module:" <+>  printRuleModule rule
        --, text "Simplifier phase:" <+> ppr (sePhase env)
        --, text "Rule activation:" <+> ppr (ruleActivation rule)
          , text "Full arity:" <+>  ppr (ruleArity rule)
          , text "Before:" <+> hang (ppr fn) 2 (sep (map ppr args))
          , text "After:"  <+> pprCoreExpr (mkApps rhs rule_args)
          ]

      | logHasDumpFlag logger Opt_D_dump_rule_firings
      = log_rule Opt_D_dump_rule_firings "Rule fired:" $
          ftext (ruleName rule)
            <+> printRuleModule rule

      | otherwise
      = return ()

    nodump logger
      | logHasDumpFlag logger Opt_D_dump_rule_rewrites
      = liftIO $
          touchDumpFile logger Opt_D_dump_rule_rewrites

      | logHasDumpFlag logger Opt_D_dump_rule_firings
      = liftIO $
          touchDumpFile logger Opt_D_dump_rule_firings

      | otherwise
      = return ()

    log_rule flag hdr details
      = do
      { logger <- getLogger
      ; liftIO $ logDumpFile logger (mkDumpStyle alwaysQualify) flag "" FormatText
               $ sep [text hdr, nest 4 details]
      }

trySeqRules :: SimplEnv
            -> OutExpr -> InExpr   -- Scrutinee and RHS
            -> SimplCont
            -> SimplM (Maybe (RuleMatch, [ArgSpec], SimplCont))
-- See Note [User-defined RULES for seq]
-- `in_env` applies to `rhs :: InExpr` but not to `scrut :: OutExpr`
trySeqRules in_env scrut rhs cont
  = do { rule_base <- getSimplRules
       ; let seq_rules = getRules rule_base seqId
       ; mb_match <- tryRules in_env seq_rules seqId out_args
       ; case mb_match of
            Nothing         -> return Nothing
            Just rule_match -> return (Just (rule_match, arg_specs, rule_cont)) }
  where
    no_cast_scrut = drop_casts scrut

    -- All these are OutTypes
    scrut_ty  = exprType no_cast_scrut
    seq_id_ty = idType seqId                    -- forall r a (b::TYPE r). a -> b -> b
    res1_ty   = piResultTy seq_id_ty rhs_rep    -- forall a (b::TYPE rhs_rep). a -> b -> b
    res2_ty   = piResultTy res1_ty   scrut_ty   -- forall (b::TYPE rhs_rep). scrut_ty -> b -> b
    res3_ty   = piResultTy res2_ty   rhs_ty     -- scrut_ty -> rhs_ty -> rhs_ty
    res4_ty   = funResultTy res3_ty             -- rhs_ty -> rhs_ty
    rhs_ty    = substTy in_env (exprType rhs)
    rhs_rep   = getRuntimeRep rhs_ty

    arg_specs :: [ArgSpec]
    arg_specs  = [ TyArg { as_arg_ty  = rhs_rep
                         , as_hole_ty = seq_id_ty }
                 , TyArg { as_arg_ty  = scrut_ty
                         , as_hole_ty = res1_ty }
                 , TyArg { as_arg_ty  = rhs_ty
                         , as_hole_ty = res2_ty }
                 , ValArg { as_arg = no_cast_scrut
                          , as_dmd = seqDmd
                          , as_hole_ty = res3_ty } ]
    rule_cont = ApplyToVal { sc_arg = ContEx in_env rhs MRefl, sc_dup = NoDup
                           , sc_cont = cont, sc_hole_ty = res4_ty }

    out_args = [Type rhs_rep, Type scrut_ty, Type rhs_ty, no_cast_scrut]
               -- Cheaper than (map argSpecArg out_arg_specs)

    -- Lazily evaluated, so we don't do most of this
    drop_casts (Cast e _) = drop_casts e
    drop_casts e          = e

{- Note [User-defined RULES for seq]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Given
   case (scrut |> co) of _ -> rhs
look for rules that match the expression
   seq @t1 @t2 scrut
where scrut :: t1
      rhs   :: t2

If you find a match, rewrite it, and apply to 'rhs'.

Notice that we can simply drop casts on the fly here, which
makes it more likely that a rule will match.

See Note [User-defined RULES for seq] in GHC.Types.Id.Make.

Note [Occurrence-analyse after rule firing]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
After firing a rule, we occurrence-analyse the instantiated RHS before
simplifying it.  Usually this doesn't make much difference, but it can
be huge.  Here's an example (simplCore/should_compile/T7785)

  map f (map f (map f xs)

= -- Use build/fold form of map, twice
  map f (build (\cn. foldr (mapFB c f) n
                           (build (\cn. foldr (mapFB c f) n xs))))

= -- Apply fold/build rule
  map f (build (\cn. (\cn. foldr (mapFB c f) n xs) (mapFB c f) n))

= -- Beta-reduce
  -- Alas we have no occurrence-analysed, so we don't know
  -- that c is used exactly once
  map f (build (\cn. let c1 = mapFB c f in
                     foldr (mapFB c1 f) n xs))

= -- Use mapFB rule:   mapFB (mapFB c f) g = mapFB c (f.g)
  -- We can do this because (mapFB c n) is a PAP and hence expandable
  map f (build (\cn. let c1 = mapFB c n in
                     foldr (mapFB c (f.f)) n x))

This is not too bad.  But now do the same with the outer map, and
we get another use of mapFB, and t can interact with /both/ remaining
mapFB calls in the above expression.  This is stupid because actually
that 'c1' binding is dead.  The outer map introduces another c2. If
there is a deep stack of maps we get lots of dead bindings, and lots
of redundant work as we repeatedly simplify the result of firing rules.

The easy thing to do is simply to occurrence analyse the result of
the rule firing.  Note that this occ-anals not only the RHS of the
rule, but also the function arguments, which by now are OutExprs.
E.g.
      RULE f (g x) = x+1

Call   f (g BIG)  -->   (\x. x+1) BIG

The rule binders are lambda-bound and applied to the OutExpr arguments
(here BIG) which lack all internal occurrence info.

Is this inefficient?  Not really: we are about to walk over the result
of the rule firing to simplify it, so occurrence analysis is at most
a constant factor.

Note, however, that the rule RHS is /already/ occ-analysed; see
Note [OccInfo in unfoldings and rules] in GHC.Core.  There is something
unsatisfactory about doing it twice; but the rule RHS is usually very
small, and this is simple.

Note [Rules for recursive functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
You might think that we shouldn't apply rules for a loop breaker:
doing so might give rise to an infinite loop, because a RULE is
rather like an extra equation for the function:
     RULE:           f (g x) y = x+y
     Eqn:            f a     y = a-y

But it's too drastic to disable rules for loop breakers.
Even the foldr/build rule would be disabled, because foldr
is recursive, and hence a loop breaker:
     foldr k z (build g) = g k z
So it's up to the programmer: rules can cause divergence


************************************************************************
*                                                                      *
                Rebuilding a case expression
*                                                                      *
************************************************************************

Note [Case elimination]
~~~~~~~~~~~~~~~~~~~~~~~
The case-elimination transformation discards redundant case expressions.
Start with a simple situation:

        case x# of      ===>   let y# = x# in e
          y# -> e

(when x#, y# are of primitive type, of course).  We can't (in general)
do this for algebraic cases, because we might turn bottom into
non-bottom!

The code in GHC.Core.Opt.Simplify.Utils.prepareAlts has the effect of generalise
this idea to look for a case where we're scrutinising a variable, and we know
that only the default case can match.  For example:

        case x of
          0#      -> ...
          DEFAULT -> ...(case x of
                         0#      -> ...
                         DEFAULT -> ...) ...

Here the inner case is first trimmed to have only one alternative, the
DEFAULT, after which it's an instance of the previous case.  This
really only shows up in eliminating error-checking code.

Note that GHC.Core.Opt.Simplify.Utils.mkCase combines identical RHSs.  So

        case e of       ===> case e of DEFAULT -> r
           True  -> r
           False -> r

Now again the case may be eliminated by the CaseElim transformation.
This includes things like (==# a# b#)::Bool so that we simplify
      case ==# a# b# of { True -> x; False -> x }
to just
      x
This particular example shows up in default methods for
comparison operations (e.g. in (>=) for Int.Int32)

Note [Case to let transformation]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If a case over a lifted type has a single alternative, and is being
used as a strict 'let' (all isDeadBinder bndrs), we may want to do
this transformation:

    case e of r       ===>   let r = e in ...r...
      _ -> ...r...

We treat the unlifted and lifted cases separately:

* Unlifted case: 'e' satisfies exprOkForSpeculation
  (ok-for-spec is needed to satisfy the let-can-float invariant).
  This turns     case a +# b of r -> ...r...
  into           let r = a +# b in ...r...
  and thence     .....(a +# b)....

  However, if we have
      case indexArray# a i of r -> ...r...
  we might like to do the same, and inline the (indexArray# a i).
  But indexArray# is not okForSpeculation, so we don't build a let
  in rebuildCase (lest it get floated *out*), so the inlining doesn't
  happen either.  Annoying.

* Lifted case: we need to be sure that the expression is already
  evaluated (exprIsHNF).  If it's not already evaluated
      - we risk losing exceptions, divergence or
        user-specified thunk-forcing
      - even if 'e' is guaranteed to converge, we don't want to
        create a thunk (call by need) instead of evaluating it
        right away (call by value)

  However, we can turn the case into a /strict/ let if the 'r' is
  used strictly in the body.  Then we won't lose divergence; and
  we won't build a thunk because the let is strict.
  See also Note [Case-to-let for strictly-used binders]

Note [Case-to-let for strictly-used binders]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If we have this:
   case <scrut> of r { _ -> ..r.. }
where 'r' is used strictly in (..r..), we /could/ safely transform to
   let r = <scrut> in ...r...
As a special case,  we have a plain `seq` like
   case r of r1 { _ -> ...r1... }
where `r` is used strictly, we /could/ simply drop the `case` to get
   ...r....

HOWEVER, there are some serious downsides to this transformation, so
GHC doesn't do it any longer (#24251):

* Suppose the Simplifier sees
     case x of y* { __DEFAULT ->
     let z = case y of { __DEFAULT -> expr } in
     z+1 }
  The "y*" means "y is used strictly in its scope.  Now we may:
     - Eliminate the inner case because `y` is evaluated.
  Now the demand-info on `y` is not right, because `y` is no longer used
  strictly in its scope.  But it is hard to spot that without doing a new
  demand analysis.  So there is a danger that we will subsequently:
     - Eliminate the outer case because `y` is used strictly
  Yikes!  We can't eliminate both!

* It introduces space leaks (#24251).  Consider
      go 0 where go x = x `seq` go (x + 1)
  It is an infinite loop, true, but it should not leak space. Yet if we drop
  the `seq`, it will.  Another great example is #21741.

* Dropping the outer `case` can change the error behaviour.  For example,
  we might transform
       case x of { _ -> error "bad" }    -->     error "bad"
  which is might be puzzling if 'x' currently lambda-bound, but later gets
  let-bound to (error "good").  Tht is OK accoring to the paper "A semantics for
  imprecise exceptions", but see #8900 for an example where the loss of this
  transformation bit us in practice.

* If we have (case e of x -> f x), where `f` is strict, then it looks as if `x`
  is strictly used, and we could soundly transform to
     let x = e in f x
  But if f's strictness info got worse (which can happen in in obscure cases;
  see #21392) then we might have turned a non-thunk into a thunk!  Bad.

Lacking this "drop-strictly-used-seq" transformation means we can end up with
some redundant-looking evals.  For example, consider
    f x y = case x of DEFAULT ->    -- A redundant-looking eval
            case y of
              True  -> case x of { Nothing -> False; Just z  -> z }
              False -> case x of { Nothing -> True;  Just z  -> z }
That outer eval will be retained right through to code generation.  But,
perhaps surprisingly, that is probably a /good/ thing:

   Key point: those inner (case x) expressions will be compiled a simple 'if',
   because the code generator can see that `x` is, at those points, evaluated
   and properly tagged.

If we dropped the outer eval, both the inner (case x) expressions would need to
do a proper eval, pushing a return address, with an info table. See the example
in #15631 where, in the Description, the (case ys) will be a simple multi-way
jump.

In fact (#24251), when I stopped GHC implementing the drop-strictly-used-seqs
transformation, binary sizes fell by 1%, and a few programs actually allocated
less and ran faster.  A case in point is nofib/imaginary/digits-of-e2. (I'm not
sure exactly why it improves so much, though.)

Slightly related: Note [Empty case alternatives] in GHC.Core.

Historical notes:

There have been various earlier versions of this patch:

* By Sept 18 the code looked like this:
     || scrut_is_demanded_var scrut

    scrut_is_demanded_var :: CoreExpr -> Bool
    scrut_is_demanded_var (Cast s _) = scrut_is_demanded_var s
    scrut_is_demanded_var (Var _)    = isStrUsedDmd (idDemandInfo case_bndr)
    scrut_is_demanded_var _          = False

  This only fired if the scrutinee was a /variable/, which seems
  an unnecessary restriction. So in #15631 I relaxed it to allow
  arbitrary scrutinees.  Less code, less to explain -- but the change
  had 0.00% effect on nofib.

* Previously, in Jan 13 the code looked like this:
     || case_bndr_evald_next rhs

    case_bndr_evald_next :: CoreExpr -> Bool
      -- See Note [Case binder next]
    case_bndr_evald_next (Var v)         = v == case_bndr
    case_bndr_evald_next (Cast e _)      = case_bndr_evald_next e
    case_bndr_evald_next (App e _)       = case_bndr_evald_next e
    case_bndr_evald_next (Case e _ _ _)  = case_bndr_evald_next e
    case_bndr_evald_next _               = False

  This patch was part of fixing #7542. See also
  Note [Eta reduction soundness], criterion (EtaE) in GHC.Core.Opt.Arity.)


Further notes about case elimination
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider:       test :: Integer -> IO ()
                test = print

Turns out that this compiles to:
    Print.test
      = \ eta :: Integer
          eta1 :: Void# ->
          case PrelNum.< eta PrelNum.zeroInteger of wild { __DEFAULT ->
          case hPutStr stdout
                 (PrelNum.jtos eta ($w[] @ Char))
                 eta1
          of wild1 { (# new_s, a4 #) -> PrelIO.lvl23 new_s  }}

Notice the strange '<' which has no effect at all. This is a funny one.
It started like this:

f x y = if x < 0 then jtos x
          else if y==0 then "" else jtos x

At a particular call site we have (f v 1).  So we inline to get

        if v < 0 then jtos x
        else if 1==0 then "" else jtos x

Now simplify the 1==0 conditional:

        if v<0 then jtos v else jtos v

Now common-up the two branches of the case:

        case (v<0) of DEFAULT -> jtos v

Why don't we drop the case?  Because it's strict in v.  It's technically
wrong to drop even unnecessary evaluations, and in practice they
may be a result of 'seq' so we *definitely* don't want to drop those.
I don't really know how to improve this situation.


Note [Do not duplicate constructor applications]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider this (#20125)
   let x = (a,b)
   in ...(case x of x' -> blah)...x...x...

We want that `case` to vanish (since `x` is bound to a data con) leaving
   let x = (a,b)
   in ...(let x'=x in blah)...x..x...

In rebuildCase, `exprIsConApp_maybe` will succeed on the scrutinee `x`,
since is bound to (a,b).  But in eliminating the case, if the scrutinee
is trivial, we want to bind the case-binder to the scrutinee, /not/ to
the constructor application.  Hence the case_bndr_rhs in rebuildCase.

This applies equally to a non-DEFAULT case alternative, say
   let x = (a,b) in ...(case x of x' { (p,q) -> blah })...
This variant is handled by bind_case_bndr in knownCon.

We want to bind x' to x, and not to a duplicated (a,b)).
-}

---------------------------------------------------------
--      Eliminate the case if possible

rebuildCase, rebuildCase1, rebuildCase2
   :: (SimplAltFlag, SimplEnv)
   -> OutExpr          -- Scrutinee
   -> InId             -- Case binder
   -> [InAlt]          -- Alternatives (increasing order)
   -> SimplCont
   -> SimplM (SimplFloats, OutExpr)
-- These three functions are really one: think of them as a single sequence
-- of equations, tried in order.
--   rebuildCase:  (1,2) try to eliminate the case altogether
--   rebuildCase1: (3,4) try to improve a case that we can't eliminate
--   rebuildCase2: (5)   actually rebuild the case expression
--
-- Why three functions?  Because of monadic fall-through.  A pattern guard
-- that fails falls through to the next equation; but sometimes we discover
-- that an equation does not apply only after doing some monadic work (e.g.
-- trySeqRules in (2) finds no rule that fires). By then we are committed to
-- that equation's right-hand side, so the only way to "fall through" is to
-- call a function that embodies the remaining equations.

--------------------------------------------------
--      1. Eliminate the case if there's a known constructor
--------------------------------------------------

rebuildCase (_saf,env) scrut case_bndr alts cont
  | Just do_it <- knownConCase_maybe env scrut case_bndr alts cont
  = do_it

--------------------------------------------------
--      2. Eliminate the case if scrutinee is evaluated
--------------------------------------------------

rebuildCase (saf,env) scrut case_bndr alts@[Alt _ bndrs rhs] cont
  -- See if we can get rid of the case altogether
  -- See Note [Case elimination]
  -- mkCase made sure that if all the alternatives are equal,
  -- then there is now only one (DEFAULT) rhs

  -- 2a.  Dropping the case altogether, if
  --      a) it binds nothing (so it's really just a 'seq')
  --      b) evaluating the scrutinee has no side effects
  | is_plain_seq
  , exprOkToDiscard scrut
          -- The entire case is dead, so we can drop it
          -- if the scrutinee converges without having imperative
          -- side effects or raising a Haskell exception
   = simplExprF env rhs cont

  -- 2b.  Turn the case into a let, if
  --      a) it binds only the case-binder
  --      b) unlifted case: the scrutinee is ok-for-speculation
  --           lifted case: the scrutinee is in HNF (or will later be demanded)
  -- See Note [Case to let transformation]
  | all_dead_bndrs
  , doCaseToLet scrut case_bndr
  = do { tick (CaseElim case_bndr)
       ; (floats1, env')  <- simplAuxBind env case_bndr scrut
         -- simplAuxBind can create a substitution for case_bndr,
         -- so we must re-simpify `rhs` even if the alternatives are
         -- already simplified (SAF_Out)
       ; (floats2, expr') <- simplExprF env' rhs cont
       ; return (floats1 `addFloats` floats2, expr') }

  -- 2c. Try the seq rules if
  --     a) it binds only the case binder
  --     b) a rule for seq applies
  -- See Note [User-defined RULES for seq] in GHC.Types.Id.Make
  | is_plain_seq
  = do { mb_rule <- trySeqRules env scrut rhs cont
       ; case mb_rule of
           Just (rm, ass, rcont) -> fireRuleAFTER env rm ass rcont
           Nothing               -> rebuildCase1 (saf,env) scrut case_bndr alts cont }

  where
    all_dead_bndrs = all isDeadBinder bndrs       -- bndrs are [InId]
    is_plain_seq   = all_dead_bndrs && isDeadBinder case_bndr -- Evaluation *only* for effect

rebuildCase saf_env scrut case_bndr alts cont
  = rebuildCase1 saf_env scrut case_bndr alts cont

--------------------------------------------------
--      rebuildCase1
--
-- At this point we have decided that we can't eliminate the case
--------------------------------------------------

rebuildCase1 (saf,env) scrut case_bndr alts cont
--------------------------------------------------
--      3. Primop-related case-rules
--------------------------------------------------

  | Just (scrut', case_bndr', alts') <- caseRules2 (sePlatform env) scrut case_bndr alts
  = rebuildCase2 (saf,env) scrut' case_bndr' alts' cont

--------------------------------------------------
--      4. Improving seq: see Note [Improving seq]
--------------------------------------------------

  | [Alt DEFAULT _ rhs] <- alts
  , Just (Reduction co ty2) <- topNormaliseType_maybe (seFamEnvs env) (idType case_bndr)
  = do { case_bndr' <- newId (fsLit "nt") (idMult case_bndr) ty2
       ; let -- The transformation is done entirely on InExprs, except for
             -- the scrutinee which is an OutExpr; hence the substCo
             -- For SAF_Out, the alternatives are OutAlts, but the substitution
             -- is empty, so all is well; the let is left for the next iteration
             scrut' = scrut `mkCast` substCo env co
                      -- mkCast: merge with any cast already on `scrut`, so that
                      -- scrutOkForBinderSwap can still see (v |> co)
             rhs' | isDeadBinder case_bndr = rhs
                  | otherwise = Let (NonRec case_bndr (Var case_bndr' `Cast` mkSymCo co)) rhs
       ; rebuildCase2 (saf,env) scrut' case_bndr' [Alt DEFAULT [] rhs'] cont }

  | otherwise
  = rebuildCase2 (saf,env) scrut case_bndr alts cont

--------------------------------------------------
--      rebuildCase2
--
--      5. Catch-all case: rebuild the case expression
--
-- At this point we have decided to reconstruct
-- a case-expression in the returned syntax tree
--------------------------------------------------

rebuildCase2 (SAF_Out, env) scrut case_bndr alts cont
  -- In this case we actually have case_bndr::OutId and alts::[OutAlt]
  -- The alternatives are already simplified: do not push `cont` into them.
  -- See Note [Rebuilding a case with simplified alternatives]
  = do { (_, alts') <- prepareAlts scrut case_bndr alts
       ; let in_scope = seInScope env `extendInScopeSet` case_bndr
       ; case_expr  <- mkCase (seMode env) in_scope scrut case_bndr (contHoleType cont) alts'
       ; rebuild env case_expr cont }

rebuildCase2 (SAF_In, env) scrut case_bndr alts cont
  = do { (imposs_deflt_cons, in_alts) <- prepareAlts scrut case_bndr1 alts1
           -- NB: it's possible that the returned in_alts is empty: this is handled
           --     by the caller (rebuildCase) in the missingAlt function
           -- NB: pass case_bndr1::InId, not an OutId, to prepareAlts
           --     See Note [Shadowing in prepareAlts] in GHC.Core.Opt.Simplify.Utils

       ; (env1, case_bndr2) <- simplNonRecBndr env case_bndr1
       ; let case_bndr3 = case_bndr2 `setIdUnfolding` caseAltEvaldUnfolding
             env2       = modifyInScope env1 case_bndr3
             -- See Note [Case binder evaluated-ness]
             -- and (LU3) in Note [Case-local unfoldings] in GHC.Core

       ; case in_alts of
           [in_alt] -> rebuildSingleAltCase env2 scrut case_bndr3
                                            imposs_deflt_cons cont in_alt
           _        -> rebuildMultiAltCase env2 scrut case_bndr3
                                           imposs_deflt_cons cont in_alts }
  where
    -- The alternatives absorb `cont`, so they must be scaled by its
    -- hole scaling: see Note [Scaling in case-of-case]
    holeScaling = contHoleScaling cont
    case_bndr1  = scaleIdBy   holeScaling case_bndr
    alts1       = scaleAltsBy holeScaling alts

rebuildSingleAltCase :: SimplEnv
                     -> OutExpr -> OutId       -- Scrutinee and case binder
                     -> [AltCon]               -- Constructors impossible in the DEFAULT alt
                     -> SimplCont
                     -> InAlt
                     -> SimplM (SimplFloats, OutExpr)
-- The arguments are prepared by rebuildCase2
-- We return the case as a FloatCase float, so that the floats from its RHS
-- are not trapped inside it.  See Note [Floating single-alternative cases]
-- There is only one alternative, so no need to make `cont` dupable
rebuildSingleAltCase alt_env scrut' case_bndr' imposs_deflt_cons cont in_alt
  = do { let bndr_swap = scrutOkForBinderSwap scrut'
       ; (con, bs', alt_floats, rhs') <- simplAlt alt_env (Just scrut') imposs_deflt_cons
                                                  case_bndr' bndr_swap cont in_alt
       ; let case_float = addCaseFloat (emptyFloats alt_env) scrut' case_bndr' con bs'
               -- addCaseFloat makes a let-float if it can, e.g. when prepareAlts
               -- has pruned away all but a DEFAULT alternative, which can happen
               -- after rebuildCase has decided not to do case-to-let.
               -- See Note [The FloatCase invariant] in GHC.Core
       ; return (case_float `addFloats` alt_floats, rhs') }

rebuildMultiAltCase :: SimplEnv
                    -> OutExpr -> OutId       -- Scrutinee and case binder
                    -> [AltCon]               -- Constructors impossible in the DEFAULT alt
                    -> SimplCont
                    -> [InAlt]
                    -> SimplM (SimplFloats, OutExpr)
-- The arguments are prepared by rebuildCase2
rebuildMultiAltCase alt_env scrut' case_bndr' imposs_deflt_cons cont in_alts
  = do { let bndr_swap = scrutOkForBinderSwap scrut'

         -- NB: pass alt_env, not the env before simplNonRecBndr, to mkDupableCaseCont,
         -- so that the case binder stays in scope in env'
       ; (floats, env', cont') <- mkDupableCaseCont alt_env in_alts cont
       ; traceSmpl "rebuildMultiAltCase" (vcat [ ppr case_bndr'
                                               , text "cont':" <+> ppr cont'
                                               , text "in_scope" <+> ppr (seInScope env') ])
       ; alts' <- forM in_alts $
                  simplAltC env' (Just scrut') imposs_deflt_cons
                            case_bndr' bndr_swap cont'
       ; case_expr <- mkCase (seMode env') (seInScope env') scrut' case_bndr' (contResultType cont') alts'
                      -- mkCase forces the type; see Note [Avoiding space leaks in OutType]
       ; return (floats, case_expr) }

{-
simplCaseBinder checks whether the scrutinee is a variable, v.  If so,
try to eliminate uses of v in the RHSs in favour of case_bndr; that
way, there's a chance that v will now only be used once, and hence
inlined.

Historical note: we use to do the "case binder swap" in the Simplifier
so there were additional complications if the scrutinee was a variable.
Now the binder-swap stuff is done in the occurrence analyser; see
"GHC.Core.Opt.OccurAnal" Note [Binder swap].

Note [knownCon occ info]
~~~~~~~~~~~~~~~~~~~~~~~~
If the case binder is not dead, then neither are the pattern bound
variables:
        case <any> of x { (a,b) ->
        case x of { (p,q) -> p } }
Here (a,b) both look dead, but come alive after the inner case is eliminated.
The point is that we bring into the envt a binding
        let x = (a,b)
after the outer case, and that makes (a,b) alive.  At least we do unless
the case binder is guaranteed dead.

Note [DataAlt occ info]
~~~~~~~~~~~~~~~~~~~~~~~
Our general goal is to preserve dead-ness occ-info on the field binders of a
case alternative. Why? It's generally a good idea, but one specific reason is to
support (SEQ4) of Note [seq# magic].

But we have to be careful: even if the field binder is not mentioned in the case
alternative and thus annotated IAmDead by OccurAnal, it might "come back to
life" in one of two ways:

 1. If the case binder is alive, its unfolding might bring back the field
    binder, as in Note [knownCon occ info]:
      case blah of y { I# _ -> $wf (case y of I# v -> v) }
      ==>
      case blah of y { I# v -> $wf v }
 2. Even if the case binder appears to be dead, there is the scenario in
    Note [Add unfolding for scrutinee], in which the fields come back to live
    through the unfolding of variable scrutinee, as follows:
      join j = case x of Just v -> blah v; Nothing -> ... in
      case x of Just _ -> jump j; Nothing -> ...
      ==> { inline j, unfold x to Just v, simplify }
      join j = case x of Just v -> blah v; Nothing -> ... in
      case x of Just v -> blah v; Nothing -> ...

Thus, when we are simply reconstructing a case (the common case), and the
case binder is not dead, or the scrutinee is a variable, we zap the
occurrence info on DataAlt field binders. See `fieldOccInfoStable`
and `adjustFieldsIdInfo`.

Note [Improving seq]
~~~~~~~~~~~~~~~~~~~~
Consider
        type family F :: * -> *
        type instance F Int = Int

We'd like to transform
        case e of (x :: F Int) { DEFAULT -> rhs }
===>
        case e `cast` co of (x'::Int)
           DEFAULT -> let x = x' `cast` sym co
                      in rhs

so that 'rhs' can take advantage of the form of x'.  We do this in
`rebuildCase`, making an auxiliary let-binding for `x` (omitted if `x` is
dead). Everything except the scrutinee is an InExpr, so the regular
`rebuildCase2` then does the rest: `prepareAlts` refines the DEFAULT to
(I# x#) right away, and the trivial binding for `x` is inlined at its
occurrences.  It's a cold path, so there's no need for anything cleverer.  Notice that Note
[Case of cast] (in OccurAnal) may then apply to the result.

We'd also like to eliminate empty types (#13468). So if

    data Void
    type instance F Bool = Void

then we'd like to transform
        case (x :: F Bool) of { _ -> error "urk" }
===>
        case (x |> co) of (x' :: Void) of {}

Nota Bene: we used to have a built-in rule for 'seq' that dropped
casts, so that
    case (x |> co) of { _ -> blah }
dropped the cast; in order to improve the chances of trySeqRules
firing.  But that works in the /opposite/ direction to Note [Improving
seq] so there's a danger of flip/flopping.  Better to make trySeqRules
insensitive to the cast, which is now is.

The need for [Improving seq] showed up in Roman's experiments.  Example:
  foo :: F Int -> Int -> Int
  foo t n = t `seq` bar n
     where
       bar 0 = 0
       bar n = bar (n - case t of TI i -> i)
Here we'd like to avoid repeated evaluating t inside the loop, by
taking advantage of the `seq`.

At one point I did transformation in LiberateCase, but it's more
robust here.  (Otherwise, there's a danger that we'll simply drop the
'seq' altogether, before LiberateCase gets to see it.)

Note [Scaling in case-of-case]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When two cases commute, if done naively, the multiplicities will be wrong:

  case (case u of w[1] { (x[1], y[1]) } -> f x y) of w'[Many]
  { (z[Many], t[Many]) -> z
  }

The multiplicities here, are correct, but if I perform a case of case:

  case u of w[1]
  { (x[1], y[1]) -> case f x y of w'[Many] of { (z[Many], t[Many]) -> z }
  }

This is wrong! Using `f x y` inside a `case … of w'[Many]` means that `x` and
`y` must have multiplicities `Many` not `1`! The correct solution is to make
all the `1`-s be `Many`-s instead:

  case u of w[Many]
  { (x[Many], y[Many]) -> case f x y of w'[Many] of { (z[Many], t[Many]) -> z }
  }

In general, when commuting two cases, the rule has to be:

  case (case … of x[p] {…}) of y[q] { … }
  ===> case … of x[p*q] { … case … of y[q] { … } }

This is materialised, in the simplifier, by the fact that every time we simplify
case alternatives with a continuation (the surrounded case (or more!)), we must
scale the entire case we are simplifying, by a scaling factor which can be
computed in the continuation (with function `contHoleScaling`).

Note [Floating single-alternative cases]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When rebuildCase2 finds a single-alternative case (after prepareAlts)
   case e of b { (# a, c #) -> let x1 = .. in ... let xn = .. in (# e1, e2 #) }
it does not return the case expression; instead it returns a FloatCase
  * floats:  [FloatCase e b (# a,c #) [a,c], x1 = .., ..., xn = ..]
  * result:  (# e1, e2 #)
This is done by rebuildSingleAltCase.

Why?  See (LF2) in Note [Using FloatBinds in SimplFloats].

We do not call mkCase when we build the FloatCase.  Instead, simplWrapFloats
calls mkCase when we eventually wrap the FloatCase around an expression, so we
still get case-merging, identity-case elimination, caseRules, etc.
See Note [Wrapping case-floats with mkCase] in GHC.Core.Opt.Simplify.Utils.
-}

------------------------------------
simplAltC :: SimplEnv -> Maybe OutExpr -> [AltCon] -> OutId
          -> BinderSwapDecision -> SimplCont -> InAlt
          -> SimplM OutAlt
-- Like simplAlt, but wraps the floats around the RHS
simplAltC env scrut' imposs_deflt_cons case_bndr' bndr_swap' cont' alt
  = do { (con, bs, floats, rhs) <- simplAlt env scrut' imposs_deflt_cons
                                            case_bndr' bndr_swap' cont' alt
       ; rhs' <- simplWrapFloats (seMode env) floats rhs (contResultType cont')
       ; return (Alt con bs rhs') }

simplAlt :: SimplEnv
         -> Maybe OutExpr       -- The scrutinee
         -> [AltCon]            -- These constructors can't be present when
                                -- matching the DEFAULT alternative
         -> OutId               -- The case binder `bndr`
         -> BinderSwapDecision  -- DoBinderSwap v co <==> scrut = Just (v |> co),
                                --           add unfolding `v :-> bndr |> sym co`
         -> SimplCont
         -> InAlt
         -> SimplM (AltCon, [OutVar], SimplFloats, OutExpr)
         -- Returns the simplified alternative, in pieces
         -- The floats scope over the RHS only, and may mention the
         -- binders of the alternative.  So the caller must either wrap
         -- them around the RHS (simplAltC), or put them after a case-float
         -- that binds the binders (rebuildSingleAltCase)

simplAlt env _scrut' imposs_deflt_cons case_bndr' bndr_swap' cont' (Alt DEFAULT bndrs rhs)
  = assert (null bndrs) $
    do  { let env' = addDefaultUnfoldings env case_bndr' bndr_swap' imposs_deflt_cons
        ; (floats, rhs') <- simplExprF env' rhs cont'
        ; return (DEFAULT, [], floats, rhs') }

simplAlt env _scrut' _ case_bndr' bndr_swap' cont' (Alt lit_alt@(LitAlt {}) bndrs rhs)
  = assert (null bndrs) $
    do  { let env' = addAltUnfoldings env case_bndr' bndr_swap' lit_alt []
        ; (floats, rhs') <- simplExprF env' rhs cont'
        ; return (lit_alt, [], floats, rhs') }

simplAlt env scrut' _ case_bndr' bndr_swap' cont' (Alt data_alt@(DataAlt con) vs rhs)
  = do  { -- See Note [Adding evaluatedness info to pattern-bound variables]
          -- and Note [DataAlt occ info]
        ; let vs_with_info = adjustFieldsIdInfo scrut' case_bndr' bndr_swap' con vs
        ; (env', vs') <- simplBinders env vs_with_info
          -- Adjust evaluated-ness and occ-info flags before `simplBinders`
          -- because the latter extends the in-scope set, which propagates this
          -- adjusted info to use sites.

        ; let env'' = addAltUnfoldings env' case_bndr' bndr_swap' data_alt vs'
        ; (floats, rhs') <- simplExprF env'' rhs cont'
        ; return (data_alt, vs', floats, rhs') }

{- Note [Adding evaluatedness info to pattern-bound variables]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
addEvals records the evaluated-ness of the bound variables of
a case pattern.  This is *important*.  Consider

     data T = T !Int !Int

     case x of { T a b -> T (a+1) b }

We really must record that b is already evaluated so that we don't
go and re-evaluate it when constructing the result.
See Note [Strict fields in Core] in GHC.Core.

NB: simplLamBndrs preserves this eval info

In addition to handling data constructor fields with !s, addEvals
also records the fact that the result of seq# is always in WHNF.
See Note [seq# magic] in GHC.Builtin.WiredIn.Ids.  Example (#15226):

  case seq# v s of
    (# s', v' #) -> E

we want the compiler to be aware that v' is in WHNF in E.

Open problem: we don't record that v itself is in WHNF (and we can't
do it here).  The right thing is to do some kind of binder-swap;
see #15226 for discussion.
-}

adjustFieldsIdInfo :: Maybe OutExpr -> OutId -> BinderSwapDecision
                   -> DataCon -> [InBndr] -> [InBndr]
-- See Note [Adding evaluatedness info to pattern-bound variables]
-- and Note [DataAlt occ info]
--
-- This can be a hot path in the compiler (e.g. T9233 which has a large strict record)
-- Hence
--   (a) we build the result list strictly: it is consumed in full right away,
--       so thunks for the elements or the spine are pure waste
--   (b) we update each field binder's IdInfo at most once
--   (c) we leave alone a field binder that is dead and will stay dead
--       (see `fieldOccInfoStable`); its evaluated-ness is irrelevant
adjustFieldsIdInfo scrut case_bndr bndr_swap con vs

  -- Deal with seq# applications
  -- See (SEQ3) in Note [seq# magic] in GHC.Builtin.WiredIn.Ids
  --   case (seq# a b) of (# _, x' #) ->  ....
  -- we can mark x' as evaluated
  | Just scr <- scrut
  , isUnboxedTupleDataCon con
    -- Use stripNArgs rather than collectArgsTicks to avoid building
    -- a list of arguments only to throw it away immediately.
  , Just (Var f) <- stripNArgs 4 scr
  , f `hasKey` seqHashKey
  = go vs [topDmd, evalDmd]   -- seq# returns an evaluated x

  -- We could have a short-cut for when occ_stable is True (uncommon),
  -- and the data construtor has no bangs (common)
  -- General case
  | otherwise
  = go vs wkr_dmds
  where
    -- The demand signature of the worker has a strict demand for exactly the
    -- strict (banged) fields; one demand for each value argument, /including/
    -- existential CoVars.  See GHC.Types.Id.Make.mkDataConWorkId.
    --
    -- An /unlifted/ field has a lazy demand, and hence won't be marked as
    -- evaluated: doing so gains nothing.  This matters only a little:
    -- `interestingArg` says `EvaldArg` for OtherCon[], which attracts no
    -- discount, but can tip the balance for a small function; see (IA2) in
    -- Note [Interesting arguments] in GHC.Core.Opt.Simplify.Utils.
    -- (compiler/perf/T19695 is an example of this delicacy)
    --
    -- We could use `dataConRepArgCbvInfos`, but that has ArgCbv for unlifted
    DmdSig (DmdType _ wkr_dmds) = idDmdSig (dataConWorkId con)
    occ_stable = fieldOccInfoStable case_bndr bndr_swap

    go :: [Var] -> [Demand] -> [Var]
    -- This loop works strictly because the result is always consumed strictly
    go (v:vs') dmds
      | isTyVar v       = let !vs'' = go vs' dmds in v : vs''
      | (d:ds') <- dmds = let !v'   = adjust d v
                              !vs'' = go vs' ds'
                          in v' : vs''
    go []  [] = []
    go vs' ds = pprPanic "Simplify.adjustFieldsIdInfo" (ppr con $$ ppr vs $$ ppr vs' $$ ppr ds)

    -- Set evaluated-ness (if dmd is strict) and zap occ-info
    -- (if not occ_stable), with at most one IdInfo update
    adjust :: Demand -> Id -> Id
    adjust dmd v
      = case isStrDataConDmd dmd of
          True  | occ_stable -> if isDeadBinder v then nop v else set_evald v
                | otherwise  -> set_evald_zap_occ v
          False | occ_stable -> nop v
                | otherwise  -> zap_occ v

    -- The four different possibilities; each modifies the IdInfo once
    -- EvaldUnfolding: see (LU2) in Note [Case-local unfoldings]
    --                 in GHC.Core
    nop               v = v
    set_evald         v = v `setIdUnfolding` EvaldUnfolding
    zap_occ           v = zapIdOccInfo v
    set_evald_zap_occ v = modifyIdInfo (\info -> info `setUnfoldingInfo` EvaldUnfolding
                                                      `setOccInfo`       noOccInfo) v

fieldOccInfoStable :: OutId -> BinderSwapDecision -> Bool
-- True <=> the occ-info on the field binders of a DataAlt remains valid;
-- in particular a dead field binder will stay dead.
-- False <=> we must zap the field binders' occ-info.
-- See Note [DataAlt occ info]
fieldOccInfoStable case_bndr bndr_swap
  | not (isDeadBinder case_bndr) = False  -- (1) in the Note: If the case binder is alive,
                                          -- the field binders might come back alive
  | DoBinderSwap{} <- bndr_swap  = False  -- (2) in the Note: If binder swap might take place,
                                          -- the case binder might come back alive
  | otherwise                    = True   -- Otherwise the field binders stay dead

addDefaultUnfoldings :: SimplEnv -> OutId -> BinderSwapDecision -> [AltCon] -> SimplEnv
addDefaultUnfoldings env case_bndr bndr_swap imposs_deflt_cons
  = env2
  where
    unf = mkOtherCon imposs_deflt_cons
          -- Record the constructors that the case-binder *can't* be.
    env1 = addBinderUnfolding env case_bndr unf
    env2 | DoBinderSwap v _mco <- bndr_swap
         = addBinderUnfolding env1 v unf
         | otherwise = env1


addAltUnfoldings :: SimplEnv -> OutId -> BinderSwapDecision
                 -> AltCon -> [OutVar] -> SimplEnv
addAltUnfoldings env case_bndr bndr_swap con bndrs
  = env2
  where
    -- Add unfolding for case_bndr
    -- See #28164
    env1 | seCaseCase env || null bndrs
         = addBinderUnfolding env case_bndr con_app_unf
         | otherwise
         = env

    -- See Note [Add unfolding for scrutinee]
    -- e.g. case (x |> co) of K a b -> blah
    --      We add to `x` the unfolding  (K a b |> sym co)
    env2 | DoBinderSwap v mco <- bndr_swap
         = addBinderUnfolding env1 v $
              if isReflMCo mco  -- isReflMCo: avoid calling mk_simple_unf
              then con_app_unf  --            twice in the common case
              else mk_simple_unf (mkCastMCo con_app (mkSymMCo mco))

         | otherwise = env1

    -- Bind the case-binder to (con args)
    con_app_unf :: Unfolding
    con_app_unf = mk_simple_unf con_app

    con_app :: OutExpr
    con_app = case con of
          DEFAULT     -> pprPanic "addAltUnfoldings" (ppr case_bndr)
          LitAlt lit  -> Lit lit
          DataAlt con -> mkConApp2 con inst_tys bndrs
            where
              inst_tys = tyConAppArgs (idType case_bndr)

    -- Force the opts, so that the whole SimplEnv isn't retained
    !opts = seUnfoldingOpts env
    mk_simple_unf = mkCaseAltUnfolding opts

addBinderUnfolding :: SimplEnv -> Id -> Unfolding -> SimplEnv
addBinderUnfolding env bndr unf
  | debugIsOn, Just tmpl <- maybeUnfoldingTemplate unf
  = warnPprTrace (not (eqType (idType bndr) (exprType tmpl)))
          "unfolding type mismatch"
          (ppr bndr $$ ppr (idType bndr) $$ ppr tmpl $$ ppr (exprType tmpl)) $
          modifyInScope env (bndr `setIdUnfolding` unf)

  | otherwise
  = modifyInScope env (bndr `setIdUnfolding` unf)

zapBndrOccInfo :: Bool -> Id -> Id
-- ^ Consider:
-- > case e of e' { (a,b) -> rhs }
--
-- We bind @e'@ to @(a,b)@ in @rhs@. If @e'@ is not dead,
-- then we must zap the deadness info on @a@ and @b@.
zapBndrOccInfo keep_occ_info pat_id
  | keep_occ_info = pat_id
  | otherwise     = zapIdOccInfo pat_id


data SimplAltFlag
  = SAF_In   -- The case alternatives are InAlts, to be simplified in the
             -- (substitution of the) SimplEnv
  | SAF_Out  -- The case alternatives are OutAlts, already simplified, with
             -- an empty substitution.  Their binders are /not/ in the in-scope
             -- set, so the continuation must not be pushed into them.
             -- See Note [Rebuilding a case with simplified alternatives]

mkAltEnv :: SimplEnvIS -> StaticEnv -> (SimplAltFlag, SimplEnv)
mkAltEnv env (Simplified {})   = (SAF_Out, env)
mkAltEnv env (UnSimplified se) = (SAF_In,  se`setInScopeFromE` env)

{- Note [Rebuilding a case with simplified alternatives]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose we do this:
  rebuild env scrut (Select { sc_env = Unsimplified
                            , sc_alts = [Just x -> rhs], sc_cont = cont })
Then we want to simplify `rhs` pushing `cont` into it.  All fine.

But suppose the Select is already Simplified, thus:
  rebuild env scrut (Select { sc_env = Simplified    <==== HERE
                            , sc_alts = [Just x -> rhs], sc_cont = cont })
Then we must /not/ naively push `cont` into `rhs`, lest `cont` mention
a variable whose unique is the same as x's -- then it's be captured!
At very least we'd have to clone `x` and substitute; or we could do a
complete re-simplify of `rhs`.  So knowing that the Select is already
simplified has not helped us.

What we actually do is /not/ push `cont` inside at all, just wrap
(case e of Just x -> rhs) in `cont` and leave it for the next iteration of
the Simplifier.  This is fine because today `cont` is always Stop:
only `mkDupableCont` makes Select with sc_env=Simplified, and it always
has a Stop contintuaion.

This "just rebuild a simplified Select" story is implemented in the `SAF_Out`
case of `rebuildCase2`.

Note [Case binder evaluated-ness]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We pin on a (OtherCon []) unfolding to the case-binder of a Case,
even though it'll be over-ridden in every case alternative with a more
informative unfolding.  Why?  Because suppose a later, less clever, pass
simply replaces all occurrences of the case binder with the binder itself;
then Lint may complain about the let-can-float invariant.  Example
    case e of b { DEFAULT -> let v = reallyUnsafePtrEquality# b y in ....
                ; K       -> blah }

The let-can-float invariant requires that y is evaluated in the call to
reallyUnsafePtrEquality#, which it is.  But we still want that to be true if we
propagate binders to occurrences.

This showed up in #13027.

Note [Add unfolding for scrutinee]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In general it's unlikely that a variable scrutinee will appear
in the case alternatives   case x of { ...x unlikely to appear... }
because the binder-swap in OccurAnal has got rid of all such occurrences
See Note [Binder swap] in "GHC.Core.Opt.OccurAnal".

BUT it is still VERY IMPORTANT to add a suitable unfolding for a
variable scrutinee, in simplAlt.  Here's why
   case x of y
     (a,b) -> case b of c
                I# v -> ...(f y)...
There is no occurrence of 'b' in the (...(f y)...).  But y gets
the unfolding (a,b), and *that* mentions b.  If f has a RULE
    RULE f (p, I# q) = ...
we want that rule to match, so we must extend the in-scope env with a
suitable unfolding for 'y'.  It's *essential* for rule matching; but
it's also good for case-elimination -- suppose that 'f' was inlined
and did multi-level case analysis, then we'd solve it in one
simplifier sweep instead of two.

HOWEVER, given
  case x of y { Just a -> r1; Nothing -> r2 }
we do not want to add the unfolding x -> y to 'x', which might seem cool,
since 'y' itself has different unfoldings in r1 and r2.  Reason: if we
did that, we'd have to zap y's deadness info and that is a very useful
piece of information.

So instead we add the unfolding x -> Just a, and x -> Nothing in the
respective RHSs.

Since this transformation is tantamount to a binder swap, we use
GHC.Core.Opt.OccurAnal.scrutOkForBinderSwap to do the check.

Exactly the same issue arises in GHC.Core.Opt.SpecConstr;
see Note [Add scrutinee to ValueEnv too] in GHC.Core.Opt.SpecConstr


************************************************************************
*                                                                      *
\subsection{Known constructor}
*                                                                      *
************************************************************************

We are a bit careful with occurrence info.  Here's an example

        (\x* -> case x of (a*, b) -> f a) (h v, e)

where the * means "occurs once".  This effectively becomes
        case (h v, e) of (a*, b) -> f a)
and then
        let a* = h v; b = e in f a
and then
        f (h v)

All this should happen in one sweep.

Note [FloatBinds from constructor wrappers]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
exprIsConApp_maybe may return FloatBinds, e.g. coming from a constructor
wrapper (as in Note [exprIsConApp_maybe on data constructors with wrappers]),
or from looking through lets and single-alternative cases in the scrutinee.
These floats scope over the result of case-of-known-constructor.

Since the Simplifier's floats can contain case-floats as well as let-floats
(see Note [Using FloatBinds in SimplFloats] in GHC.Core.Opt.Simplify.Env),
we simply add them to the SimplFloats, outside the floats from simplifying the
alternative; see knownConCase_maybe.  We do not wrap them around the result,
because then a subsequent case-of-known-constructor on the result would have to
walk through them all over again, which can be quadratic (#27737).

Given data T = MkT !Bool, this allows us to simplify
case $WMkT b of { MkT x -> f x }
to
case b of { b' -> f b' }.
-}

knownConCase_maybe :: SimplEnv
                   -> OutExpr          -- Scrutinee
                   -> InId             -- Case binder
                   -> [InAlt]          -- Alternatives (increasing order)
                   -> SimplCont
                   -> Maybe (SimplM (SimplFloats, OutExpr))
-- Case-of-known-constructor: returns Just if the scrutinee is a literal
-- or (via exprIsConApp_maybe) a constructor application
knownConCase_maybe env scrut case_bndr alts cont
  | Lit lit <- scrut    -- No need for same treatment as constructors
                        -- because literals are inlined more vigorously
  , not (litIsLifted lit)
  = Just $
    do  { tick (KnownBranch case_bndr)
        ; case findAlt (LitAlt lit) alts of
            Nothing             -> missingAlt env case_bndr alts cont
            Just (Alt _ bs rhs) -> simpl_rhs env scrut bs rhs }

  | Just (in_scope', wfloats, con, ty_args, other_args)
      <- exprIsConApp_maybe (getUnfoldingInRuleMatch env) scrut
        -- Works when the scrutinee is a variable with a known unfolding
        -- as well as when it's an explicit constructor application
  , let env0 = setInScopeSet env in_scope'
        -- case_bndr_rhs: see Note [Do not duplicate constructor applications]
        case_bndr_rhs | exprIsTrivial scrut = scrut
                      | otherwise           = con_app
        con_app = Var (dataConWorkId con) `mkTyApps` ty_args
                                          `mkApps`   other_args
  , isDeadBinder case_bndr
    || definitelyLiftedType (idType case_bndr)
    || exprOkForSpeculation case_bndr_rhs
        -- We are going to let-bind case_bndr to case_bndr_rhs, so the
        --   latter must satisfy the let-can-float invariant;
        --   see Note [knownCon and the let-can-float invariant]
        -- We use definitelyLiftedType in case (idType case_bndr) is rep-poly;
        --    see Note [Dark corner with representation polymorphism]
  = Just $
    do  { tick (KnownBranch case_bndr)
          -- The wfloats scope over the result
          -- See Note [FloatBinds from constructor wrappers]
        ; addFloatBinds hole_scaling wfloats $
          case findAlt (DataAlt con) alts of
            Nothing                   -> missingAlt env0 case_bndr alts cont
            Just (Alt DEFAULT bs rhs) -> simpl_rhs env0 case_bndr_rhs bs rhs
            Just (Alt _       bs rhs) -> knownCon env0 scrut con other_args
                                                  case_bndr bs rhs cont }
  | otherwise
  = Nothing
  where
    simpl_rhs env case_bndr_rhs bs rhs
      | assert (null bs) $
        isDeadBinder case_bndr
      = -- Discard the scrutinee entirely and return rhs
        -- The scrutinee is a literal or a constructor application,
        -- and `wfloats` evaluates any strict fields.
        simplExprF env rhs cont

      | otherwise
      = -- Let-bind case_bndr = case_bndr_rhs (via simplAuxBind),
        -- and return rhs. We know that `case_bndr_rhs` satisfies the let-can-float
        -- invariant, becuase of the needsCaseBinding guard above.
        -- See Note [knownCon and the let-can-float invariant]
        do { (floats1, env') <- simplAuxBind env case_bndr case_bndr_rhs
           ; (floats2, expr') <- simplExprF env' rhs cont
           ; return (floats1 `addFloats` floats2, expr') }

    hole_scaling = idMult case_bndr `mkMultMul` contHoleScaling cont
     -- See Note [Scaling in case-of-case]
     -- This is the contHoleScaling of the original Select continuation
     -- We are in the following situation
     --   case[p] case[q] u of { D x -> C v } of { C x -> w }
     -- And we are producing case[??] u of { D x -> w[x\v]}
     --
     -- What should the multiplicity `??` be? In order to preserve the usage of
     -- variables in `u`, it needs to be `pq`.
     --
     -- As an illustration, consider the following
     --   case[Many] case[1] of { C x -> C x } of { C x -> (x, x) }
     -- Where C :: A %1 -> T is linear
     -- If we were to produce a case[1], like the inner case, we would get
     --   case[1] of { C x -> (x, x) }
     -- Which is ill-typed with respect to linearity. So it needs to be a
     -- case[Many].

addFloatBinds :: Mult -> FloatBinds
              -> SimplM (SimplFloats, a) -> SimplM (SimplFloats, a)
-- (addFloatBinds scaling fbs thing_inside) adds `fbs` outside the floats
-- returned by `thing_inside`.  The `scaling` is the multiplicity of the
-- continuation hole, by which case-floats are scaled, because they now
-- scope over that continuation: see Note [Scaling in case-of-case].
-- Let floats do not need this treatment
addFloatBinds scaling fbs thing_inside
  | isEmptyFloatBinds fbs     -- Short cut
  = thing_inside
  | otherwise
  = do { (floats, res) <- thing_inside
       ; return (fmap scale_float fbs `addFloatBindsF` floats, res) }
  where
    scale_float (FloatCase scrut b con vars) = FloatCase scrut (scale_id b)
                                                         con (map scale_id vars)
    scale_float flt                          = flt

    scale_id id = scaleVarBy scaling id


knownCon :: SimplEnv
         -> OutExpr                                  -- The scrutinee
         -> DataCon -> [OutExpr]                     -- The scrutinee (in pieces)
         -> InId -> [InBndr] -> InExpr  -- The alternative
         -> SimplCont
         -> SimplM (SimplFloats, OutExpr)
-- We do not pass SimplAltFlag to knownCon because we really do want
-- to simplify the RHS, with the new knowledge about the case-simplification
knownCon env scrut dc dc_args case_bndr alt_bndrs rhs cont
  = do  { (floats1, env1)  <- bind_args env alt_bndrs dc_args
        ; (floats2, env2)  <- bind_case_bndr env1
        ; (floats3, expr') <- simplExprF env2 rhs cont
        ; return (floats1 `addFloats` floats2 `addFloats` floats3, expr') }
  where
    zap_occ = zapBndrOccInfo (isDeadBinder case_bndr)    -- case_bndr is an InId

                  -- Ugh!
    bind_args env' [] _  = return (emptyFloats env', env')

    bind_args env' (b:bs') (Type ty : args)
      = assert (isTyVar b )
        bind_args (extendTvSubst env' b ty) bs' args

    bind_args env' (b:bs') (Coercion co : args)
      = assert (isCoVar b )
        bind_args (extendCvSubst env' b co) bs' args

    bind_args env' (b:bs') (arg : args)
      = assert (isId b) $
        do { let b' = zap_occ b
             -- zap_occ: the binder might be "dead", because it doesn't
             -- occur in the RHS; and simplAuxBind may therefore discard it.
             -- Nevertheless we must keep it if the case-binder is alive,
             -- because it may be used in the con_app.  See Note [knownCon occ info]
           ; (floats1, env2) <- simplAuxBind env' b' arg
                                -- arg satisfies let-can-float invariant
           ; (floats2, env3) <- bind_args env2 bs' args
           ; return (floats1 `addFloats` floats2, env3) }

    bind_args _ _ _ =
      pprPanic "bind_args" $ ppr dc $$ ppr alt_bndrs $$ ppr dc_args $$
                             text "scrut:" <+> ppr scrut

       -- It's useful to bind case_bndr to scrut, rather than to a fresh
       -- binding      x = Con arg1 .. argn
       -- because very often the scrut is a variable, so we avoid
       -- creating, and then subsequently eliminating, a let-binding
       -- BUT, if scrut is a not a variable, we must be careful
       -- about duplicating the arg redexes; in that case, make
       -- a new con-app from the args
    con_app :: InExpr
    con_app = mkConApp2 dc (tyConAppArgs (idType case_bndr)) alt_bndrs

    bind_case_bndr env
      | exprIsTrivial scrut
      = -- See Note [Do not duplicate constructor applications]
        return ( emptyFloats env
               , extendIdSubst env case_bndr (DoneEx scrut NotJoinPoint))

      | Just env' <- preInlineLetUnconditionally env NotTopLevel case_bndr
                                                 con_app env
      = return (emptyFloats env', env')

      | otherwise
      = do { (env1, case_bndr1) <- simplNonRecBndr env case_bndr
           ; simplLazyBind NotTopLevel NonRecursive
                           (case_bndr,env) (case_bndr1,env1) (con_app,env) }
             -- con_app satisfies the let-can-float invariant: see
             -- Note [knownCon and the let-can-float invariant]

{- Note [knownCon and the let-can-float invariant]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider (#28389, T20749)
    type SP :: Type -> Type -> UnliftedType
    data SP a b = SP !a !b

    case SP x y of u { DEFAULT -> ...u...u... }

The scrutinee is a constructor application, so case-of-known-constructor
would like to eliminate the case, binding `u` with a `let`
    let u = SP x y in ...u...u...
But `u` has an unlifted type, so that `let` must satisfy the let-can-float
invariant (see GHC.Core): its RHS must be ok-for-speculation.  And (SP x y) is
/not/ ok-for-speculation if, say, `x` is lambda-bound: SP has strict fields, so
building (SP x y) evaluates `x`, which might diverge.  So we must not make that
`let` (doing so trigged #28389)

Hence the guard in `knownConCase_maybe`.  We decline to do
case-of-known-constructor at all if
  * the case binder is alive, so we must bind it; and
  * the expression to which we would bind it, `case_bndr_rhs`, does not
    satisfy the let-can-float invariant: that is, the case binder is not
    definitely lifted, and `case_bndr_rhs` is not ok-for-speculation.
    (This is `needsCaseBinding`, except that we use `definitelyLiftedType`
    because the type might be representation-polymorphic; see
    Note [Dark corner with representation polymorphism].)

Wrinkles

(KLF0) We test `case_bndr_rhs`, built from the result of `exprIsConApp_maybe`,
  not the original scrutinee.  That matters.  For a strict field,
  `exprIsConApp_maybe` returns the argument unchanged if it is a value;
  otherwise it returns a fresh case binder, with a FloatCase to evaluate the
  argument (see (SFC2) in Note [Strict fields in Core] in GHC.Core).  E.g.
      exprIsConApp_maybe (SP x y) = Just ([case x of x' {DEFAULT->}], SP, [x',y])
  Now
   - (SP x' y) is not ok-for-speculation, because x' is a case binder; see
     Note [exprOkForSpeculation and evaluated variables] in GHC.Core.Utils.
     So we decline.
   - But (SP a b), where `a` and `b` are let-bound to values (or are
     themselves values), /is/ ok-for-speculation, and it stays that way when
     `simplLazyBind` ANF-ises it.  So we fire, binding  u = SP a b.

(KLF1) The test does not depend on whether the alternative is DEFAULT or
  (SP a b).  We could, for the latter, bind `a` and `b`, and leave a case
     case SP x y of u { DEFAULT -> ... }
  but `prepareAlts` would refine that DEFAULT back to (SP _ _), and round we
  would go again.  Simpler just to leave the case alone.  The (small) cost
  is that `a` and `b` stay bound by the pattern, rather than being
  replaced by `x` and `y`.

(KLF2) If the case binder is dead, there is nothing to bind, and we can fire,
  discarding the scrutinee altogether: it is a constructor application, and
  the `wfloats` returned by `exprIsConApp_maybe` evaluate its strict fields.
  But we must not use `simplAuxBind` to discard it (see `simpl_rhs`), because
  of (KLF3).

(KLF3) `simplAuxBind` has a precondition that the RHS satisfies the
  let-can-float invariant, and checks it with an assertion.  The precondition
  applies even if the binder is dead, when `simplAuxBind` discards the RHS:
  we would not want to discard (foo 77 :: Int#) if it might diverge.
-}

-------------------
missingAlt :: SimplEnv -> Id -> [InAlt] -> SimplCont
           -> SimplM (SimplFloats, OutExpr)
                -- This isn't strictly an error, although it is unusual.
                -- It's possible that the simplifier might "see" that
                -- an inner case has no accessible alternatives before
                -- it "sees" that the entire branch of an outer case is
                -- inaccessible.  So we simply put an error case here instead.
missingAlt env case_bndr _ cont
  = warnPprTrace True "missingAlt" (ppr case_bndr) $
    -- See Note [Avoiding space leaks in OutType]
    let cont_ty = contResultType cont
    in seqType cont_ty `seq`
       return (emptyFloats env, mkImpossibleExpr cont_ty "Simplify.Iteration.missingAlt")

{-
************************************************************************
*                                                                      *
\subsection{Duplicating continuations}
*                                                                      *
************************************************************************

Consider
  let x* = case e of { True -> e1; False -> e2 }
  in b
where x* is a strict binding.  Then mkDupableCont will be given
the continuation
   case [] of { True -> e1; False -> e2 } ; let x* = [] in b ; stop
and will split it into
   dupable:      case [] of { True -> $j1; False -> $j2 } ; stop
   join floats:  $j1 = e1, $j2 = e2
   non_dupable:  let x* = [] in b; stop

Putting this back together would give
   let x* = let { $j1 = e1; $j2 = e2 } in
            case e of { True -> $j1; False -> $j2 }
   in b
(Of course we only do this if 'e' wants to duplicate that continuation.)
Note how important it is that the new join points wrap around the
inner expression, and not around the whole thing.

In contrast, any let-bindings introduced by mkDupableCont can wrap
around the entire thing.

Note [Bottom alternatives]
~~~~~~~~~~~~~~~~~~~~~~~~~~
When we have
     case (case x of { A -> error .. ; B -> e; C -> error ..)
       of alts
then we can just duplicate those alts because the A and C cases
will disappear immediately.  This is more direct than creating
join points and inlining them away.  See #4930.

Note [Trimming the continuation for bottoming functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose
   f :: Int -> Int -> Int
   f x = error "urk"

   foo = f 3 4

f's demand signature say "after one arg I return bottom".  We can drop
the remaining arguments, thus

   foo = case f 3 of {}

This trimming can also be done with other continuations:
   * case (error "hello") of { ... }
   * f (error "Hello") where f is strict
   etc

We implement the trimming in three parts:

(TC1) In `mkArgInfo`, for a bottoming function, we use its `DmdType` as the
  `RemainingArgDmds`. It has a finite list of argument demands (in the example
  above, just one), and a divergence that `isDeadEndDiv`.

  For comparison, note that, for non-bottoming functions, the divergence is
  not `isDeadEndDiv`, so `splitArgDmd` yields `topDmd` once the argument
  demands run out.

(TC2) In `rebuildCall`, when `splitArgDmd` returns Nothing we discard the
  remaining continuation.

  After discarding the continuation, the types might not match, in which case
  we leave behind a (case <hole> of {}) wrapper.  See the call to `mkBottomCont`.

(TC3) In `mkDupableContWithDmds`, we similarly discard the continuation when
  `splitArgDmd` returns Nothing.

(TC4) An empty case (case e of {}) says that `e` diverges, so its continuation
  is dead too.  So in `simplExprF1` we simplify (case e of {}) in continuation K
  by simplifying `e` in continuation (Select [] (contStop K)), discarding K.
  The result is (case e' of {}) :: res_ty, where `res_ty` is the result type
  of K; that's fine because an empty case can have any type.

  This establishes the invariant on `Select` that if `sc_alts` is empty,
  `sc_cont` is a Stop; `mkBottomCont` and `mkDupableContWithDmds` maintain it
  too.
  Otherwise, with (Select [] K) for a big K:
    * (COC-EMPTY) in Note [sm_case_case: switching off case continuations] would
      push (Select [] K) into the branches of an inner case, even in the gentle phase;
    * `altsWouldDup` would not make it dupable if those branches are bottoming,
      because it expects their continuations to be trimmed;
    * but `mkBottomCont` would not trim it, because `contIsTrivial` says that
      (Select [] K) is trivial.
  So K would be duplicated in every branch.  Test: T22439k.
-}

--------------------
mkDupableCaseCont :: SimplEnvIS -> [InAlt] -> SimplCont
                  -> SimplM ( SimplFloats  -- Join points (if any)
                            , SimplEnvIS   -- Use this for the alts
                            , SimplCont)
mkDupableCaseCont env alts cont
  | altsWouldDup alts
  = do { (floats, cont) <- mkDupableCont env cont
       ; let env' = bumpCaseDepth $
                    env `setInScopeFromF` floats
       ; return (floats, env', cont) }
  | otherwise
  = return (emptyFloats env, env, cont)

altsWouldDup :: [InAlt] -> Bool
-- True iff strictly > 1 non-bottom alternative
-- A bottoming alternative will discard the (possibly large) continuation
-- but if there is only one non-bottoming alternative no duplication can occur
altsWouldDup []  = False        -- See Note [Bottom alternatives]
altsWouldDup [_] = False
altsWouldDup (alt:alts)
  | is_bot_alt alt = altsWouldDup alts
  | otherwise      = not (all is_bot_alt alts)
    -- otherwise case: first alt is non-bot, so all the rest must be bot
  where
    is_bot_alt (Alt _ _ rhs) = exprIsDeadEnd rhs

-------------------------
mkDupableCont :: SimplEnvIS
              -> SimplCont
              -> SimplM ( SimplFloats  -- Incoming SimplEnv augmented with
                                       --   extra let/join-floats and in-scope variables
                        , SimplCont)   -- dup_cont: duplicable continuation
mkDupableCont env cont
  = mkDupableContWithDmds (zapSubstEnv env) nopDmdType cont

mkDupableContWithDmds
   :: SimplEnvIS -> RemainingArgDmds
   -> SimplCont -> SimplM ( SimplFloats, SimplCont)

mkDupableContWithDmds env remaining_dmds cont
  -- Check the invariant
  | assertPpr (checkSimplEnvIS env) (pprBadSimplEnvIS env) False
  = pprPanic "mkDupableContWithDmds" empty

  | contIsDupable cont
  = return (emptyFloats env, cont)

  -- No more demands => function is definitely bottom
  --                 => simply trim the continuation
  -- c.f. the null-demands case in `rebuildCall`
  -- See (TC3) in Note [Trimming the continuation for bottoming functions]
  | Nothing <- splitArgDmd remaining_dmds
  = return (emptyFloats env, mkBottomCont cont)

mkDupableContWithDmds _ _ (Stop {}) = panic "mkDupableCont"     -- Handled by previous eqn

mkDupableContWithDmds env dmds (CastIt { sc_co = co, sc_opt = opt, sc_cont = cont })
  = do  { (floats, cont') <- mkDupableContWithDmds env dmds cont
        ; return (floats, CastIt { sc_co = optOutCoercion env co opt
                                 , sc_opt = True, sc_cont = cont' }) }
                 -- optOutCoercion: see Note [Avoid re-simplifying coercions]

-- Duplicating ticks for now, not sure if this is good or not
mkDupableContWithDmds env dmds (TickIt t cont)
  = do  { (floats, cont') <- mkDupableContWithDmds env dmds cont
        ; return (floats, TickIt t cont') }

mkDupableContWithDmds env _
     cont1@(StrictBind { sc_bndr = bndr, sc_body = body, sc_from = from_what
                       , sc_env = se, sc_cont = cont})
-- See (SB2) in Note [StrictBind]
-- K[ let x = <> in b ]  -->   join j x = K[ b ]
--                             j <>
  = do { let sb_env = case se of
                         UnSimplified static_env -> static_env `setInScopeFromE` env
                         Simplified {} -> pprPanic "mkDupableContWithDmds" (ppr se $$ ppr cont1)
                            -- The contIsDupable caught the OkDup case, and
                            -- we never build a StrictBind with a NoDup in it.

       -- A lambda binder may have only occurrence and demand info;
       -- see (SB3) in Note [StrictBind]
       ; let lam_bndr = mkLamBndrFromLetBndr bndr
       ; (sb_env1, bndr')      <- simplBinder sb_env lam_bndr
       ; (floats1, join_inner) <- simplNonRecBody sb_env1 from_what body cont
          -- No need to use mkDupableCont before simplNonRecBody; we
          -- use cont once here, and then share the result if necessary

       ; let res_ty = contResultType cont
       ; join_body <- simplWrapFloats (seMode env) floats1 join_inner res_ty

       -- bndr' is about to become a lambda binder, so it must have suitable
       -- IdInfo; simplNonRecE ensures this.  See Note [Core binder IdInfo invariants]
       ; assertPpr (lamBndrInfoOK bndr') (ppr bndr' $$ ppr (idInfo bndr')) $
         mkDupableStrictBind env bndr' join_body res_ty }

mkDupableContWithDmds env _
    (StrictArg { sc_fun = fun, sc_cont = cont
               , sc_fun_ty = fun_ty })
  -- NB: sc_dup /= OkToDup; that is caught earlier by contIsDupable
  | ArgInfo { ai_dmds = fun_dmds, ai_args = args } <- fun
       -- A SimpleArgInfo (data constructor workers and wrappers) always uses
       -- Plan B: see (DJ4) in Note [Duplicating join points]
  , thumbsUpPlanA cont
  = -- Use Plan A of Note [Duplicating StrictArg]
--    pprTrace "Using plan A" (ppr (ai_fun_id fun) $$ text "args" <+> ppr (ai_args fun) $$ text "cont" <+> ppr cont) $
    do { let dmds = case splitArgDmd fun_dmds of
                       Just (_, dmds) -> dmds
                       Nothing -> pprPanic "mkDupableContWithDmds" (ppr fun)
                          -- See Invariant of StrictArg
       ; (floats1, cont')  <- mkDupableContWithDmds env dmds cont
                              -- Use the demands from the function to add the right
                              -- demand info on any bindings we make for further args
       ; (floats_s, args') <- mapAndUnzipM (makeTrivialArg env) args
       ; return ( foldl' addLetFloats floats1 floats_s
                , StrictArg { sc_fun = fun { ai_args = args' }
                            , sc_cont = cont'
                            , sc_fun_ty = fun_ty
                            , sc_dup = OkDup} ) }

  | otherwise
  = -- Use Plan B of Note [Duplicating StrictArg]
    --   K[ f a b <> ]   -->   join j x = K[ f a b x ]
    --                         j <>
    do { let rhs_ty       = contResultType cont
             (m,arg_ty,_) = splitFunTy fun_ty
       ; arg_bndr <- newId (fsLit "arg") m arg_ty
       ; let env' = env `addNewInScopeIds` [arg_bndr]
       ; (floats, join_rhs) <- rebuildCall env' (addValArgTo fun (Var arg_bndr) fun_ty) cont
       ; join_rhs' <- simplWrapFloats (seMode env) floats join_rhs rhs_ty
       ; mkDupableStrictBind env' arg_bndr join_rhs' rhs_ty }
  where
    thumbsUpPlanA (StrictArg {})               = False
    thumbsUpPlanA (StrictBind {})              = True
    thumbsUpPlanA (Stop {})                    = True
    thumbsUpPlanA (Select {})                  = True
    thumbsUpPlanA (CastIt { sc_cont = k })     = thumbsUpPlanA k
    thumbsUpPlanA (TickIt _ k)                 = thumbsUpPlanA k
    thumbsUpPlanA (ApplyToVal { sc_cont = k }) = thumbsUpPlanA k
    thumbsUpPlanA (ApplyToTy  { sc_cont = k }) = thumbsUpPlanA k

mkDupableContWithDmds env dmds
    (ApplyToTy { sc_cont = cont, sc_arg_ty = arg_ty, sc_hole_ty = hole_ty })
  = do  { (floats, cont') <- mkDupableContWithDmds env dmds cont
        ; return (floats, ApplyToTy { sc_cont = cont'
                                    , sc_arg_ty = arg_ty, sc_hole_ty = hole_ty }) }

mkDupableContWithDmds env dmds
    (ApplyToVal { sc_arg = arg, sc_cont = cont, sc_hole_ty = hole_ty })
  =     -- e.g.         [...hole...] (...arg...)
        --      ==>
        --              let a = ...arg...
        --              in [...hole...] a
        -- NB: sc_dup /= OkToDup; that is caught earlier by contIsDupable
    do  { let (dmd, cont_dmds) = case splitArgDmd dmds of
                Just prs -> prs
                Nothing  -> pprPanic "mkDupableContWithDmds:ApplyToVal" (ppr cont)
                -- We took care to handle bottoming demands at the start,
                -- ensuring this does not panic (#27261).
        ; (floats1, cont') <- mkDupableContWithDmds env cont_dmds cont
        ; let env' = env `setInScopeFromF` floats1
        ; arg' <- simplArg env' hole_ty arg
        ; (let_floats2, dup_arg)
             <- if small_enough_to_dup dmd arg'
                then return (nilOL, arg')  -- See Note [Duplicating small arguments]
                else makeTrivial env' NotTopLevel dmd (fsLit "karg") arg'
        ; let all_floats = floats1 `addLetFloats` let_floats2
        ; return ( all_floats
                 , ApplyToVal { sc_arg = DoneEx dup_arg NotJoinPoint, sc_dup = OkDup
                              , sc_cont = cont', sc_hole_ty = hole_ty }) }
  where
    -- See Note [Duplicating small arguments]
    small_enough_to_dup dmd arg
      = not (isStrUsedDmd dmd) && exprIsDupable (sePlatform env) arg

{- Note [Duplicating small arguments]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When mkDupableCont makes an (ApplyToVal arg) continuation duplicable, it
let-binds the argument,  karg = arg, and duplicates (ApplyToVal karg).  So
     (case x of { A -> f; B -> g }) arg
     ==>  let karg = arg in case x of { A -> f karg; B -> g karg }
But if `arg` is small, the very next Simplifier iteration will inline karg into
both branches (postInlineUnconditionally: lazy, one occurrence per branch, and
smallEnoughToInline), costing an entire extra iteration for nothing (T13056).
So we duplicate such an argument straight away if it is not strictly demanded
(a strict one costs no allocation, so there is nothing to gain by duplicating
it) and it is `exprIsDupable`.  That is not quite postInlineUnconditionally's
criterion (`smallEnoughToInline`), but it is much cheaper than building an
unfolding just to measure it, and getting it slightly wrong is harmless:
if we fail to duplicate, karg is inlined in the next iteration as before.
Duplication is work-safe because only one alternative is executed.
-}

mkDupableContWithDmds env _
    (Select { sc_bndr = case_bndr, sc_alts = alts, sc_env = se, sc_cont = cont })
  =     -- e.g.         (case [...hole...] of { pi -> ei })
        --      ===>
        --              let ji = \xij -> ei
        --              in case [...hole...] of { pi -> ji xij }
        -- NB: sc_dup /= OkToDup; that is caught earlier by contIsDupable
    do  { tick (CaseOfCase case_bndr)
        ; (floats, env1, alt_cont) <- mkDupableCaseCont env alts cont
                -- NB: We call mkDupableCaseCont here to make cont duplicable
                --     (if necessary, depending on the number of alts)
                -- And this is important: see Note [Fusing case continuations]

        ; let cont_scaling = contHoleScaling cont
              (_saf, alt_env) = mkAltEnv env1 se
              -- Usually we have SAF_In here; we simplify each alternative
              -- and bind it to a join point.
              -- We can't have `se=Simplified OkToDup` because that is caught earlier
              -- by `contIsDupable`.  The case `se= Simplified NoDup` never happens
              -- but is dealt with soundly by treating it like SAF_In

          -- See Note [Scaling in case-of-case]
        ; (alt_env1, case_bndr') <- simplNonRecBndr alt_env $
                                    scaleIdBy cont_scaling case_bndr

        ; alts' <- forM (scaleAltsBy cont_scaling alts) $
            simplAltC alt_env1 Nothing [] case_bndr' NoBinderSwap alt_cont
                -- Safe to say that there are no handled-cons for the DEFAULT case
                -- NB: simplBinder does not zap deadness occ-info, so
                -- a dead case_bndr' will still advertise its deadness
                -- This is really important because in
                --      case e of b { (# p,q #) -> ... }
                -- b is always dead, and indeed we are not allowed to bind b to (# p,q #),
                -- which might happen if e was an explicit unboxed pair and b wasn't marked dead.
                -- In the new alts we build, we have the new case binder, so it must retain
                -- its deadness.
        -- NB: we don't use alt_env further; it has the substEnv for
        --     the alternatives, and we don't want that

        ; (join_floats, alts'') <- mapAccumLM (mkDupableAlt env case_bndr')
                                              emptyJoinFloats alts'

        ; let all_floats = floats `addJoinFloats` join_floats
                           -- Note [Duplicated env]
        ; return (all_floats
                 , Select { sc_bndr = case_bndr', sc_alts = alts''
                          , sc_env  = Simplified OkDup
                          , sc_cont = mkBoringStop (contResultType cont) } ) }

mkDupableStrictBind :: SimplEnv -> OutId -> OutExpr -> OutType
                    -> SimplM (SimplFloats, SimplCont)
mkDupableStrictBind env arg_bndr join_rhs res_ty
  | uncondInlineJoin (seInlineConJoins env) join_rhs
     -- See point (DJ2) of Note [Duplicating join points]
  = return (emptyFloats env
           , StrictBind { sc_bndr = arg_bndr
                        , sc_body = join_rhs
                        , sc_env  = Simplified OkDup
                          -- See Note [StaticEnv] in GHC.Core.Opt.Simplify.Utils
                        , sc_from = FromLet
                        , sc_cont = mkBoringStop res_ty } )
  | otherwise
  = do { join_bndr0 <- newJoinId [arg_bndr] res_ty
       ; let join_lam  = Lam (setOneShotLambda arg_bndr) join_rhs
             join_bndr = join_bndr0 `setIdUnfolding` mkFreshJoinUnfolding join_lam
                         -- See Note [Do not inline join points at birth]
             arg_info = ArgInfo { ai_fun_id = join_bndr
                                , ai_rules  = [], ai_args = []
                                , ai_encl   = False, ai_dmds = nopDmdType
                                , ai_arg_cbvs = typeArgCbvInfos (idType join_bndr)
                                , ai_discs  = Inf.repeat 0 }
       ; return ( addJoinFloats (emptyFloats env) $
                  unitJoinFloat                   $
                  NonRec join_bndr join_lam
                , StrictArg { sc_dup    = OkDup
                            , sc_fun    = arg_info
                            , sc_fun_ty = idType join_bndr
                            , sc_cont   = mkBoringStop res_ty
                            } ) }

mkDupableAlt :: SimplEnv -> OutId
             -> JoinFloats -> OutAlt
             -> SimplM (JoinFloats, OutAlt)
mkDupableAlt env case_bndr jfloats (Alt con alt_bndrs alt_rhs_in)
  | uncondInlineJoin (seInlineConJoins env) alt_rhs_in
    -- See point (DJ2) of Note [Duplicating join points]
  = return (jfloats, Alt con alt_bndrs alt_rhs_in)

  | otherwise
  = do  { let rhs_ty'  = exprType alt_rhs_in

              -- The worker's demand signature is strict in exactly the
              -- strict (banged) fields; see adjustFieldsIdInfo
              bangs = case con of
                          DataAlt dc | DmdSig (DmdType _ dmds) <- idDmdSig (dataConWorkId dc)
                                     -> [ if isStrDataConDmd d then MarkedStrict
                                                               else NotMarkedStrict
                                        | d <- dmds ]
                          _          -> []

              abstracted_binders = abstract_binders alt_bndrs bangs

              abstract_binders :: [Var] -> [StrictnessMark] -> [(Id,StrictnessMark)]
              abstract_binders [] []
                -- Abstract over the case binder too if it's used.
                | isDeadBinder case_bndr  = []
                | otherwise               = [(case_bndr,MarkedStrict)]
              abstract_binders (alt_bndr:alt_bndrs) marks
                -- Abstract over all type variables just in case
                | isTyVar alt_bndr        = (alt_bndr,NotMarkedStrict) : abstract_binders alt_bndrs marks
              abstract_binders (alt_bndr:alt_bndrs) (mark:marks)
                -- The deadness info on the new Ids is preserved by simplBinders
                -- We don't abstract over dead ids here.
                | isDeadBinder alt_bndr   = abstract_binders alt_bndrs marks
                | otherwise               = (alt_bndr,mark) : abstract_binders alt_bndrs marks
              abstract_binders _ _ = pprPanic "abstrict_binders - failed to abstract" (ppr $ Alt con alt_bndrs alt_rhs_in)

              filtered_binders = map fst abstracted_binders
              -- We want to make any evaluated binder strict in the rhs.
              -- See Note [Call-by-value for worker args] (which also applies to join points)
              rhs_with_seqs = mkStrictFieldSeqs abstracted_binders alt_rhs_in

              final_args = varsToCoreExprs filtered_binders
                           -- Note [Join point abstraction]

                -- We make the lambdas into one-shot-lambdas.  The
                -- join point is sure to be applied at most once, and doing so
                -- prevents the body of the join point being floated out by
                -- the full laziness pass
              final_bndrs     = map one_shot filtered_binders
              one_shot v | isId v    = setOneShotLambda v
                         | otherwise = v

              -- No lambda binder has an unfolding, but (currently) case binders can,
              -- so we must zap them here.  But case binders never have a pragma,
              -- stable unfolding or RULES, so there is no need to zap those.
              -- See Note [Core binder IdInfo invariants] in GHC.Core
              join_rhs   = mkLams (map zapIdUnfolding final_bndrs) rhs_with_seqs

        ; join_bndr0 <- newJoinId filtered_binders rhs_ty'
        ; let join_bndr = join_bndr0 `setIdUnfolding` mkFreshJoinUnfolding join_rhs
                          -- See Note [Do not inline join points at birth]
              join_call = mkApps (Var join_bndr) final_args
              alt'      = Alt con alt_bndrs join_call

        ; return ( jfloats `addJoinFlts` unitJoinFloat (NonRec join_bndr join_rhs)
                 , alt') }
                -- See Note [Duplicated env]

{- Note [Do not inline join points at birth]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider this (#15360)

   case (case (case (case ...))) of
      Left x  -> e1
      Right y -> e2

We will make a join point for e1, e2, thus
    $j1a x = e1
    $j1b y = e2

Now those join point calls count as "duplicable" , so we feel free to duplicate
them into the loop nest.  And each of those calls are then subject to
callSiteInline, which might inline them, if e1, e2 are reasonably small.  Now,
if this applies recursive to the next `case` inwards, and so on, the net
effect is that we can get an exponential number of calls to $j1a and $j1b, and
an exponential number of inlinings (since each is done independently).

This hit #15360 (not a complicated program!) badly.  Our simple solution is this:
when a join point is born, we give it an unfolding with guidance (UnfJoin FreshJoin),
so it will not be inlined at its call sites, at least not in that pass.
See Note [Unfolding guidance for join points] in GHC.Core.  So we end up with
    $j1a x = e1
    $j1b y = e2
    $j2a x = ...$j1a ... $j1b...
    $j2b x = ...$j1a ... $j1b...
    ... and so on...

In the next iteration of the Simplifier we are into Note [Avoid inlining into
deeply nested cases] in Simplify.Inline, which is still a challenge.  But at
least we have a chance. If we inline at birth we never get that chance.

In the next iteration the Simplifier sees the join binding afresh, and
`simplLetUnfolding` gives it its proper guidance (see (JU1) for the exception).

Wrinkle

(JU1) It turns out that the same problem shows up in a different guise, via
      Note [Post-inline for single-use things] in Simplify.Utils.  I think
      we have something like
         case K (join $j x = <rhs> in jblah) of K y{OneOcc} -> blah
      where $j is a freshly-born join point.  After case-of-known-constructor
      wo we end up substituting (join $j x = <rhs> in jblah) for `y` in `blah`;
      and thus we re-simplify that join binding.  In test T15630 this results in
      massive duplication.

      So in `simplLetUnfolding` we spot this case: a freshly-born join point has
      not been through the occurrence analyser, and so has OccInfo of ManyOccs,
      whereas the occurrence analyser always gives a join point OneOcc (perhaps
      with many branches).  So in simplLetUnfolding we give a join point with
      ManyOccs a FreshJoin unfolding again; see `freshly_born_join_point`.

I can't quite articulate precisely why this is so important.  But it makes a
MASSIVE difference in T15630 (a fantastic test case); and at worst it'll merely
delay inlining join points by one simplifier iteration.

In effect (JU1) just extends this Note to occasions where we re-visit the same
join-point in the same Simplifier iteration.

Note [Fusing case continuations]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
It's important to fuse two successive case continuations when the
first has one alternative.  That's why we call prepareCaseCont here.
Consider this, which arises from thunk splitting (see Note [Thunk
splitting] in GHC.Core.Opt.WorkWrap):

      let
        x* = case (case v of {pn -> rn}) of
               I# a -> I# a
      in body

The simplifier will find
    (Var v) with continuation
            Select (pn -> rn) (
            Select [I# a -> I# a] (
            StrictBind body Stop))

So we'll call mkDupableCont on
   Select [I# a -> I# a] (StrictBind body Stop)
There is just one alternative in the first Select, so we want to
simplify the rhs (I# a) with continuation (StrictBind body Stop)
Supposing that body is big, we end up with
          let $j a = <let x = I# a in body>
          in case v of { pn -> case rn of
                                 I# a -> $j a }
This is just what we want because the rn produces a box that
the case rn cancels with.

See #4957 a fuller example.

Note [Duplicating join points]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In #19996 we discovered that we want to be really careful about
inlining join points.   Consider
    case (join $j x = K f x )
         (in case v of      )
         (     p1 -> $j x1  ) of
         (     p2 -> $j x2  )
         (     p3 -> $j x3  )
      K g y -> blah[g,y]

Here the join-point RHS is very small, just a constructor
application (K f x).  So we might inline it to get
    case (case v of          )
         (     p1 -> K f x1  ) of
         (     p2 -> K f x2  )
         (     p3 -> K f x3  )
      K g y -> blah[g,y]

But now we have to make `blah` into a join point, /abstracted/
over `g` and `y`. We get
    join $j2 g y = blah
    in case v of
         p1 -> $j2 f x1
         p2 -> $j2 f x2
         p3 -> $j2 f x3
So now we can't see that `g` is always `f` in `blah`.

In contrast, if we /don't/ inline $j we
don't need a new join point for `blah` and we'll get
    join $j' x = let g=f, y=x in blah[g,y]
    in case v of
       p1 -> $j' x1
       p2 -> $j' x2
       p3 -> $j' x3

This can make a /massive/ difference, because `blah` can see
what `f` is, instead of lambda-abstracting over it.

The same applies even if the RHS of the join point is a data constructor
application with no free variables (#28229), such as
    join $j a = K a
in case v of { p1 -> $j e1; p2 -> $j e2 }
If we inline $j we get (case v of { p1 -> K e1; p2 -> K e2 }).  Now an
enclosing (case <> of x -> blah[x]) does case-of-case, and makes a join point
that abstracts over `x`; so `blah` can no longer see that `x` is (K a).
(#28229; tests simplCore/should_compile/T28229a,b.)  If we keep $j, we get instead
    join $j a = case K a of x -> blah[x]
and case-of-known-constructor does the rest.

Once upon a time we did inline such join points, to allow the case-of-identity
transformation (#25723); but that is now done by looking through the join point:
see (EIC4) in Note [Eliminate Identity Case] in GHC.Core.Opt.Simplify.Utils.

Beyond this, not-inlining join points reduces duplication.  In the above
example, if `blah` was small enough we'd inline it, but that duplicates code,
for no gain.  Best just to keep not-inline the join point in the first place.
So not-inlining join points is our default: but see Note [Inlining join points]
in GHC.Core.Opt.Simplify.Inline for when we /do/ inline them.

To achieve this parsimonious inlining of join points, we do three things:
   (a) we create a join point even if the RHS is small (DJ2);
   (b) we don't do unconditional-inlining for join points (DJ1);
   (c) we inline small join points after worker/wrapper (DJ3)

(DJ1) Do not postInlineUnconditionally a join point, ever. Doing
   `postInlineUnconditionally` is primarily to push allocation into cold
   branches; but a join point doesn't allocate, so that's a non-motivation.

(DJ2) In `mkDupableAlt` and `mkDupableStrictBind`, generate an alternative for /all/
   alternatives, /except/ for ones that will definitely inline unconditionally
   straight away.  (In that case it's silly to make a join point in the first
   place; it just takes an extra Simplifier iteration to undo.)  This choice is
   made by `GHC.Core.Unfold.uncondInlineJoin`.

   When exactly should `uncondInlineJoin` return True?
   (a) (exprIsTrivial rhs); this includes uses of unsafeEqualityProof etc; see
     the defn of exprIsTrivial.  Also nullary constructors.

   (b) The RHS is a call ($j x y z), where the arguments are all trivial and $j
     is a join point: there is no point in creating an indirection.

   (c) The RHS is a data constructor application ($j x y = K x y), with trivial
     arguments, but /only/ if `sm_inline_con_joins` is on.  This is the
     `inl_con_joins` argument of `uncondInlineJoin`.

   This plan generates a lot of join points, but makes them much more
   case-of-case friendly.

(DJ3) Why is (DJ2)(c) switched on only after worker/wrapper?  We keep a
   constructor-application join point until worker/wrapper has run, for the
   reasons discussed above (#28229).  But after that there is little to gain:

   * Worker/wrapper pins a stable unfolding on a small function with the CPR
     property (see Note [Don't w/w inline small non-loop-breaker things] in
     GHC.Core.Opt.WorkWrap).  That unfolding is what call sites and importing
     modules see, and it still has the join point: see the last bullet of (DJ3).

   * A bigger function gets a worker/wrapper split, and its wrapper exposes
     the constructor to the call site.

   Meanwhile keeping the join point has a cost.  If it has no free variables,
   the late FloatOut floats it to top level, where it becomes an ordinary
   function; then the Simplifier inlines it after all, but only after an extra
   iteration (perf tests T15630, T15630a), and too late for FloatOut and CSE
   to share the constructor applications thereby exposed (T13960).  If it
   does have free variables, it gets (UnfJoin ConAppJoin) guidance and so
   would never be inlined: we would be left with a jump to a join point that
   does nothing but allocate a constructor.

   So `sm_inline_con_joins` is
   * Off in every Simplifier run up to worker/wrapper
   * On in every later run: see `simplify` in GHC.Core.Opt.Pipeline
   * But always off inside a stable unfolding: see `updModeForStableUnfoldings`.
     This is essential.  In test T28229a
         foo x = S (case x of { S n -> n+1; P _ -> 1; N _ -> 0 })
     worker/wrapper pins foo's stable unfolding, including the join point
     ($j a = S a), and the very next Simplifier run inlines `foo` at its call
     sites.  That run simplifies foo's stable unfolding first; if it inlined
     $j there, the call sites would see S duplicated into each branch, and we
     would be back with #28229.

(DJ4) By the same token we want to use Plan B in Note [Duplicating StrictArg] when
   the RHS of the new join point is a data constructor application.  We achieve
   this by giving all data constructor applications a `SimpleArgInfo`, which
   always uses Plan B (see the StrictArg case of mkDupableContWithDmds):
   * Workers: see (SDC2) in Note [Simplifying data constructor applications]
     For example, with
        data T = MkT !Int Int
     consider
        case MkT (case v of { A -> e1; B -> e2 }) x of MkT g y -> blah
     Plan A would give
        join $j2 g y = blah
        in case v of { A -> $j2 e1 x; B -> $j2 e2 x }
     and `blah` can no longer see that `y` is `x`.  Plan B gives
        join $j a = case MkT a x of MkT g y -> blah
        in case v of { A -> $j e1; B -> $j e2 }
     and the case-of-known-constructor in $j tells `blah` that `y` is `x`.
   * Wrappers: the question does not arise, because we treat all the arguments
     of a wrapper as lazy; see Note [Data constructor wrappers are treated as lazy].

   That same Note [Duplicating StrictArg] explains why we sometimes want Plan A
   when the RHS of the new join point would be a non-data-constructor
   application

(DJ5) You might worry that $j = K x y might look so small that it is inlined
   by the call site inliner, defeating the above. But in fact

   - Such a join point gets guidance (UnfJoin ConAppJoin), and is never
     inlined; see Note [Unfolding guidance for join points] in GHC.Core.
     Only if `uncondInlineJoin` is true does a join point get (UnfJoin TrivialJoin)
     and is inlined unconditionally.  (That includes $j = K x y once
     `sm_inline_con_joins` is on; see (DJ2)(c) and (DJ3).)

   - `GHC.Core.Opt.Simplify.Inline.tryUnfolding` has a special case for join
     points, described Note [Inlining join points] in that module.

(Historical aside to (DJ3): In the past we used to inline ($j x = K x), always,
but never ($j x = K f x) where `f` is free, on the grounds that only the latter
hides something (`f`) from `blah` in the example at the top of this Note.  But
#28229 showed that inlining the closed form does just as much damage: it hides
the constructor itself.  So closed-ness is the wrong test.  What matters is
/when/ we inline: never before worker/wrapper, always after.  End of aside.)

Historical Note [Case binders and join points]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
NB: this entire Note is now irrelevant.  In Jun 21 we stopped
adding unfoldings to lambda binders (#17530).  It was always a
hack and bit us in multiple small and not-so-small ways

Consider this
   case (case .. ) of c {
     I# c# -> ....c.... }

If we make a join point with c but not c# we get
  $j = \c -> ....c....

But if later inlining scrutinises the c, thus

  $j = \c -> ... case c of { I# y -> ... } ...

we won't see that 'c' has already been scrutinised.  This actually
happens in the 'tabulate' function in wave4main, and makes a significant
difference to allocation.

An alternative plan is this:

   $j = \c# -> let c = I# c# in ...c....

but that is bad if 'c' is *not* later scrutinised.

So instead we do both: we pass 'c' and 'c#' , and record in c's inlining
(a stable unfolding) that it's really I# c#, thus

   $j = \c# -> \c[=I# c#] -> ...c....

Absence analysis may later discard 'c'.

Also note that we can still end up passing stuff that isn't used.  Before
strictness analysis we have
   let $j x y c{=(x,y)} = (h c, ...)
   in ...
After strictness analysis we see that h is strict, we end up with
   let $j x y c{=(x,y)} = ($wh x y, ...)
and c is unused.

Note [Duplicated env]
~~~~~~~~~~~~~~~~~~~~~
Some of the alternatives are simplified, but have not been turned into a join point
So they *must* have a zapped subst-env.  So we can't use completeNonRecX to
bind the join point, because it might to do PostInlineUnconditionally, and
we'd lose that when zapping the subst-env.  We could have a per-alt subst-env,
but zapping it (as we do in mkDupableCont, the Select case) is safe, and
at worst delays the join-point inlining.

Note [Funky mkLamTypes]
~~~~~~~~~~~~~~~~~~~~~~
Notice the funky mkLamTypes.  If the constructor has existentials
it's possible that the join point will be abstracted over
type variables as well as term variables.
 Example:  Suppose we have
        data T = forall t.  C [t]
 Then faced with
        case (case e of ...) of
            C t xs::[t] -> rhs
 We get the join point
        let j :: forall t. [t] -> ...
            j = /\t \xs::[t] -> rhs
        in
        case (case e of ...) of
            C t xs::[t] -> j t xs

Note [Duplicating StrictArg]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Dealing with making a StrictArg continuation duplicable has turned out
to be one of the trickiest corners of the simplifier, giving rise
to several cases in which the simplier expanded the program's size
*exponentially*.  They include
  #13253 exponential inlining
  #10421 ditto
  #18140 strict constructors
  #18282 another nested-function call case

Suppose we have a call
  f e1 (case x of { True -> r1; False -> r2 }) e3
and f is strict in its second argument.  Then we end up in
mkDupableCont with a StrictArg continuation for (f e1 <> e3).
There are two ways to make it duplicable.

* Plan A: move the entire call inwards, being careful not
  to duplicate e1 or e3, thus:
     let a1 = e1
         a3 = e3
     in case x of { True  -> f a1 r1 a3
                  ; False -> f a1 r2 a3 }

* Plan B: make a join point:
     join $j x = f e1 x e3
     in case x of { True  -> jump $j r1
                  ; False -> jump $j r2 }

  Notice that Plan B is very like the way we handle strict bindings;
  see Note [StrictBind].  And Plan B is exactly what we'd
  get if we turned use a case expression to evaluate the strict arg:

       case (case x of { True -> r1; False -> r2 }) of
         r -> f e1 r e3

  So, looking at Note [Duplicating join points], we also want Plan B
  when `f` is a data constructor.

Plan A is often good:

* The calls to `f` may well be able to inline, since they are now applied
  to more informative arguments, `r1`, `r2`. For example:
        && E (case x of { T -> F; F -> T })
  Pushing the call inward (being careful not to duplicate E) we get
        let a = E
        in case x of { T -> && a F; F -> && a T }
  and now the (&& a F) etc can optimise.

* Moreover there might be a RULE for the function that can fire when it "sees"
  the particular case alternative.

* More specialisation can happen.  Here's an example from #3116
     go (n+1) (case l of
                 1  -> bs'
                 _  -> Chunk p fpc (o+1) (l-1) bs')

  If we pushed the entire call for 'go' inside the case, we get
  call-pattern specialisation for 'go', which is *crucial* for
  this particular program.

But Plan A can have terrible, terrible behaviour. Here is a classic
case:
  f (f (f (f (f True))))

Suppose f is strict, and has a body that is small enough to inline.
The innermost call inlines (seeing the True) to give
  f (f (f (f (case v of { True -> e1; False -> e2 }))))

Now, suppose we naively push the entire continuation into both
case branches (it doesn't look large, just f.f.f.f). We get
  case v of
    True  -> f (f (f (f e1)))
    False -> f (f (f (f e2)))

And now the process repeats, so we end up with an exponentially large
number of copies of f. No good!

CONCLUSION: we want Plan A in general, but do Plan B is there a
danger of this nested call behaviour. The function that decides
this is called thumbsUpPlanA.

Note [Keeping demand info in StrictArg Plan A]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Following on from Note [Duplicating StrictArg], another common code
pattern that can go bad is this:
   f (case x1 of { T -> F; F -> T })
     (case x2 of { T -> F; F -> T })
     ...etc...
when f is strict in all its arguments.  (It might, for example, be a
strict data constructor whose wrapper has not yet been inlined.)

We use Plan A (because there is no nesting) giving
  let a2 = case x2 of ...
      a3 = case x3 of ...
  in case x1 of { T -> f F a2 a3 ... ; F -> f T a2 a3 ... }

Now we must be careful!  a2 and a3 are small, and the OneOcc code in
postInlineUnconditionally may inline them both at both sites; see Note
Note [Inline small things to avoid creating a thunk] in
Simplify.Utils. But if we do inline them, the entire process will
repeat -- back to exponential behaviour.

So we are careful to keep the demand-info on a2 and a3.  Then they'll be
/strict/ let-bindings, which will be dealt with by `StrictBind` (see
Note [StrictBind]).  That's why `contIsDupableWithDmds` is careful to
propagate demand info to the auxiliary bindings it creates.  See the
`Demand` argument to `makeTrivial`.

Note [StrictBind]
~~~~~~~~~~~~~~~~~
We use StrictBind when we find
   let x! = rhs in body
where the `x` is definitely demanded in body.  When this happens we can
float out case-expressions etc from inside `rhs`; e.g.
   let { x! = case a of (p,q) -> rhs } in b
-->
   case a of (p,q) -> let x! = rhs in b

We simplify `rhs` with a StrictBind continuation that continues with
`body`

(SB1) We only use StrictBind when case-of-case is on:
   see (COC-INV) in Note [sm_case_case: switching off case continuations]

(SB2) We make a StrictBind /duplicable/ in a very similar way to
   that for case expressions.  After all,
      let x! = e in b   is similar to    case e of x -> b

   So we potentially make a join-point for the body, thus:
     let x = <> in b   ==>   join j x = b
                             in j <>

   Just like StrictArg in fact -- and indeed they share code.

(SB3) When we duplicate a StrictBind (SB2), the binder `x` becomes a lambda
   binder, and so must satisfy `lamBndrInfoOK`; see Note [Core binder IdInfo
   invariants] in GHC.Core.  But a let-binder `x` usually has IdInfo that a
   lambda binder may not have (an unfolding, arity, a demand signature...).

   So when we duplicate StrictBind, in `mkDupableContWithDmds`, we use
   `mkLamBndrFromLetBndr` to zap that info, keeping only the occurrence
   info and the demand info.

   However, if the let-binder has
    * RULES
    * a stable unfolding
    * a non-default inlining activation
   we'd permanently lose these things if we lambda-bind it.  For example:
       let {-# NOINLINE x #-}
           x! = case y of { ... }
       in blah
   If we make a join point j x = blah, we have nowhere convenient to put that
   NOINLINE.  Ditto INLINE or RULES.  It's unusual. But it happens; one example
   is the Applicative (ST s) instance in GHC.Internal.Control.Monad.St.Lazy.Imp
         {-# NOINLINE res1 #-}
         !res1 = unST fm s

   So in these cases we simply don't use StrictBind -- see `useStrictBind`.  We
   could imagine instead imposing these conditions only when we /duplicate/ the
   StrictBind, rather than when we /create/ it, but that would require a bigger
   refactor.  See (SB5) for why we don't worry if the binder has strictness or
   CPR information.

(SB4) Shortcoming: not using StrictBind has a cost.  If we have
        {-# NOINLINE x #-}
        x! = case y of (a,b) -> a
   then isnce x is used strictly, we'd usually float that `case y` outwards -- but
   we do so precisely by using StrictBind.  But since the NOINLINE stops us using
   StrictBind we won't float out the case.

   Fixing this would require `mkDupableCont` to return a non-duplicable tail of
   the continuation (declining to duplicate a StrictBind with a NOINLINE, say).
   But that's a lot of plumbing for a very narrow case. Who writes INLINE or NOINLINE
   or RULES for a thunk?  So we just accept the shortcoming.

(SB5) What if a thunk has a strictness signature, or CPR information? We
   could make `useStrictBind` say False in these cases too, but that turns
   out to be a net loss: keeping a thunk is worse than losing the strictness
   information. Example, where f1,f2 are both strict:
         let f* {- Str=<S> -} = case x of { True -> f1; False -> f2 }
         in  body
   Keeping it as-is would use CBV for calls of `f` in `body`.  But
   allowing StrictBind would give us
         join j f* = body
         in case x of { True -> j f1; False -> j f2 }
   which avoids the thunk. It's a trade-off.

   For CPR info, see Note [Thunk splitting] in GHC.Core.Opt.WorkWrap,
   especially (B) CPR-led thunk splitting.

(SB6) Suppose the let-binder is strictly demanded, and has a bottoming
   demand signature:
         let x* {- Str=b -} = rhs in body
   Then `rhs` diverges, and since `x` is used strictly, `body` will never
   return.  So `useStrictBind` discards `body` altogether, and simplifies
   `rhs` in the continuation (case <hole> of {}), built by `mkEmptyCaseCont`.

   This is not just an optimisation.  If we used a StrictBind, and then
   had to duplicate it (SB2), `x` would become a lambda binder, and lose
   its demand signature (SB3).  But `body` may well contain
         case x of {}
   which is only visibly OK because of `x`'s demand signature.  That is
   another instance of (NAL2) in Note [No alternatives lint check] in
   GHC.Core.Lint.  Test: T22439o.

Note [Join point abstraction]  Historical note
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
NB: This note is now historical, describing how (in the past) we used
to add a void argument to nullary join points.  But now that "join
point" is not a fuzzy concept but a formal syntactic construct (as
distinguished by the JoinId constructor of IdDetails), each of these
concerns is handled separately, with no need for a vestigial extra
argument.

Join points always have at least one value argument,
for several reasons

* If we try to lift a primitive-typed something out
  for let-binding-purposes, we will *caseify* it (!),
  with potentially-disastrous strictness results.  So
  instead we turn it into a function: \v -> e
  where v::Void#.  The value passed to this function is void,
  which generates (almost) no code.

* CPR.  We used to say "&& isUnliftedType rhs_ty'" here, but now
  we make the join point into a function whenever used_bndrs'
  is empty.  This makes the join-point more CPR friendly.
  Consider:       let j = if .. then I# 3 else I# 4
                  in case .. of { A -> j; B -> j; C -> ... }

  Now CPR doesn't w/w j because it's a thunk, so
  that means that the enclosing function can't w/w either,
  which is a lose.  Here's the example that happened in practice:
          kgmod :: Int -> Int -> Int
          kgmod x y = if x > 0 && y < 0 || x < 0 && y > 0
                      then 78
                      else 5

* Let-no-escape.  We want a join point to turn into a let-no-escape
  so that it is implemented as a jump, and one of the conditions
  for LNE is that it's not updatable.  In CoreToStg, see
  Note [What is a non-escaping let]

* Floating.  Since a join point will be entered once, no sharing is
  gained by floating out, but something might be lost by doing
  so because it might be allocated.

I have seen a case alternative like this:
        True -> \v -> ...
It's a bit silly to add the realWorld dummy arg in this case, making
        $j = \s v -> ...
           True -> $j s
(the \v alone is enough to make CPR happy) but I think it's rare

There's a slight infelicity here: we pass the overall
case_bndr to all the join points if it's used in *any* RHS,
because we don't know its usage in each RHS separately



************************************************************************
*                                                                      *
                    Unfoldings
*                                                                      *
************************************************************************
-}

simplLetUnfolding :: SimplEnv
                  -> BindContext
                  -> InId
                  -> OutExpr -> OutType -> ArityType
                  -> Unfolding -> SimplM Unfolding
simplLetUnfolding env bind_cxt id new_rhs rhs_ty arity unf
  | isStableUnfolding unf
  = simplStableUnfolding env bind_cxt id rhs_ty arity unf

  | freshly_born_join_point id
  = -- See wrinkle (JU1) in Note [Do not inline join points at birth]
    return (mkFreshJoinUnfolding new_rhs)

  | otherwise
  = mkLetUnfolding env (bindContextLevel bind_cxt) VanillaSrc id new_rhs

  where
    freshly_born_join_point id = isJoinId id && isManyOccs (idOccInfo id)
      -- OLD: too_many_occs (OneOcc { occ_n_br = n }) = n > 10 -- See #23627

-------------------
mkLetUnfolding :: SimplEnv -> TopLevelFlag -> UnfoldingSource
               -> InId -> OutExpr -> SimplM Unfolding
mkLetUnfolding env top_lvl src id new_rhs
  | JoinPoint join_arity <- idJoinPointHood id
  = -- isExitJoinId: see Note [Do not inline exit join points] in GHC.Core.Opt.Exitify
    return (mkJoinUnfolding uf_opts src (seInlineConJoins env)
                            (isExitJoinId id) join_arity new_rhs)
  | otherwise
  = return (mkVanillaUnfolding uf_opts src is_top_lvl is_bottoming new_rhs Nothing)
            -- We make an  unfolding *even for loop-breakers*.
            -- Reason: (a) It might be useful to know that they are WHNF
            --         (b) In GHC.Iface.Tidy we currently assume that, if we want to
            --             expose the unfolding then indeed we *have* an unfolding
            --             to expose.  (We could instead use the RHS, but currently
            --             we don't.)  The simple thing is always to have one.
  where
    -- !opts: otherwise, we end up retaining all the SimpleEnv
    !uf_opts = seUnfoldingOpts env

    -- Might as well force this, profiles indicate up to
    -- 0.5MB of thunks just from this site.
    !is_top_lvl   = isTopLevel top_lvl
    -- See Note [Force bottoming field]
    !is_bottoming = isDeadEndId id

-------------------
simplStableUnfolding :: SimplEnv -> BindContext
                     -> InId
                     -> OutType
                     -> ArityType      -- Used to eta expand, but only for non-join-points
                     -> Unfolding
                     -> SimplM Unfolding
-- Note [Setting the new unfolding]
simplStableUnfolding env bind_cxt id rhs_ty id_arity unf
  = case unf of
      NoUnfolding   -> return unf
      BootUnfolding -> return unf
      OtherCon {}   -> return unf
      EvaldUnfolding -> return unf

      DFunUnfolding { df_bndrs = bndrs, df_con = con, df_args = args }
        -> do { (env', bndrs') <- simplBinders unf_env bndrs
              ; args' <- mapM (simplExpr env') args
              ; return (mkDFunUnfolding bndrs' con args') }

      CoreUnfolding { uf_tmpl = expr, uf_src = src, uf_guidance = guide }
        | isStableSource src
        -> do { expr' <- case bind_cxt of
                  BC_Join _ cont    -> -- Binder is a join point
                                       -- See Note [Rules and unfolding for join points]
                                       simplJoinRhs unf_env id expr cont
                  BC_Let _ is_rec -> -- Binder is not a join point
                                     do { let cont = mkRhsStop rhs_ty is_rec topDmd
                                           -- mkRhsStop: switch off eta-expansion at the top level
                                        ; expr' <- simplExprC unf_env expr cont
                                        ; return (eta_expand expr') }
              ; case guide of
                  UnfWhen { ug_boring_ok = boring_ok }
                     -- Happens for INLINE things
                     -- Really important to force new_boring_ok since otherwise
                     --   `ug_boring_ok` is a thunk chain of
                     --   inlineBoringExprOk expr0 || inlineBoringExprOk expr1 || ...
                     -- See #20134
                     -> let !new_boring_ok = boring_ok || inlineBoringOk expr'
                            guide' = guide { ug_boring_ok = new_boring_ok }
                        -- Refresh the boring-ok flag, in case expr'
                        -- has got small. This happens, notably in the inlinings
                        -- for dfuns for single-method classes; see
                        -- Note [Single-method classes] in GHC.Tc.TyCl.Instance.
                        -- A test case is #4138
                        -- But retain a previous boring_ok of True; e.g. see
                        -- the way it is set in calcUnfoldingGuidanceWithArity
                        in return (mkCoreUnfolding src is_top_lvl expr' Nothing guide')
                            -- See Note [Top-level flag on inline rules] in GHC.Core.Unfold

                  _other              -- Happens for INLINABLE things
                     -> mkLetUnfolding env top_lvl src id expr' }
                -- If the guidance is UnfIfGoodArgs, this is an INLINABLE
                -- unfolding, and we need to make sure the guidance is kept up
                -- to date with respect to any changes in the unfolding.

        | otherwise -> return noUnfolding   -- Discard unstable unfoldings
  where
    -- Forcing this can save about 0.5MB of max residency and the result
    -- is small and easy to compute so might as well force it.
    top_lvl     = bindContextLevel bind_cxt
    !is_top_lvl = isTopLevel top_lvl
    act        = idInlineActivation id
    unf_env    = updMode (updModeForStableUnfoldings act) env
         -- See Note [Simplifying inside stable unfoldings] in GHC.Core.Opt.Simplify.Utils

    -- See Note [Eta-expand stable unfoldings]
    -- Use the arity from the main Id (in id_arity), rather than computing it from rhs
    -- Not used for join points
    eta_expand expr | seEtaExpand env
                    , exprArity rhs_ty expr < arityTypeArity id_arity
                    , wantEtaExpansion expr
                    , Just (_, expr') <- etaExpandAT (getInScope env) id_arity expr
                    = expr'
                    | otherwise
                    = expr

{- Note [Eta-expand stable unfoldings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For INLINE/INLINABLE things (which get stable unfoldings) there's a danger
of getting
   f :: Int -> Int -> Int -> Blah
   [ Arity = 3                 -- Good arity
   , Unf=Stable (\xy. blah)    -- Less good arity, only 2
   f = \pqr. e

This can happen because f's RHS is optimised more vigorously than
its stable unfolding.  Now suppose we have a call
   g = f x
Because f has arity=3, g will have arity=2.  But if we inline f (using
its stable unfolding) g's arity will reduce to 1, because <blah>
hasn't been optimised yet.  This happened in the 'parsec' library,
for Text.Pasec.Char.string.

Generally, if we know that 'f' has arity N, it seems sensible to
eta-expand the stable unfolding to arity N too. Simple and consistent.

Wrinkles

* See Note [Eta expansion in stable unfoldings and rules]
  GHC.Core.Opt.Simplify.Utils

* Don't eta-expand a trivial expr, else each pass will eta-reduce it,
  and then eta-expand again. See Note [Which RHSs do we eta-expand?]
  in GHC.Core.Opt.Simplify.Utils.

* Don't eta-expand join points; see Note [Do not eta-expand join points]
  in GHC.Core.Opt.Simplify.Utils.  We uphold this because the join-point
  case (bind_cxt = BC_Join {}) doesn't use eta_expand.

Note [Force bottoming field]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We need to force bottoming, or the new unfolding holds
on to the old unfolding (which is part of the id).

Note [Setting the new unfolding]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
* If there's an INLINE pragma, we simplify the RHS gently.  Maybe we
  should do nothing at all, but simplifying gently might get rid of
  more crap.

* If not, we make an unfolding from the new RHS.  But *only* for
  non-loop-breakers. Making loop breakers not have an unfolding at all
  means that we can avoid tests in exprIsConApp, for example.  This is
  important: if exprIsConApp says 'yes' for a recursive thing, then we
  can get into an infinite loop

If there's a stable unfolding on a loop breaker (which happens for
INLINABLE), we hang on to the inlining.  It's pretty dodgy, but the
user did say 'INLINE'.  May need to revisit this choice.

************************************************************************
*                                                                      *
                    Rules
*                                                                      *
************************************************************************

Note [Rules in a letrec]
~~~~~~~~~~~~~~~~~~~~~~~~
After creating fresh binders for the binders of a letrec, we
substitute the RULES and add them back onto the binders; this is done
*before* processing any of the RHSs.  This is important.  Manuel found
cases where he really, really wanted a RULE for a recursive function
to apply in that function's own right-hand side.

See Note [Forming Rec groups] in "GHC.Core.Opt.OccurAnal"
-}

addBndrRules :: SimplEnv -> InBndr -> OutBndr
             -> BindContext
             -> SimplM (SimplEnv, OutBndr)
-- Rules are added back into the bin
addBndrRules env in_id out_id bind_cxt
  | null old_rules
  = return (env, out_id)
  | otherwise
  = do { new_rules <- simplRules env (Just out_id) old_rules bind_cxt
       ; let final_id  = out_id `setIdSpecialisation` mkRuleInfo new_rules
       ; return (modifyInScope env final_id, final_id) }
  where
    old_rules = ruleInfoRules (idSpecialisation in_id)

simplImpRules :: SimplEnv -> [CoreRule] -> SimplM [CoreRule]
-- Simplify local rules for imported Ids
simplImpRules env rules
  = simplRules env Nothing rules (BC_Let TopLevel NonRecursive)

simplRules :: SimplEnv -> Maybe OutId -> [CoreRule]
           -> BindContext -> SimplM [CoreRule]
simplRules env mb_new_id rules bind_cxt
  = mapM simpl_rule rules
  where
    simpl_rule rule@(BuiltinRule {})
      = return rule

    simpl_rule rule@(Rule { ru_bndrs = bndrs, ru_args = args
                          , ru_fn = fn_name, ru_rhs = rhs
                          , ru_act = act })
      = do { (env', bndrs') <- simplBinders env bndrs
           ; let rhs_ty = substTy env' (exprType rhs)
                 rhs_cont = case bind_cxt of  -- See Note [Rules and unfolding for join points]
                                BC_Let {}      -> mkBoringStop rhs_ty
                                BC_Join _ cont -> assertPpr join_ok bad_join_msg cont

    -- See Note [What is active in the RHS of a RULE or unfolding?]
    -- and Note [Simplifying rules] in GHC.Core.Opt.Simplify.Utils.
                 lhs_env = updMode updModeForRuleLHS env'
                 rhs_env = updMode (updModeForRuleRHS act) env'

                 -- Force this to avoid retaining reference to old Id
                 !fn_name' = case mb_new_id of
                              Just id -> idName id
                              Nothing -> fn_name

                 -- join_ok is an assertion check that the join-arity of the
                 -- binder matches that of the rule, so that pushing the
                 -- continuation into the RHS makes sense
                 join_ok = case mb_new_id of
                             Just id | JoinPoint join_arity <- idJoinPointHood id
                                     -> length args == join_arity
                             _ -> False
                 bad_join_msg = vcat [ ppr mb_new_id, ppr rule
                                     , ppr (fmap idJoinPointHood mb_new_id) ]

           ; args' <- mapM (simplExpr lhs_env) args
           ; rhs'  <- simplExprC rhs_env rhs rhs_cont

           ; return (rule { ru_bndrs = bndrs'
                          , ru_fn    = fn_name'
                          , ru_args  = args'
                          , ru_rhs   = occurAnalyseExpr rhs' }) }
                            -- Remember to occ-analyse, to drop dead code.
                            -- See Note [OccInfo in unfoldings and rules] in GHC.Core
