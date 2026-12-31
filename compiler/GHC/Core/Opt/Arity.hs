{-
(c) The University of Glasgow 2006
(c) The GRASP/AQUA Project, Glasgow University, 1992-1998


        Arity and eta expansion
-}

{-# LANGUAGE CPP #-}
{-# LANGUAGE MultiWayIf #-}

-- | Arity and eta expansion
module GHC.Core.Opt.Arity
   ( -- Finding arity
     manifestArity, joinRhsArity, exprArity
   , findRhsArity
   , ArityOpts(..)

   -- ** Eta expansion
   , exprEtaExpandArity, etaExpand, etaExpandAT

   -- ** Eta reduction
   , tryEtaReduce

   -- ** ArityType
   , ArityType, mkBotArityType
   , arityTypeArity, idArityType, trimArityType

   -- ** Bottoming things
   , exprIsDeadEnd, exprIsDeadEndOrEmpty
   , arityTypeBotSigs_maybe
   , exprBotStrictness_maybe, idBotStrictness_maybe

   -- ** typeArity and the state hack
   , typeArity, typeOneShot
   , isOneShotBndr
   , isStateHackType

   -- * Lambdas
   , zapLamBndrs


   -- ** Join points
   , etaExpandToJoinPoint, etaExpandToJoinPointRule

   -- ** Coercions and casts
   , pushCoArg, pushCoArgs, pushCoValArg, pushCoTyArg
   , pushCoercionIntoLambda, pushCoDataCon, collectBindersPushingCo
   )
where

import GHC.Prelude

import GHC.Core
import GHC.Core.FVs
import GHC.Core.Utils
import GHC.Core.DataCon
import GHC.Core.TyCon     ( TyCon, tyConArity, isInjectiveTyCon )
import GHC.Core.TyCon.RecWalk     ( initRecTc, checkRecTc )
import GHC.Core.Predicate ( isDictTy, isEvId, isCallStackPredTy, isCallStackTy )
import GHC.Core.Multiplicity

-- We have two sorts of substitution:
--   GHC.Core.Subst.Subst, and GHC.Core.TyCo.Subst
-- Both have substTy, substCo  Hence need for qualification
import GHC.Core.Subst    as Core
import GHC.Core.Type     as Type
import GHC.Core.Coercion as Type
import GHC.Core.TopNormalise ( topNormaliseNewType_maybe )
import GHC.Core.TyCo.Compare( eqType, eqTypeIgnoringMultiplicity )

import GHC.Types.Demand
import GHC.Types.Cpr( CprSig, mkCprSig, botCpr )
import GHC.Types.Id
import GHC.Types.Var
import GHC.Types.Var.Env
import GHC.Types.Var.Set
import GHC.Types.Basic
import GHC.Types.Tickish

import GHC.Builtin.WiredIn.Prim
import GHC.Builtin.Uniques

import GHC.Data.FastString
import GHC.Data.Graph.UnVar
import GHC.Data.Pair

import GHC.Utils.GlobalVars( unsafeHasNoStateHack )
import GHC.Utils.Constants (debugIsOn)
import GHC.Utils.Outputable
import GHC.Utils.Panic
import GHC.Utils.Misc


{-
************************************************************************
*                                                                      *
              manifestArity and exprArity
*                                                                      *
************************************************************************

exprArity is a cheap-and-cheerful version of exprEtaExpandArity.
It tells how many things the expression can be applied to before doing
any work.  It doesn't look inside cases, lets, etc.  The idea is that
exprEtaExpandArity will do the hard work, leaving something that's easy
for exprArity to grapple with.  In particular, Simplify uses exprArity to
compute the ArityInfo for the Id.

Originally I thought that it was enough just to look for top-level lambdas, but
it isn't.  I've seen this

        foo = PrelBase.timesInt

We want foo to get arity 2 even though the eta-expander will leave it
unchanged, in the expectation that it'll be inlined.  But occasionally it
isn't, because foo is blacklisted (used in a rule).

Similarly, see the ok_note check in exprEtaExpandArity.  So
        f = __inline_me (\x -> e)
won't be eta-expanded.

And in any case it seems more robust to have exprArity be a bit more intelligent.
But note that   (\x y z -> f x y z)
should have arity 3, regardless of f's arity.
-}

manifestArity :: CoreExpr -> Arity
-- ^ manifestArity sees how many leading value lambdas there are,
--   after looking through casts
manifestArity (Lam v e) | isId v        = 1 + manifestArity e
                        | otherwise     = manifestArity e
manifestArity (Tick t e) | not (tickishIsCode t) =  manifestArity e
manifestArity (Cast e _)                = manifestArity e
manifestArity _                         = 0

joinRhsArity :: CoreExpr -> JoinArity
-- Join points are supposed to have manifestly-visible
-- lambdas at the top: no ticks, no casts, nothing
-- Moreover, type lambdas count in JoinArity
-- NB: For non-recursive bindings, the join arity of the binding may actually be
-- less that the number of manifestly-visible lambdas.
-- See Note [Join arity prediction based on joinRhsArity] in GHC.Core.Opt.OccurAnal
joinRhsArity (Lam _ e) = 1 + joinRhsArity e
joinRhsArity _         = 0


---------------
exprBotStrictness_maybe :: CoreExpr -> Type -> Maybe (Arity, DmdSig, CprSig)
-- A cheap and cheerful function that identifies bottoming functions
-- and gives them a suitable strictness and CPR signatures.
-- It's used during float-out
-- Precondition: in (exprBotStrictness_maybe e ty),  ty = exprType e
--
-- The returned arity is at most (typeArity ty), so it is OK to use as the
-- arity of the binder `x` in (let { x=e } in ...).
-- See (AT2) in Note [Arity trimming]
exprBotStrictness_maybe e ty
  = arityTypeBotSigs_maybe $
    trimArityTypeTy ty (cheapArityType e)

arityTypeBotSigs_maybe :: ArityType ->  Maybe (Arity, DmdSig, CprSig)
-- Arity of a divergent function
arityTypeBotSigs_maybe (AT lams div)
  | isDeadEndDiv div = Just ( arity
                            , mkVanillaDmdSig arity div
                            , mkCprSig arity botCpr)
  | otherwise        = Nothing
  where
    arity = length lams

idBotStrictness_maybe :: Id ->  Maybe (Arity, DmdSig, CprSig)
idBotStrictness_maybe id
  | isDeadEndDiv div = Just (length dmds, dmd_sig, idCprSig id)
  | otherwise        = Nothing
  where
    (dmds, div) = splitDmdSig dmd_sig
    dmd_sig     = idDmdSig id


{- *********************************************************************
*                                                                      *
              typeArity and the "state hack"
*                                                                      *
********************************************************************* -}


typeArity :: Type -> Arity
-- ^ (typeArity ty) says how many arrows GHC can expose in 'ty'
-- See comments on `typeOneShots` for details
typeArity = length . typeOneShots

typeOneShots :: Type -> [OneShotInfo]
-- ^ How many eta-expandable value arrows are visible in the type?
--     * We /do/ look through foralls, and newtypes
--       because we can eta-expand through them
--     * We /do/ look through arrows whose argument type does not have a
--       syntactically-fixed runtime representation, even though `mkEtaWW`
--       can't eta-expand over them;
--       see (AIB2) in Note [Arity invariants for bindings]
--
-- The one-shot info is based solely on the type itself, using
-- `typeOneShot` on the argument type to access the "state hack".
typeOneShots ty
  = go initRecTc ty
  where
    go rec_nts ty
      | Just (tcv, ty')  <- splitForAllTyCoVar_maybe ty
      = if isCoVar tcv
        then idOneShotInfo tcv : go rec_nts ty'
        else go rec_nts ty'

      | Just (_,_,arg,res) <- splitFunTy_maybe ty
      = typeOneShot arg : go rec_nts res
        -- NB: no typeHasFixedRuntimeRep check on `arg`;
        --     see (AIB2) in Note [Arity invariants for bindings]

      | Just (tc,tys) <- splitTyConApp_maybe ty
      , Just (ty', _) <- instNewTyCon_maybe tc tys
      , Just rec_nts' <- checkRecTc rec_nts tc  -- See Note [Expanding newtypes and products]
                                                -- in GHC.Core.TyCon
      = go rec_nts' ty'
        -- Important to look through non-recursive newtypes, so that, eg
        --      (f x)   where f has arity 2, f :: Int -> IO ()
        -- Here we want to get arity 1 for the result!
        --
        -- AND through a layer of recursive newtypes
        -- e.g. newtype Stream m a b = Stream (m (Either b (a, Stream m a b)))

      | otherwise
      = []

typeOneShot :: Type -> OneShotInfo
typeOneShot ty
   | isStateHackType ty = OneShotLam
   | otherwise          = NoOneShotInfo

-- | Like 'idOneShotInfo', but taking the Horrible State Hack in to account
-- See Note [The state hack]
idStateHackOneShotInfo :: Id -> OneShotInfo
idStateHackOneShotInfo id
    | isStateHackType (idType id) = OneShotLam
    | otherwise                   = idOneShotInfo id

-- | Returns whether the lambda associated with the 'Id' is
--   certainly applied at most once
-- This one is the "business end", called externally.
-- It works on type variables as well as Ids, returning True
-- Its main purpose is to encapsulate the Horrible State Hack
-- See Note [The state hack]
isOneShotBndr :: Var -> Bool
isOneShotBndr var
  | isTyVar var                              = True
  | OneShotLam <- idStateHackOneShotInfo var = True
  | otherwise                                = False

isStateHackType :: Type -> Bool
isStateHackType ty
  | unsafeHasNoStateHack   -- Switch off with -fno-state-hack
  = False
  | otherwise
  = case tyConAppTyCon_maybe ty of
        Just tycon -> tycon == statePrimTyCon
        _          -> False
        -- This is a gross hack.  It claims that
        -- every function over realWorldStatePrimTy is a one-shot
        -- function.  This is pretty true in practice, and makes a big
        -- difference.  For example, consider
        --      a `thenST` \ r -> ...E...
        -- The early full laziness pass, if it doesn't know that r is one-shot
        -- will pull out E (let's say it doesn't mention r) to give
        --      let lvl = E in a `thenST` \ r -> ...lvl...
        -- When `thenST` gets inlined, we end up with
        --      let lvl = E in \s -> case a s of (r, s') -> ...lvl...
        -- and we don't re-inline E.
        --
        -- It would be better to spot that r was one-shot to start with, but
        -- I don't want to rely on that.
        --
        -- Another good example is in fill_in in PrelPack.hs.  We should be able to
        -- spot that fill_in has arity 2 (and when Keith is done, we will) but we can't yet.


{- Note [Arity invariants for bindings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We have the following invariants for let-bindings

(AIB1) In any binding f = e,
         idArity f <= typeArity (idType f)
      We enforce this with `trimArityTypeTy`, called by `findRhsArity`
      mostly via `safeArityType`.  See Note [Arity trimming].

      Note that we enforce this only for /bindings/.  We do /not/ insist that
         arityTypeArity (arityType e) <= typeArity (exprType e)
      because that is quite a bit more expensive to guaranteed; it would
      mean checking at every Cast in the recursive arityType, for example.

(AIB2) If typeArity (exprType e) = n,                -- But see rep-poly
       then manifestArity (etaExpand e n) = n        -- exception below

      That is, `etaExpand` can (almost) always expand as much as typeArity says
      (or less, of course). So the case analysis in etaExpand and in
      typeArity must match.

      Exception: representation polymorphism.  `mkEtaWW` cannot make a
      lambda binder whose type does not have a fixed runtime representation
      (see Note [Representation polymorphism invariants] in GHC.Core).  E.g.
          foo :: forall r (b :: TYPE r). G r -> b -> b
      has typeArity 2, but `etaExpand` will only expand it to arity 1; when
      `mkEtaWW` meets the arrow (b -> b) it quietly stops expanding.

      Why not make `typeOneShots` stop at such an arrow, so that `foo` has
      typeArity 1?  Because the check (`typeHasFixedRuntimeRep`) is syntactic,
      and that would make typeArity far too conservative:

      (P) A representation-polymorphic Id such as `raiseIO#` is instantiated
          at a fixed representation at each call site; but `idArityType`
          uses the typeArity of its (polymorphic) type (test T21119).

      (F) The representation may be fixed only via a type family, or a cast.
          For example, with a RuntimeRep-valued type family R, and R Int
          reducing to LiftedRep, consider (e |> co), where
             co :: ((a::Type) -> Int) ~R# ((b::TYPE (R Int)) -> Int)
          We can perfectly well eta-expand it, by expanding `e`, but its
          type would have typeArity 0 (test T26072b).

      So callers of `etaExpand` must be prepared for it to return fewer
      lambdas than they asked for.  Representation-polymorphic arrows
      are rare, so this does not happen often.  (Another reason that
      `etaExpand` may return fewer lambdas is that the caller asked for
      more than typeArity; see Note [Arity trimming].)

      Consequence: because of (AIB1), if we eta-expand to (idArity f), we
      will end up with (idArity f) manifest lambdas; except for
      representation-polymorphic arrows, as above.

(AIB3) In any binding f = e,
         idArity f <= arityTypeArity (safeArityType (idType f) (arityType e))
       That is, we call safeArityType before attributing e's arityType to f.
       See Note [SafeArityType].

       So we call `safeArityType` in `findRhsArity`.

Suppose we have
   f :: Int -> Int -> Int
   f x y = x+y    -- Arity 2

   g :: F Int
   g = case <cond> of { True  -> f |> co1
                      ; False -> g |> co2 }

where F is a type family.  Now, we can't eta-expand g to have arity 2,
because etaExpand, which works off the /type/ of the expression
(albeit looking through newtypes), doesn't know how to make an
eta-expanded binding
   g = (\a b. case x of ...) |> co
because it can't make up `co` or the types of `a` and `b`.

So (AIB1) ensures that every binding has an arity that is no greater
than the typeArity of the RHS; and (AIB2) ensures that etaExpand
and handle what typeArity says.

Why is this important?  Because

  - In GHC.Iface.Tidy we use exprArity/manifestArity to fix the *final
    arity* of each top-level Id, and in

  - In CorePrep we use etaExpand on each rhs, so that the visible
    lambdas actually match that arity, which in turn means that the
    StgRhs has a number of lambdas that precisely matches the arity.

Note [Arity trimming]
~~~~~~~~~~~~~~~~~~~~~
Invariant (AIB1) of Note [Arity invariants for bindings] is upheld by `findRhsArity`,
which calls `trimArityTypeTy` to trim the `ArityType` to match the `Arity` of the
binding.  Failing to do so, and hence breaking (AIB1) led to #5441.

In contrast, `exprEtaExpandArity`, which is used to eta-expand lambdas that are
not the RHS of a let-binding (e.g. f (\x.e)), does /not/ trim to the `typeArity`
of the expression's type.  So `rebuildLam` may ask `etaExpandAT` for more arity
than the type exposes.  This happens a lot in Happy-generated parsers (#28287):
     \x. case unsafeEqualityProof @(Int->Int->Int) @Any of UnsafeRefl co ->
         (\y z. blah) |> (Sub (Sym co) :: (Int->Int->Int) ~R# Any)
`arityType` looks through the case and the cast, and finds arity 2 for the
body of the \x; but its type is `Any`, which has typeArity=0.  That is fine:
`mkEtaWW` quietly stops expanding when it finds that the type is not a function
type, and `etaExpandAT` reports what it actually achieved.  (Before #28287
`mkEtaWW` gave up with a warning.)

Why not trim in `exprEtaExpandArity`?  Because it is called by `rebuildLam` for
every lambda, and trimming walks the type of the expression, instantiating any
newtypes it finds.  If the type has many nested newtypes, e.g.
     StateT s1 (StateT s2 (StateT s3 ... IO)) a
that is expensive; test T18223 got 4% worse.  It is much cheaper to let `mkEtaWW`
discover the limit if and when we actually eta-expand.  For the same reason,
`arityType` does not trim the ArityType of let-bound variables in the
`Let` case.

(AT1) How to trim?  If we end in `topDiv`, it's easy.  But we must take great care
  with dead ends (i.e. botDiv). Suppose the expression was (\x y. error "urk"),
  we'll get \??.⊥.  We absolutely must not trim that to \?.⊥, because that claims
  that ((\x y. error "urk") |> co) diverges when given one argument, which it
  absolutely does not. And Bad Things happen if we think something returns bottom
  when it doesn't (#16066).  Hence the saturation test in `trimArityType`.

(AT2) We also trim in `exprBotStrictness_maybe`, which is used (e.g. by float-out)
    to give a new binder its arity and bottoming signature.  `cheapArityType`
    looks through casts, so it can return more lambdas than the type of the
    expression has visible arrows, e.g.
        let v = h x in ((\y. error (v ++ show y)) |> co)   :: F Int
    Here we get \?.⊥, but the type (F Int) has no visible arrows.  So we trim
    to \.T, and `exprBotStrictness_maybe` returns Nothing: we simply don't
    treat the expression as bottoming.  Test T22439s.

(AT3) `idArityType` does /not/ trim.  Suppose `F` is a type family, with
    F Int = Int -> Int, and consider the local function
        go :: [Int] -> F Int          -- Demand signature <1L><L>b
        go []     = (\y. error "urk") |> co
        go (_:ns) = go ns
    The type of `go` has only one visible arrow, but demand analysis gives it
    a signature with two demands: `go` diverges when applied to two arguments.
    So the ArityType of `go` is \??.⊥.  That is fine; an ArityType is not
    limited by the visible arrows of the type, and the consumers that care do
    the trimming, as in `findRhsArity` and (AT2).

    `idArityType` uses the type of `go` only to get the one-shot info for
    each lambda.  However, for a bottoming function it would be a disaster to
    cut the lambdas down to the arrows visible in the type, and yet keep the
    divergence, giving \?.⊥. That claims that (go xs) is bottom, and then we
    would treat (go xs `seq` e) as bottom.  This is handled by the
    `isDeadEndDiv` branch of `idArityType`; tests T22439r, T22439t.

Historical note: long ago, we unconditionally switched to `topDiv` when we
encountered a cast, but that is far too conservative: see #5475

Note [Newtype classes and eta expansion]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    NB: this nasty special case is no longer required, because
    for newtype classes we don't use the class-op rule mechanism
    at all.  See Note [Single-method classes] in GHC.Tc.TyCl.Instance. SLPJ May 2013

-------- Old out of date comments, just for interest -----------
We have to be careful when eta-expanding through newtypes.  In general
it's a good idea, but annoyingly it interacts badly with the class-op
rule mechanism.  Consider

   class C a where { op :: a -> a }
   instance C b => C [b] where
     op x = ...

These translate to

   co :: forall a. (a->a) ~ C a

   $copList :: C b -> [b] -> [b]
   $copList d x = ...

   $dfList :: C b -> C [b]
   {-# DFunUnfolding = [$copList] #-}
   $dfList d = $copList d |> co@[b]

Now suppose we have:

   dCInt :: C Int

   blah :: [Int] -> [Int]
   blah = op ($dfList dCInt)

Now we want the built-in op/$dfList rule will fire to give
   blah = $copList dCInt

But with eta-expansion 'blah' might (and in #3772, which is
slightly more complicated, does) turn into

   blah = op (\eta. ($dfList dCInt |> sym co) eta)

and now it is *much* harder for the op/$dfList rule to fire, because
exprIsConApp_maybe won't hold of the argument to op.  I considered
trying to *make* it hold, but it's tricky and I gave up.

The test simplCore/should_compile/T3722 is an excellent example.
-------- End of old out of date comments, just for interest -----------
-}

{- ********************************************************************
*                                                                      *
                  Zapping lambda binders
*                                                                      *
********************************************************************* -}

zapLamBndrs :: FullArgCount -> [Var] -> [Var]
-- If (\xyz. t) appears under-applied to only two arguments,
-- we must zap the occ-info on x,y, because they appear (in 't') under the \z.
-- See Note [Occurrence analysis for lambda binders] in GHc.Core.Opt.OccurAnal
--
-- NB: both `arg_count` and `bndrs` include both type and value args/bndrs
zapLamBndrs arg_count bndrs
  | no_need_to_zap = bndrs
  | otherwise      = zap_em arg_count bndrs
  where
    no_need_to_zap = all isOneShotBndr (drop arg_count bndrs)

    zap_em :: FullArgCount -> [Var] -> [Var]
    zap_em 0 bs = bs
    zap_em _ [] = []
    zap_em n (b:bs) | isTyVar b = b              : zap_em (n-1) bs
                    | otherwise = zapLamIdInfo b : zap_em (n-1) bs


{- *********************************************************************
*                                                                      *
           Computing the "arity" of an expression
*                                                                      *
************************************************************************

Note [Definition of arity]
~~~~~~~~~~~~~~~~~~~~~~~~~~
The "arity" of an expression 'e' is n if
   applying 'e' to *fewer* than n *value* arguments
   converges rapidly

Or, to put it another way

   there is no work lost in duplicating the partial
   application (e x1 .. x(n-1))

In the divergent case, no work is lost by duplicating because if the thing
is evaluated once, that's the end of the program.

Or, to put it another way, in any context C

   C[ (\x1 .. xn. e x1 .. xn) ]
         is as efficient as
   C[ e ]

It's all a bit more subtle than it looks:

Note [One-shot lambdas]
~~~~~~~~~~~~~~~~~~~~~~~
Consider one-shot lambdas
                let x = expensive in \y z -> E
We want this to have arity 1 if the \y-abstraction is a 1-shot lambda.

Note [Newtype arity]
~~~~~~~~~~~~~~~~~~~~
Non-recursive newtypes are transparent, and should not get in the way.
We do (currently) eta-expand recursive newtypes too.  So if we have, say
        newtype T = MkT ([T] -> Int)
and suppose we have
        e = coerce T f
where f has arity 1.  Then: etaExpandArity e = 1;
that is, etaExpandArity looks through the coerce.

When we eta-expand e to arity 1: etaExpand 1 e T
we want to get:                  coerce T (\x::[T] -> (coerce ([T]->Int) e) x)

HOWEVER, note that if you use coerce bogusly you can get
        coerce Int negate
And since negate has arity 2, you might try to eta expand.  But you can't
decompose Int to a function type.   Hence Cast case in `doEtaExpansion`.

Note [The state hack]
~~~~~~~~~~~~~~~~~~~~~
The "state hack" is a heuristic: we treat every lambda whose binder has
type (State# RealWorld) as one-shot, that is, entered at most once, whether
or not we can prove it.  It is implemented by `isStateHackType`, and
consulted via `idStateHackOneShotInfo` and `isOneShotBndr`.  The flag
-fno-state-hack switches it off.

Why do we want it?  After unwrapping the IO newtype, IO code looks like
    f :: Int -> IO ()
    f x = let y = expensive x in \(s :: State# RealWorld) -> ...y...
An IO action is usually run exactly once, so we would like to:

  * Eta-expand f over the `let`, giving
        f = \x s -> let y = expensive x in ...y...
    so that a call (f 3 s) is a saturated call, rather than one that
    allocates a PAP and then applies it.

  * Inline, or float in, the binding for `y` into the \s, so that it is
    allocated only on the path that uses it.

Without the hack we could do neither, because (f 3) might be a shared IO
action that is run many times, and pushing (expensive x) inside the \s
would then recompute it on every run.

The hack also applies to IO functions reached through case branches, as in
    f = \x. let y = <expensive> in
            case x of { True -> foo; False -> \(s :: State# RealWorld) -> e }
where `foo` has arity 1: we want to eta-expand the whole case.

The hack is a guess, and it is sometimes wrong, so it can lose sharing:

(SH1) Explicit sharing.  In
          let act = f 3 in forever act
      `act` is run many times, so after eta-expanding f we recompute
      (expensive 3) on every run.

(SH2) Server loops.  This is the most common way to get bitten, and it is
      worse than (SH1), because the work is repeated on every iteration of
      a loop, not on every run of a shared action.  Consider
          f :: IORef Int -> Int -> IO ()
          f r n = let y    = expensive n
                      loop = do { ...y...; loop }
                  in loop
      After newtype unwrapping, `loop` is a recursive function
          loop = \(s :: State# RealWorld) -> ...y... loop s'
      Its lambda is a State# lambda, so the state hack says it is one-shot.
      But `loop` calls itself: its lambda is entered once per iteration.
      The occurrence analyser believes the one-shot claim, so it marks `y`
      as occurring once and not inside a lambda (Once, not OnceL), and the
      Simplifier inlines `y` into `loop` (preInlineUnconditionally).  The
      result is
          f = \r n s -> joinrec { loop s = ...(expensive n)... jump loop s' }
                        in jump loop s
      which recomputes (expensive n) on every iteration.  With
      -fno-state-hack, `y` stays outside the loop and is computed once.

      Note that eta-expanding `f` is not the problem: that moves `y` only
      under f's own new lambdas, never into the body of `loop`.  The problem
      is the one-shot claim for the lambda of the recursive function `loop`.

(SH3) The state hack and -fpedantic-bottoms.  The flag -fpedantic-bottoms does
  /not/ switch off the state hack.  For example, even with -fpedantic-bottoms
  we eta-expand
      f = \x. case x of { True  -> \(s :: State# RealWorld). e1
                        ; False -> \(s :: State# RealWorld). e2 }
  to arity 2, so (f undefined) `seq` () converges.  Being pedantic about
  this would make IO code dramatically slower.  The user's guide entry for
  -fpedantic-bottoms therefore says "but see also -fno-state-hack": to be
  fully pedantic, use both flags.

A user who is bitten can use -fno-state-hack on the offending module.
Conversely, GHC.Exts.oneShot lets a programmer assert one-shot-ness without
relying on the hack; see Note [The one-shot state monad trick] in
GHC.Utils.Monad.

Note [ArityType]
~~~~~~~~~~~~~~~~
ArityType can be thought of as an abstraction of an expression.
The ArityType
   AT [ (IsCheap,     NoOneShotInfo)
      , (IsExpensive, OneShotLam)
      , (IsCheap,     OneShotLam) ] Dunno)

abstracts an expression like
   \x. let <expensive> in
       \y{os}.
       \z{os}. blah

In general we have (AT lams div).  Then
* In lams :: [(Cost,OneShotInfo)]
  * The Cost flag describes the part of the expression down
    to the first (value) lambda.
  * The OneShotInfo flag gives the one-shot info on that lambda.

* If 'div' is dead-ending ('isDeadEndDiv'), then application to
  'length lams' arguments will surely diverge, similar to the situation
  with 'DmdType'.

ArityType is the result of a compositional analysis on expressions,
from which we can decide the real arity of the expression (extracted
with function exprEtaExpandArity).

We use the following notation:
  at  ::= \p1..pn.div
  div ::= T | x | ⊥
  p   ::= (c o)
  c   ::= X | C    -- Expensive or Cheap
  o   ::= ? | 1    -- NotOneShot or OneShotLam
We may omit the \. if n = 0.
And ⊥ stands for `AT [] botDiv`

Here is an example demonstrating the notation:
  \(C?)(X1)(C1).T
stands for
   AT [ (IsCheap,NoOneShotInfo)
      , (IsExpensive,OneShotLam)
      , (IsCheap,OneShotLam) ]
      topDiv

See the 'Outputable' instance for more information. It's pretty simple.

How can we use ArityType?  Example:
      f = \x\y. let v = <expensive> in
          \s(one-shot) \t(one-shot). blah
      'f' has arity type \(C?)(C?)(X1)(C1).T
      The one-shot-ness means we can, in effect, push that
      'let' inside the \st, and expand to arity 4

Suppose f = \xy. x+y
Then  f             :: \(C?)(C?).T
      f v           :: \(C?).T
      f <expensive> :: \(X?).T

Here is what the fields mean. If an arbitrary expression 'f' has
ArityType 'at', then

 * If @at = AT [o1,..,on] botDiv@ (notation: \o1..on.⊥), then @f x1..xn@
   definitely diverges. Partial applications to fewer than n args may *or
   may not* diverge.  Ditto exnDiv.

 * If `f` has ArityType `at` we can eta-expand `f` to have
   (arityTypeArity (workSafeArityType at)) arguments without losing sharing,
   provided its type allows it. `workSafeArityType` trims `at` at the first
   lambda that is not one-shot and has expensive work before it.
   See Note [SafeArityType].

   NB 'f' is an arbitrary expression, eg @f = g e1 e2@.  This 'f' can have
   arity type @AT oss _@, with @length oss > 0@, only if e1 e2 are themselves
   cheap.

 * In both cases, @f@, @f x1@, ... @f x1 ... x(n-1)@ are definitely
   really functions, or bottom, but *not* casts from a data type, in
   at least one case branch.  (If it's a function in one case branch but
   an unsafe cast from a data type in another, the program is bogus.)
   So eta expansion is dynamically ok.

Wrinkles

* Wrinkle [Bottoming functions]: we are happy to push work inside a lambda
  whose body diverges.  For example, this is fine (see test
  stranal/sigs/BottomFromInnerLambda)
       let x = <expensive> in \y. error (g x y)
       ==> \y. let x = <expensive> in error (g x y)
  This may duplicate the work of <expensive>, if the partial application is
  shared and called many times.  But every such call is certain to diverge
  (or throw), so the duplicated work is bounded by the number of exceptions
  raised.  We rely on this in several places:
    * `safeArityType` does not trim a dead-end ArityType for work
      (unless -fpedantic-bottoms is on);
      see Note [Eta expansion of bottoming functions]
    * In `cheapArityType`, `arity_app` ignores the cost of the argument
      if the function is a dead end
    * In `cheapArityType`, we look through a let if its body is a dead end

  Idea: perhaps we could enforce this invariant with
     data Arity Type = TopAT [(Cost, OneShotInfo)] | DivAT [Cost]


Note [SafeArityType]
~~~~~~~~~~~~~~~~~~~~
The function `safeArityType` trims an `ArityType` to return a "safe" arity type,
for which we use a type synonym SafeArityType.  It is "safe" in two senses:
  * Work-safe
  * Type-safe
and hence

  *** we can always eta-expand an expression to its SafeArityType ***

(except for representation-polymorphic arrows: see (AIB2) in
Note [Arity invariants for bindings]).

(WorkSafe)  A SafeArity type reflects the arity of the expression, whereas
   a regular ArityType might have more lambdas in its [ATLamInfo] that the
   (cost-free) arity of the expression. See Note [Definition of arity]

  For example
     \x.\y.let v = expensive in \z.\w. blah
  has
     arityType = AT [C?, C?, X?, C?] Top
  But the expression actually has arity 2, not 4, because of the X.
  See `workSafeArityType` for more examples.
  So safeArityType will trim it to (AT [C?, C?] Top), whose [ATLamInfo]
  now reflects the (cost-free) arity of the expression

(TypeSafe) `safeArityType` uses `trimArityTypeTy` to ensure that the type doesn't
  prevent eta-expansion.   For example, we can't eta-expand
      \a. (\b. blah) |> co
  where co :: (Int -> Bool) ~ F Int      -- F is a type family
  See Note [Arity trimming].  NB: `exprEtaExpandArity` returns an ArityType
  that is work-safe but not type-safe, for efficiency reasons; see
  Note [Arity trimming] again.

Why do we ever need an "unsafe" ArityType, such as the example above?
Because its (cost-free) arity may increased by `combineWithCallCards`
in `findRhsArity`. See Note [Combining arity type with demand info].

Thus the function `arityType` returns a regular "unsafe" ArityType, that
goes deeply into the lambdas (including under IsExpensive). But that is
very local; most ArityTypes are indeed "safe".  We use the type synonym
SafeArityType to indicate where we believe the ArityType is safe.

IMPORTANT: dead ends! See Note [Eta expansion of bottoming functions]

Note [Eta expansion of bottoming functions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose the ArityType ends in a dead-end divergence
e.g. (test dmdanal/sigs/BottomFromInnerLambda):
       f = \x. let { v = expensive x } in \y. error (g v y)
Here `arityType` gives (AT [C?, X?] Bot). Then `safeArityType` does /not/
trim it.

Instead we accept arity 2, and (as a result) eta-expand `f` to
       f = \x y. let { v = expensive x } in error (g v y)
This may duplicate work; in a call (map (f 77) xs), we'll repeat the computation
of (expensive 77) for each element of `xs`.  But since `f` diverges, every such
call is certain to diverge (or throw), so the duplicated work is bounded by the
number of exceptions raised.  In exchange, we get a much better arity, in which
the divergence is visible.

Moreover, this arity matches what `exprBotStrictness_maybe` sees, which takes no
account of work.  If we trim, DmdAnal and CprAnal (which trim their signatures to
idArity) see no divergence, while `exprBotStrictness_maybe` does, which leads to
inconsistencies (#28300 item 3), about which Lint warns; see
Note [Checking for missed bottoms] in GHC.Core.Lint.

Wrinkles:

(EBF1) The exemption is switched off when `-fpedantic-bottoms` is on.  If the
  work is a (lazy) let, as in `f` above, the exemption would be fine:
  eta-expansion cannot change whether (f 3) converges.  But if the work is
  the evaluation of something that might diverge, eta-expansion does change
  semantics, and an ArityType does not distinguish the two.
  See (PB3) in Note [Pedantic bottoms].

(EBF2) It is good if arity analysis sees the divergence that demand analysis
  sees.  Otherwise arity analysis may want to eta-expand a function with a
  bottoming demand signature beyond the depth of that signature.  That would
  be quite wrong, and `findRhsArity` prevents it (see `cap_arity`, and (IDA1)
  in Note [idArity varies independently of dmdTypeDepth]).  But it is better
  not to rely on that backstop: if arity analysis sees the divergence, the
  binder gets its bottoming signature right away, without waiting for demand
  analysis.  We can't guarantee to see all the divergence that demand analysis
  sees, but we try.
  Example (T28300e), compiled with -fhpc:
       f = \x. <hpc-tick> (error "boom")      -- called as (f a b)
  Demand analysis looks through the tick, and gives `f` the signature <B>b.
  If `arityType` stopped at the code tick, it would not see the divergence,
  and `combineWithCallCards` would use the call demand to add a lambda,
  \??.T.  So `arityType` lets an ArityType with no lambdas through a code
  tick; see Note [Arity of ticked expressions].  That moves no lambda across
  the tick (which we must never do), but it keeps the divergence visible.

(EBF3) The exemption lives in `safeArityType`, after it has trimmed the
  ArityType to the typeArity, and /not/ in `workSafeArityType`.  Why?

  * The argument above ("every call that repeats the work diverges") holds
    only if applying `f` to as many arguments as its /type/ allows reaches
    the dead end.  If the type hides some of the lambdas, that may not be so:
        type instance F Int = Int -> Int
        f :: Int -> Bool -> F Int
        f = \x. case expensive x of v -> (woo v |> co)
                -- woo :: Int -> Bool -> Int -> Int diverges after 3 args
    Here arityType gives (AT [C?, X?, C?] Bot), but typeArity is 2, so we
    can eta-expand `f` to arity 2 but no further: (f 1 True) returns a
    function and does not diverge.  Trimming to the typeArity first gives
    (AT [C?, X?] Top); that is not a dead end, so `workSafeArityType` trims
    it to (AT [C?] Top), arity 1, as it should.  Applying the exemption first
    would give arity 2, and (f 1) would recompute (expensive 1) on every call.

  * The other callers of `workSafeArityType` do not trim to the typeArity:
    `exprEtaExpandArity` deliberately does not, for efficiency (see Note
    [Arity trimming]); and `arityTypeAppIsCheap` is given the untrimmed
    ArityTypes of local functions by the `Let` equations of `arityType`.  If
    `workSafeArityType` had the exemption, both would suffer from the problem
    above: `exprEtaExpandArity` could eta-expand over expensive work, and
    `arityTypeAppIsCheap` could regard as cheap a partial application that does
    expensive work and then returns normally.

  * `safeArityType` is given the ArityEnv, so that it can switch off the
    exemption when -fpedantic-bottoms is on; see (EBF1).

(EBF4) The argument above relies on actually eta-expanding `f`.  Once `f` has
  two lambdas, a call that does not reach the dead end, such as (f 77 `seq` ()),
  is a partial application, and does no work at all.  But there are cases in
  which we give `f` the greater arity and yet do not eta-expand it:

  * With -fno-do-lambda-eta-expansion, `tryEtaExpandRhs` records the arity and
    the bottoming signature on `f`, but leaves its right-hand side alone.

  * A bottoming join point gets its arity from `findRhsArity`, and
    hence from `safeArityType`, but join points are never eta-expanded; see
    Note [Do not eta-expand join points].

  * Eta-expansion stops at an arrow whose argument has no fixed runtime
    representation, which may come before the dead end; see (AIB2) in
    Note [Arity invariants for bindings].

  In these cases (f 77) still computes (expensive 77), and returns normally;
  but because `f` has arity 2, or a bottoming signature, we treat (f 77) as
  cheap; see `isCheapApp`.  So, for example, in
       \q. let g = f q in \y. h g y
  we may eta-expand over the binding of `g`, and then compute (expensive q)
  once for each `y`, although nothing diverges.  Similarly we may discard the
  `seq` in (f 77 `seq` ()), and never compute (expensive 77) at all.

  We accept this.  Without -fpedantic-bottoms we are relaxed about duplicating
  (or discarding) work that is "on the way to" a bottom, and this is another
  example; it loses sharing, but it does not give a wrong answer.

Note [Pedantic bottoms]
~~~~~~~~~~~~~~~~~~~~~~~
GHC does some eta-expansions that are technically unsound w.r.t. bottom,
including those in Note [Eta expansion of bottoming functions], because they
improve arities... a lot!  The flag -fpedantic-bottoms (off by default) restores
technically correct behaviour at the cost of efficiency.  This Note explains.

It's mostly to do with eta-expansion.  Consider

   f = \x -> case x of
               True  -> \s -> e1
               False -> \s -> e2

This happens all the time when f :: Bool -> IO (). In this case we do eta-expand,
in order to get that \s to the top, and give f arity 2.

This isn't really right in the presence of seq.  Consider
        (f bot) `seq` 1

This should diverge!  But if we eta-expand, it won't.  We ignore this "problem"
(unless -fpedantic-bottoms is on), because being scrupulous would lose an
important transformation for many programs. (See #5587 for an example.)

Consider also
        f = \x -> error "foo"
Here, arity 1 is fine.  But if it looks like this (see #22068)
        f = \x -> case x of
                        True  -> error "foo"
                        False -> \y -> x+y
then we get arity 2.  Again, technically, this isn't quite right, because
        (f True) `seq` 1
should diverge, but it'll converge if we eta-expand f.  Nevertheless, we
do so; it improves some programs significantly, and increasing convergence
isn't a bad thing.

Here are the details:

(PB1) Regardless of `-fpedantic-bottoms` we never move a lambda outside a
  known-bottom case expression:
       case undefined of { (a,b) -> \y -> e }
  This showed up in #5557.  See the `Case` equation of `arityType`.

  The Simplifier discards the alternatives of a case whose scrutinee is
  visibly bottom, giving (case undefined of {}); see Note [Trimming the
  continuation for bottoming functions] in GHC.Core.Opt.Simplify.Iteration.
  So `arityType` just returns a bottoming ArityType for a case with no
  alternatives.  It does not test whether the scrutinee is bottom when
  there /are/ alternatives: that is very rare, because `arityType` is
  usually called on the output of the Simplifier; and it does not matter
  much if we miss it, because of (PB2).  (We used to make such a test, but it
  dates from the time before Core had empty case expressions.)

(PB2) Again in the `Case` equation of `arityType` we can use `alts_type` unchanged
  (allowing eta-expansion outside the case) if
  * The scrutinee is okForSpeculation, or
  * More liberally, `-fpedantic-bottoms` is OFF, and the scrutinee is cheap
    (e.g. a variable). See #2915 for an example.

(PB3) When `-fpedantic-bottoms` is ON we have to be careful of #28300, item 5:
       f = \x. case (g x) of r -> \y. error (h r y)
  where `g` is an ordinary, possibly-diverging function.  Without
  `-fpedantic-bottoms` we eta-expand `f` to arity 2: `addWork` marks the \y as
  expensive, but `safeArityType` does not trim a dead-end ArityType; see
  Note [Eta expansion of bottoming functions].  But with pedantic bottoms we want
  (f 3 `seq` ()) to evaluate (g 3)!

  So when `-fpedantic-bottoms` is ON, `safeArityType` has no exemption for dead
  ends.  It trims the ArityType at the first lambda that is marked as expensive
  (and is not one-shot), so `f` gets \(C?).T, i.e. arity 1.  It must use topDiv:
  (f 3) does not diverge.  Sadly an ArityType just isn't expressive enough to say
  "diverges after two args, but don't eta-expand beyond one"; so we lose the
  information that `f` diverges.

  Notice that here the purpose of the trimming is not work-safety: it is to avoid
  moving a possibly-diverging evaluation under a lambda.  But an ArityType records
  only the Cost of what happens before each lambda, not whether it might diverge,
  so we treat all work alike.  That is conservative: with `-fpedantic-bottoms` we
  lose the benefits of Note [Eta expansion of bottoming functions] altogether,
  even for
       f = \x. let { v = expensive x } in \y. error (g v y) where
  eta-expansion would be fine because `v` is a thunk.

  Doing this in `safeArityType` deals with every way in which a
  possibly-diverging evaluation can precede a lambda.  Another one is an
  argument of unlifted type, which is evaluated before the call:
       f = \x. woo (g# x)        -- g# :: Int -> Int#
                                 -- woo :: Int# -> Int -> a, diverges after 2 args
  Here `arityType` gives \(C?)(X?).⊥, and `safeArityType` trims it to \(C?).T.

  See tests T28300c, T28300d, T28300h, T28300j.

(PB4) When `-fpedantic-bottoms` is ON, (PB3) may give a bottoming function an
  arity smaller than the depth of its demand signature:
       g = \x. woo (g# x)        -- Arity 1, by (PB3)
                                 -- Dmd sig <L><L>b
  See Note [idArity varies independently of dmdTypeDepth].
  So when `-fpedantic-bottoms` is ON, `envIdArityType` is careful to trim the
  ArityType of a bottoming function to its arity.  In this case
       envIdArityType g  =   \(C?).T     -- Because `g` has arity 1

  When a pass like float-out or exitification uses `exprBotStrictness_maybe`
  to attach a demand signature to a fresh Id (such as `g` above), it must /not/
  attempt to set the arity as well, because we don't know what its (safe)
  arity is: `exprBotStrictness_maybe` takes no account of -fpedantic-bottoms.
  See (BF8) in Note [Bottoming floats] in GHC.Core.Opt.SetLevels.

  See tests T28300i, T28300k.

(PB5) There also is an interaction with Note [Combining arity type with demand info],
  outlined in Wrinkle (CAD1).

(PB6) Note that the state hack applies even if `-fpedantic-bottoms` is on.
  See (SH3) in Note [The state hack].
-}

--------------------------------------------------------------------------------
-- | The analysis lattice of arity analysis. It is isomorphic to
--
-- @
--    data ArityType'
--      = AEnd Divergence
--      | ALam OneShotInfo ArityType'
-- @
--
-- Which is easier to display the Hasse diagram for:
--
-- @
--  ALam OneShotLam at
--          |
--      AEnd topDiv
--          |
--  ALam NoOneShotInfo at
--          |
--      AEnd exnDiv
--          |
--      AEnd botDiv
-- @
--
-- where the @at@ fields of @ALam@ are inductively subject to the same order.
-- That is, @ALam os at1 < ALam os at2@ iff @at1 < at2@.
--
-- The diagram is only approximate; 'andArityType' departs from it in two ways:
--
-- * @AEnd exnDiv < ALam os at@ holds only if @at@ does not itself end in
--   'botDiv'.  For example @\\.x@ and @\\1.⊥@ are incomparable; their least
--   upper bound is @\\1.x@, not @\\1.⊥@ (#28333).
--
-- * When combining @\\.T@ with a type that has lambdas, the result depends
--   on @-fpedantic-bottoms@, not on the one-shot info:
--
--     - Without the flag we keep the lambdas (marked as expensive), so
--       combining with @\\?.T@ gives @\\?.T@, not @\\.T@.
--
--     - With the flag we drop the lambdas, so
--       combining with @\\1.T@ gives @\\.T@, not @\\1.T@.
--
-- See Note [Combining case branches: andWithTail].
--
-- Why the strange Top element?
--   See Note [Combining case branches: optimistic one-shot-ness]
--
-- We rely on this lattice structure for fixed-point iteration in
-- 'findRhsArity'. For the semantics of 'ArityType', see Note [ArityType].
data ArityType  -- See Note [ArityType]
  = AT ![ATLamInfo] !Divergence
    -- ^ `AT oss div` is an abstraction of the expression, which describes
    -- its lambdas, and how much work appears where.
    -- See Note [ArityType] for more information
    --
    -- If `div` is dead-ending ('isDeadEndDiv'), then application to
    -- `length os` arguments will surely diverge, similar to the situation
    -- with 'DmdType'.
  deriving Eq

type ATLamInfo = (Cost,OneShotInfo)
     -- ^ Info about one lambda in an ArityType
     -- See Note [ArityType]

type SafeArityType = ArityType -- See Note [SafeArityType]

data Cost = IsCheap | IsExpensive
          deriving( Eq )

allCosts :: (a -> Cost) -> [a] -> Cost
allCosts f xs = foldr (addCost . f) IsCheap xs

addCost :: Cost -> Cost -> Cost
addCost IsCheap IsCheap = IsCheap
addCost _       _       = IsExpensive

-- | This is the BNF of the generated output:
--
-- @
-- @
--
-- We format
-- @AT [o1,..,on] topDiv@ as @\o1..on.T@ and
-- @AT [o1,..,on] botDiv@ as @\o1..on.⊥@, respectively.
-- More concretely, @AT [NOI,OS,OS] topDiv@ is formatted as @\?11.T@.
-- If the one-shot info is empty, we omit the leading @\.@.
instance Outputable ArityType where
  ppr (AT oss div)
    | null oss  = pp_div div
    | otherwise = char '\\' <> hcat (map pp_os oss) <> dot <> pp_div div
    where
      pp_div Diverges = char '⊥'
      pp_div ExnOrDiv = char 'x'
      pp_div Dunno    = char 'T'
      pp_os (IsCheap,     OneShotLam)    = text "(C1)"
      pp_os (IsExpensive, OneShotLam)    = text "(X1)"
      pp_os (IsCheap,     NoOneShotInfo) = text "(C?)"
      pp_os (IsExpensive, NoOneShotInfo) = text "(X?)"

mkBotArityType :: [OneShotInfo] -> ArityType
mkBotArityType oss = AT [(IsCheap,os) | os <- oss] botDiv

botArityType :: ArityType
botArityType = mkBotArityType []

topArityType :: ArityType
topArityType = AT [] topDiv

-- | The number of value args for the arity type
arityTypeArity :: SafeArityType -> Arity
arityTypeArity (AT lams _) = length lams

safeArityType :: ArityEnv -> Type -> ArityType -> SafeArityType
-- ^ Assuming this ArityType is all we know, find the arity of
-- the function, and trim the argument info (and Divergence)
-- to match that arity. See Note [SafeArityType]
-- The Type is the type of the expression whose ArityType this is;
-- we trim to its typeArity
-- The ArityEnv is used only to see if -fpedantic-bottoms is on
safeArityType env ty at
  | isDeadEndDiv div
  , not (pedanticBottoms env)  -- See (PB3) in Note [Pedantic bottoms]
  = at'       -- No work-trimming for dead ends;
              -- see Note [Eta expansion of bottoming functions]
  | otherwise
  = workSafeArityType at'
  where
    -- Trim to the typeArity first, so that we exempt a dead end only if
    -- it survives that trimming; see (EBF3) in
    -- Note [Eta expansion of bottoming functions]
    at'@(AT _ div) = trimArityTypeTy ty at

workSafeArityType :: ArityType -> ArityType
-- ^ Like `safeArityType`, but trims only to make the ArityType work-safe,
-- not type-safe.  See (WorkSafe) in Note [SafeArityType].
-- Unlike `safeArityType` it has no exemption for dead ends;
-- see (EBF3) in Note [Eta expansion of bottoming functions].
--
-- We trim at the first lambda that is not one-shot, if there is any work
-- before it.  Remember that the Cost on a lambda is the work done before
-- that lambda is reached (see `floatIn`).  If we trim at all, the Divergence
-- becomes topDiv: a dead-end claim about the full-length ArityType is false
-- for the shorter one.  Examples:
--
-- * f = \x. let v = expensive x in \y. blah
--   ArityType: [(C,x), (X,y)].  We trim to [(C,x)], arity 1: if we
--   eta-expanded f to arity 2, we would recompute `expensive x` for
--   every application of the partial application (f 3).
--
-- * f = \x. let v = expensive x in (\(s::State# RealWorld). blah)
--   ArityType: [(C,x), (X,s1)], where \s is one-shot (the state hack;
--   see Note [The state hack]). No trimming: we assume that
--   (f 3) is applied to a state token at most once, so eta-expanding
--   f to arity 2 does not duplicate `expensive x`.
--
-- * f = \x. let v = expensive x in \(s::State# RealWorld). \y. blah
--   ArityType: [(C,x), (X,s1), (C,y)].  We trim to [(C,x), (X,s1)],
--   arity 2: the work is still "pending" when we reach \y, which is
--   not one-shot.  Hence the accumulated Cost in `go`.
workSafeArityType at@(AT lams _)
  = case go 0 IsCheap lams of
      Nothing -> at  -- No trimming needed
      Just ar -> AT (take ar lams) topDiv
 where
   go :: Arity -> Cost -> [(Cost,OneShotInfo)] -> Maybe Arity
   go _ _ [] = Nothing
   go ar ch1 ((ch2,os):lams)
      = case (ch1 `addCost` ch2, os) of
          (IsExpensive, NoOneShotInfo) -> Just ar
          (ch,          _)             -> go (ar+1) ch lams

infixl 2 `trimArityType`

trimArityType :: Arity -> ArityType -> ArityType
-- ^ Trim an arity type so that it has at most the given arity.
-- Any excess 'OneShotInfo's are truncated to 'topDiv', even if
-- they end in 'ABot'.  See Note [Arity trimming]
trimArityType max_arity at@(AT lams _)
  | null lams                     = at  -- Avoid forcing max_arity if poss
  | lams `lengthAtMost` max_arity = at
  | otherwise                     = AT (take max_arity lams) topDiv  -- (AT1)

trimArityTypeTy :: Type -> ArityType -> ArityType
-- ^ (trimArityTypeTy ty at) = trimArityType (typeArity ty) at
-- but it looks only as far into `ty` as it needs to.
-- That matters because walking down a type may involve instantiating many
-- nested newtypes, e.g. StateT s1 (StateT s2 (StateT s3 IO)) a, and
-- typically `at` has only one or two lambdas.  Test T18223.
trimArityTypeTy ty at@(AT lams _)
  | lams `leLength` one_shots = at   -- Common case, no trimming
  | otherwise                 = AT (takeList one_shots lams) topDiv -- (AT1)
  -- `leLength` stops at the shorter list, so we look at
  -- no more than (length lams) arrows of `ty`
  where
    one_shots = typeOneShots ty   -- Computed lazily

data ArityOpts = ArityOpts
  { ao_ped_bot :: !Bool     -- See Note [Pedantic bottoms]
  , ao_dicts_cheap :: !Bool -- See Note [Eta expanding through dictionaries]
  }

-- | The Arity returned is the number of value args the
-- expression can be applied to without doing much work
exprEtaExpandArity :: HasDebugCallStack => ArityOpts -> CoreExpr -> ArityType
-- exprEtaExpandArity is used when eta expanding
--      e  ==>  \xy -> e x y
-- The result is work-safe, but not necessarily type-safe: unlike
-- findRhsArity, we do not trim to the typeArity; see Note [Arity trimming]
exprEtaExpandArity opts e
  = workSafeArityType $
    arityType (findRhsArityEnv opts False) e
      -- workSafeArityType: we do not trim to the typeArity of `e`, so the
      -- result may be more than `etaExpand` can deliver (#28287). E.g.
      --       case unsafeEqualityProof of UnsafeRefl co -> (\x y. e) |> co
      --       where co :: (a -> b -> c) ~R# Any
      -- That's fine: `etaExpandAT` reports what it actually achieved.
      -- Trimming here would be expensive: it walks the type of `e`, which
      -- may have many nested newtypes (test T18223)

{- *********************************************************************
*                                                                      *
                   findRhsArity
*                                                                      *
********************************************************************* -}

findRhsArity :: ArityOpts -> RecFlag -> Id -> CoreExpr
             -> (Bool, SafeArityType)
-- This implements the fixpoint loop for arity analysis
-- See Note [Arity analysis]
--
-- The Bool is True if
--        the returned arity is greater than (exprArity rhs)
-- so the caller should do eta-expansion
-- NB: `exprArity`, not `manifestArity`:
--     a PAP such as (\x. f x), where f has arity 3, has exprArity 3,
--     so we do not eta-expand it to (\x y z. f x y z)
--     See Note [Do not eta-expand PAPs] in GHC.Core.Opt.Simplify.Utils
--
-- That Bool is never True for join points, which are never eta-expanded
--
-- Returns an SafeArityType that is guaranteed trimmed to typeArity of 'bndr'
--         See Note [Arity trimming]

findRhsArity opts is_rec bndr rhs
  | isJoinId bndr
  = (False, arity_type)
    -- False: see Note [Do not eta-expand join points]
    -- But do return the correct arity and bottom-ness, because
    -- these are used to set the bndr's IdInfo (#15517)
    -- (JP2b) in Note [Invariants on join points] in GHC.Core
    -- Apart from that, join points are treated just like other bindings;
    -- see Note [Arity for recursive join bindings]

  | otherwise
  = (arity_increased, arity_type)
    -- arity_increased: eta-expand if the analysis finds a greater arity
    -- than exprArity, which already takes account of PAPs
  where
    old_arity = untrimmedExprArity rhs
      -- See Note [Do not eta-expand PAPs] in GHC.Core.Opt.Simplify.Utils
      -- We need not trim old_arity to the typeArity of bndr_ty (as
      -- exprArity would): we use it only to compare with the arity of
      -- arity_type, which is already trimmed to that typeArity.
      -- If old_arity exceeds it, then arity_increased is False either way.
      -- So, purely as an optimisation, we use untrimmedExprArity

    init_env :: ArityEnv
    init_env = findRhsArityEnv opts (isJoinId bndr)

    arity_type = case is_rec of
                    Recursive    -> go 0 botArityType  -- See (AA3)
                    NonRecursive -> step init_env
    arity_increased = arityTypeArity arity_type > old_arity

    bndr_ty        = idType bndr
    bndr_sig       = idDmdSig bndr
    use_call_cards = useSiteCallCards bndr

    cap_arity :: ArityType -> ArityType
    -- If the incoming `bndr` already has a /bottoming/ demand signature, never return
    -- an arity greater than the depth of that signature.  See (IDA1) in
    -- Note [idArity varies independently of dmdTypeDepth]
    cap_arity at
      | isDeadEndSig bndr_sig = trimArityType (dmdSigDepth bndr_sig) at
      | otherwise             = at

    step :: ArityEnv -> SafeArityType
    step env = cap_arity                 $
               safeArityType env bndr_ty $ -- See Note [Arity invariants for bindings]
               combineWithCallCards env (arityType env rhs) use_call_cards
       -- cap_arity: do not exceed the depth of a bottoming signature (IDA1)
       -- safeArityType: also trims to the type-arity of bndr_ty
       --                see Note [Trim arity inside the loop]
       -- combineWithCallCards: take account of the demand on the
       -- binder.  Perhaps it is always called with 2 args
       --   let f = \x. blah in (f 3 4, f 1 9)
       -- f's demand-info says how many args it is called with

    -- The fixpoint iteration (go), done for recursive bindings. We
    -- always do one step, but usually that produces a result equal
    -- to old_arity, and then we stop right away, because old_arity
    -- is assumed to be sound. In other words, arities should never
    -- decrease.  Result: the common case is that there is just one
    -- iteration
    go :: Int -> SafeArityType -> SafeArityType
    go !n cur_at@(AT lams div)
      | not (isDeadEndDiv div)           -- the "stop right away" case
      , length lams <= old_arity = cur_at -- from above
      | next_at == cur_at        = cur_at
      | otherwise
         -- Warn if more than 2 iterations. Why 2? See Note [Exciting arity]
      = warnPprTrace (debugIsOn && n > 2)
            "Exciting arity"
            (nest 2 (ppr bndr <+> ppr cur_at <+> ppr next_at $$ ppr rhs)) $
        go (n+1) next_at
      where
        next_at = step (extendSigEnv init_env bndr cur_at)

combineWithCallCards :: ArityEnv -> ArityType -> [Card] -> ArityType
-- See Note [Combining arity type with demand info]
combineWithCallCards env at@(AT lams div) cards
  | null lams = at
  | otherwise = AT (zip_lams lams oss) div
  where
    oss = map card_to_oneshot cards
    card_to_oneshot n
      | isAtMostOnce n, not (pedanticBottoms env)
         -- Take care for -fpedantic-bottoms;
         -- see Note [Combining arity type with demand info], Wrinkle (CAD1)
      = OneShotLam
      | n == C_11
         -- Safe to eta-expand even in the presence of -fpedantic-bottoms
         -- see Note [Combining arity type with demand info], Wrinkle (CAD1)
      = OneShotLam
      | otherwise
      = NoOneShotInfo
    zip_lams :: [ATLamInfo] -> [OneShotInfo] -> [ATLamInfo]
    zip_lams lams []  = lams
    zip_lams []   oss | isDeadEndDiv div = []  -- Don't bother to eta-expand a
                                               -- bottoming expression; see idArityType
                      | otherwise        = [ (IsExpensive,OneShotLam)
                                           | _ <- takeWhile isOneShotInfo oss]
    zip_lams ((ch,os1):lams) (os2:oss)
      = (ch, os1 `bestOneShot` os2) : zip_lams lams oss

useSiteCallCards :: Id -> [Card]
useSiteCallCards bndr
  = call_arity_one_shots `zip_cards` dmd_one_shots
  where
    call_arity_one_shots :: [Card]
    call_arity_one_shots
      | call_arity == 0 = []
      | otherwise       = C_0N : replicate (call_arity-1) C_01
    -- Call Arity analysis says /however often the function is called/, it is
    -- always applied to this many arguments.
    -- The first C_0N is because of the "however often it is called" part.
    -- Thus if Call Arity says "always applied to 3 args" then the one-shot info
    -- we get is [C_0N, C_01, C_01]
    call_arity = idCallArity bndr

    dmd_one_shots :: [Card]
    -- If the demand info is C(x,C(1,C(1,.))) then we know that an
    -- application to one arg is also an application to three
    dmd_one_shots = case idDemandInfo bndr of
      AbsDmd  -> [] -- There is no use in eta expanding
      BotDmd  -> [] -- when the binding could be dropped instead
      _ :* sd -> callCards sd

    -- Take the *longer* list
    zip_cards (n1:ns1) (n2:ns2) = (n1 `glbCard` n2) : zip_cards ns1 ns2
    zip_cards []       ns2      = ns2
    zip_cards ns1      []       = ns1

{- Note [Arity analysis]
~~~~~~~~~~~~~~~~~~~~~~~~
The motivating example for arity analysis is this:

  f = \x. let g = f (x+1)
          in \y. ...g...

What arity does f have?  Really it should have arity 2, but a naive
look at the RHS won't see that.  You need a fixpoint analysis which
says it has arity "infinity" the first time round.

This example happens a lot; it first showed up in Andy Gill's thesis,
fifteen years ago!  It also shows up in the code for 'rnf' on lists
in #4138.

We do the necessary, quite simple fixed-point iteration in 'findRhsArity',
which assumes for a single binding 'ABot' on the first run and iterates
until it finds a stable arity type. Two wrinkles

(AA1) We often have to ask (see the Case or Let case of 'arityType') whether some
  expression is cheap. In the case of an application, that depends on the arity
  of the application head! That's why we have our own version of 'exprIsCheap',
  'myExprIsCheap', that will integrate the optimistic arity types we have on
  f and g into the cheapness check.

(AA2) Consider this (#18793)

    go = \ds. case ds of
           []     -> id
           (x:ys) -> let acc = go ys in
                     case blah of
                       True  -> acc
                       False -> \ x1 -> acc (negate x1)

  We must propagate go's optimistically large arity to @acc@, so that the
  tail call to @acc@ in the True branch has sufficient arity.  This is done
  by the 'am_sigs' field in 'FindRhsArity', and 'lookupSigEnv' in the Var case
  of 'arityType'.

(AA3) This arity analysis is simple-minded.  It works well for non-recursive
  bindings and for self-recursive ones, but it can't find a fixpoint across a
  /mutually-recursive/ group.  We could fix that, but so far it has never
  proved important enough to do so.

Note [Exciting arity]
~~~~~~~~~~~~~~~~~~~~~
The fixed-point iteration in 'findRhsArity' stabilises very quickly in almost
all cases. To get notified of cases where we need an usual number of iterations,
we emit a warning in debug mode, so that we can investigate and make sure that
we really can't do better. It's a gross hack, but catches real bugs (#18870).

Now, which number is "unusual"? We pick n > 2, because it is common, and
perfectly benign, to need two iterations.  Fixed-point iteration starts with
arity type ⊥ for f.  In the first iteration that makes recursive calls of `f`
look cheap (see `arityTypeAppIsCheap`, and Note [isCheapApp: bottoming
functions] in GHC.Core.Utils), so we may get a larger arity than the fixed
point.  The second iteration, in which `f` no longer looks like a dead end,
then reduces the arity.  (And we need one more `step` to detect that we are
stable.)  We don't want to emit the warning for that.

Note [Trim arity inside the loop]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Here's an example (from gadt/nbe.hs) which caused trouble.
  data Exp g t where
     Lam :: Ty a -> Exp (g,a) b -> Exp g (a->b)

  eval :: Exp g t -> g -> t
  eval (Lam _ e) g = \a -> eval e (g,a)

The danger is that we get arity 3 from analysing this; and the
next time arity 4, and so on for ever.  Solution: use `safeArityType`,
which trims to the typeArity of the binder, on each iteration.

Note [idArity varies independently of dmdTypeDepth]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
In general, an Id `f` has two independently varying attributes:

* f's idArity, and
* the dmdTypeDepth of f's demand signature

For example, if f's demand signature is <L><L>, f's arity could in principle be
greater than, or less than 2. Why?  Because both are conservative
approximations:

* Arity n means "does no expensive work until applied to at least n args"
  (e.g. (f x1..xm) is cheap to bring to HNF for m<n)

* Dmd sig with n args means "here is how to transform the incoming demand
  when applied to n args".  This is /semantic/ property, unrelated to
  arity. See GHC.Types.Demand Note [Understanding DmdType and DmdSig]

(IDA1) However, in the case of a /bottoming/ signature, f : <L><L>b, we can't
  have an arity > 2, because an application to two arguments should /definitely/
  return bottom, and arity > 2 says that it definitely /won't/ return bottom.
  So for a bottoming demand signature we require
           arity <= dmdSigDepth
  Lint checks this constraint, in `GHC.Core.Lint.lintLetBind`.

  Indeed, if `f` is advertised as having a demand signature <L><L>b, we must
  /never/ give it arity > 2.  Reason: we might already have transformed
      f True "hello" False  --->   case (f True "hello") of {}
  since `f` diverges when applied to two arguments. If we now eta-expand `f`
  to arity 3, that (f True "hello") becomes a partial application, and we
  return to those empty alternatives.  Yikes!

  Thus, when computing the arity in `tryEtaExpandRhs` we are careful to
  honour this constraint; see `cap_arity` in `findRhsArity`.

(IDA2) Similarly, if f : <L><L>b, then f's right-hand side cannot have more
  than two manifest value lambdas
      f = \x y z. blah        -- No!
  because then (f True "hello") is a lambda, which is certainly not bottom.
  So for a bottoming demand signature we also require
           manifestArity rhs <= dmdSigDepth
  Lint checks this constraint too, in `GHC.Core.Lint.lintLetBind`.

  Everything that creates a bottoming signature respects this, because it
  counts the lambdas: e.g. demand analysis discards the divergence if the
  right-hand side has more lambdas than the depth at which it is analysed
  (see `mkDmdSigForArity`).  And nothing subsequently adds lambdas, because
  that would be eta-expansion, which (IDA1) forbids.

This "varies independently" stuff happens mainly for /join points/:

  * We can have (dmdTypeDepth < arity)
    See (DAJ1) in Note [Demand analysis for join points] in GHC.Core.Opt.DmdAnal

  * We can have (dmdTypeDepth > arity)
    See (DAJ2) in Note [Demand analysis for join points] in GHC.Core.Opt.DmdAnal

For /non-join-points/, dmdTypeDepth = arity when the signature is born, in
`GHC.Core.Opt.DmdAnal.dmdAnalRhsSig`.  But it does not stay that way:

  * When there is no signature at all, `nopSig`, dmdTypeDepth = 0.  That's fine.

  * When a join point with (dmdTypeDepth /= arity) is floated to top level, its
    join-point-hood is zapped but its (semantic) demand signature is left
    unchanged (see `zapJoinId`).

  * After demand analysis, the Simplifier may increase the arity of a binding,
    without touching its demand signature, giving (dmdTypeDepth < arity).
    It may do so by eta-expansion (in `tryEtaExpandRhs`), or by inlining a
    binding into a one-shot lambda, thereby merging two lambda groups:
         f = \x y. let w = e in \z{os}. w+z   ==>   f = \x y z. e+z
    Is the old signature still OK?
    - Its strictness part is still sound, because eta-expansion only makes the
      function /more/ defined.
    - But its used-once part may not be: in `f` above, the old signature may
      say that `y` is used at most once, but after the transformation it is
      used once per call of a partial application (f x y).
    That is why we zap used-once info in worker/wrapper, and do a final run of
    demand analysis; see Note [Final Demand Analyser run] in GHC.Core.Opt.DmdAnal.
    (These are also why -fstrictness-before does nothing if -fstrictness is off.)

  * The exception is a /bottoming/ signature: by (IDA1) the Simplifier must
    not increase the arity beyond the signature's depth.  Usually arity
    analysis has no wish to do so: after that many arguments the RHS is a dead
    end, whose ArityType has no lambdas, and `combineWithCallCards` does not
    add lambdas to a dead end.  But that relies on arity analysis seeing the
    divergence that demand analysis saw, and it does not always do so.
    Example (test T28245a):
         f x = h2 (\y -> error (show (x+y)))   -- h2 calls its argument once
    Demand analysis gives `f` a bottoming signature of depth 1; but arity
    analysis ignores the divergence of an argument of a strict function, so
    with a suitable call demand it would eta-expand `f` to arity 2.

    So `findRhsArity` never returns an arity greater than the depth of the
    binder's bottoming signature; see `cap_arity`.  Test T28245d shows what
    goes wrong otherwise.

    There are three other places where a bottoming signature might end up
    shallower than the arity:
      - Demand analysis may give a bottoming signature to a join point that
        already has a greater arity; so it trims the arity.  See (DAJ3) in
        Note [Demand analysis for join points] in GHC.Core.Opt.DmdAnal.
      - `joinPointBinding_maybe`, which turns a binding into a join point,
        /pads/ the signature; see Note [Strictness and join points] in
        GHC.Core.SimpleOpt for why that is OK.
      - Worker/wrapper gives the worker a deep enough signature; see
        `extra_dmds` in `splitFun` in GHC.Core.Opt.WorkWrap (test T28245b).

Historical note: we used to check in GHC.Core.Lint that dmdTypeDepth <= idArity
for a let-bound identifier. But that means we would have to zap demand
signatures every time we reset or decrease arity.  End of historical note.

Note [Combining arity type with demand info]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
   let f = \x. let y = <expensive> in \p \q{os}. blah
   in ...(f a b)...(f c d)...

* From the RHS we get an ArityType like
    AT [ (IsCheap,?), (IsExpensive,?), (IsCheap,OneShotLam) ] Dunno
  where "?" means NoOneShotInfo

* From the body, the demand analyser (or Call Arity) will tell us
  that the function is always applied to at least two arguments.

Combining these two pieces of info, we can get the final ArityType
    AT [ (IsCheap,?), (IsExpensive,OneShotLam), (IsCheap,OneShotLam) ] Dunno
result: arity=3, which is better than we could do from either
source alone.

The "combining" part is done by `combineWithCallCards`.  It
uses info from both Call Arity and demand analysis.

We may have /more/ call demands from the calls than we have lambdas
in the binding.  E.g.
    let f1 = \x. g x x in ...(f1 p q r)...
    -- Demand on f1 is C(x,C(1,C(1,L)))

    let f2 = \y. error y in ...(f2 p q r)...
    -- Demand on f2 is C(x,C(1,C(1,L)))

We can eta expand f1 to arity 3, but we don't bother to eta-expand
the bottoming f2; see the dead-end case of `zip_lams` in
`combineWithCallCards`.  (In practice the Simplifier will in any case have
trimmed the call to (case f2 p of {}); see Note [Trimming the continuation
for bottoming functions] in GHC.Core.Opt.Simplify.Iteration.)

But we eta-expand only for called-once demands.  Suppose we had
    let f1 = \y. g x x in ...let h = f1 p q in ...(h r1)...(h r2)...

Now we don't want to eta-expand f1 to have 3 args; only two.
Hence the `takeWhile` in `combineWithCallCards`.

Wrinkles:

(CAD1) #24296 exposed a subtle interaction with -fpedantic-bottoms
  (See Note [Pedantic bottoms]). Consider

    let f = \x y. error "blah" in
    f 2 1 `seq` Just (f 3 2 1)
      -- Demand on f is C(x,C(1,C(M,L)))

  Usually, it is OK to consider a lambda that is called *at most* once (so call
  cardinality C_01, abbreviated M) a one-shot lambda and eta-expand over it.
  But with -fpedantic-bottoms that is no longer true: If we were to eta-expand
  f to arity 3, we'd discard the error raised when evaluating `f 2 1`.
  Hence in the presence of -fpedantic-bottoms, we must have C_11 for
  eta-expansion.

Note [Do not eta-expand join points]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
`findRhsArity` never asks to eta-expand a join point.

Like CPR (see Note [Don't w/w join points for CPR] in GHC.Core.Opt.WorkWrap),
a join point can directly benefit from its outer binding's eta-expansion,
without itself being eta-expanded.

Moreover, eta-expanding a join point is fraught with issues like how to
deal with a cast:

    let join $j1 :: IO ()
             $j1 = ...
             $j2 :: Int -> IO ()
             $j2 n = if n > 0 then $j1
                              else ...

    =>

    let join $j1 :: IO ()
             $j1 = (\eta -> ...)
                     `cast` N:IO :: State# RealWorld -> (# State# RealWorld, ())
                                 ~  IO ()
             $j2 :: Int -> IO ()
             $j2 n = (\eta -> if n > 0 then $j1
                                       else ...)
                     `cast` N:IO :: State# RealWorld -> (# State# RealWorld, ())
                                 ~  IO ()

The cast here can't be pushed inside the lambda (since it's not casting to a
function type), so the lambda has to stay, but it can't because it contains a
reference to a join point. In fact, $j2 can't be eta-expanded at all. Rather
than try and detect this situation (and whatever other situations crop up!), we
don't bother; again, any surrounding eta-expansion will improve these join
points anyway, since an outer cast can *always* be pushed inside. By the time
CorePrep comes around, the code is very likely to look more like this:

    let join $j1 :: State# RealWorld -> (# State# RealWorld, ())
             $j1 = (...) eta
             $j2 :: Int -> State# RealWorld -> (# State# RealWorld, ())
             $j2 = if n > 0 then $j1
                            else (...) eta


Note [Arity for recursive join bindings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
  f x = joinrec j 0 = \ a b c -> (a,x,b)
                j n = j (n-1)
        in j 20

Obviously `f` should get arity 4.  But it's a bit tricky:

1. Remember, we don't eta-expand join points; see
   Note [Do not eta-expand join points].

2. But even though we aren't going to eta-expand it, we still want `j` to get
   idArity=4, via the findRhsArity fixpoint.  Then when we are doing findRhsArity
   for `f`, we'll call arityType on f's RHS:
    - At the letrec-binding for `j` we'll whiz up an arity-4 ArityType
      for `j` (See Note [arityType for non-recursive let-bindings]
      in GHC.Core.Opt.Arity)b
    - At the occurrence (j 20) that arity-4 ArityType will leave an arity-3
      result.

3. All this, even though j's /join-arity/ (stored in the JoinId) is 1.
   This is is the Main Reason that we want the idArity to sometimes be
   larger than the join-arity c.f. (JP2b) in Note [Invariants on join points]
   in GHC.Core.

4. Be very careful of things like this (#21755):
     g x = let j 0 = \y -> (x,y)
               j n = expensive n `seq` j (n-1)
           in j x
   Here we do /not/ want eta-expand `g`, lest we duplicate all those
   (expensive n) calls.

   But it's fine: the findRhsArity fixpoint calculation will compute arity-1
   for `j` (not arity 2); and that's just what we want. But we do need that
   fixpoint.

   Historical note: an earlier version of GHC did a hack in which we gave
   join points an ArityType of ABot, but that did not work with this #21755
   case.

5. arityType does not usually expect to encounter free join points;
   see GHC.Core.Opt.Arity Note [No free join points in arityType].
   But consider
          f x = join    j1 y = .... in
                joinrec j2 z = ...j1 y... in
                j2 v

   When doing findRhsArity on `j2` we'll encounter the free `j1`.
   But that is fine, because we aren't going to eta-expand `j2`;
   we just want to know its arity.  So we have a flag am_no_eta,
   switched on when doing findRhsArity on a join point RHS. If
   the flag is on, we allow free join points, but not otherwise.
-}


{- *********************************************************************
*                                                                      *
                   arityType
*                                                                      *
********************************************************************* -}

arityLam :: Id -> ArityType -> ArityType
arityLam id (AT oss div)
  = AT ((IsCheap, one_shot) : oss) div
  where
    one_shot = idStateHackOneShotInfo id

floatIn :: Cost -> ArityType -> ArityType
-- We have something like (let x = E in b),
-- where b has the given arity type.
-- NB: be as lazy as possible in the Cost-of-E argument;
--     we can often get away without ever looking at it
--     See Note [Care with nested expressions]
floatIn ch at@(AT lams div)
  = case lams of
      []                 -> at
      (IsExpensive,_):_  -> at
      (_,os):lams        -> AT ((ch,os):lams) div

addWork :: ArityType -> ArityType
-- Add work to the outermost level of the arity type
addWork at@(AT lams div)
  = case lams of
      []      -> at
      lam:lams' -> AT (add_work lam : lams') div

add_work :: ATLamInfo -> ATLamInfo
add_work (_,os) = (IsExpensive,os)

arityApp :: ArityType -> Cost -> ArityType
-- Processing (fun arg) where at is the ArityType of fun,
-- Knock off an argument and behave like 'let'
arityApp (AT ((ch1,_):oss) div) ch2 = floatIn (ch1 `addCost` ch2) (AT oss div)
arityApp at                     _   = at

-- | Least upper bound in the 'ArityType' lattice.
-- See the haddocks on 'ArityType' for the lattice.
--
-- Used for branches of a @case@.
andArityType :: ArityEnv -> ArityType -> ArityType -> ArityType
andArityType env (AT (lam1:lams1) div1) (AT (lam2:lams2) div2)
  | AT lams' div' <- andArityType env (AT lams1 div1) (AT lams2 div2)
  = AT ((lam1 `and_lam` lam2) : lams') div'
  where
    (ch1,os1) `and_lam` (ch2,os2)
      = ( ch1 `addCost` ch2, os1 `bestOneShot` os2)
        -- bestOneShot: see Note [Combining case branches: optimistic one-shot-ness]

andArityType env (AT [] div1) at2 = andWithTail env div1 at2
andArityType env at1 (AT [] div2) = andWithTail env div2 at1

andWithTail :: ArityEnv -> Divergence -> ArityType -> ArityType
andWithTail env div1 (AT lams2 div2)
  | isDeadEndDiv div1    -- case x of { T -> error; F -> \y.e }
  = AT lams2 (div1 `lubDivergence` div2)
      -- See Note [Combining case branches: andWithTail]
      -- NB: lubDivergence, so that   exnDiv `lub` botDiv = exnDiv   (#28333)
      --     See Note [Precise exceptions in arity analysis]
      --     and botArityType really is a unit for andArityType

  | pedanticBottoms env  -- See Note [Combining case branches: andWithTail]
  = AT [] topDiv

  | otherwise  -- case x of { T -> plusInt <expensive>; F -> \y.e }
  = AT (map add_work lams2) topDiv    -- We know div1 = topDiv
    -- See Note [Combining case branches: andWithTail]

{- Note [Combining case branches: optimistic one-shot-ness]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When combining the ArityTypes for two case branches (with
andArityType) and both ArityTypes have ATLamInfo, then we just combine
their expensive-ness and one-shot info.  The tricky point is when we
have

     case x of True -> \x{one-shot). blah1
               Fale -> \y.           blah2

Since one-shot-ness is about the /consumer/ not the /producer/, we
optimistically assume that if either branch is one-shot, we combine
the best of the two branches, on the (slightly dodgy) basis that if we
know one branch is one-shot, then they all must be.  Surprisingly,
this means that the one-shot arity type is effectively the top element
of the lattice.

Hence the call to `bestOneShot` in `andArityType`.

Here's an example:
  go = \x. let z = go e0
               go2 = \x. case x of
                           True  -> z
                           False -> \s(one-shot). e1
           in go2 x

We *really* want to respect the one-shot annotation provided by the
user and eta-expand go and go2.  In the first fixpoint iteration of
'go' we'll bind 'go' to botArityType (written \.⊥, see Note
[ArityType]).  So 'z' will get arityType \.⊥; so we end up combining
the True and False branches:

      \.⊥ `andArityType` \1.T

That gives \1.T (see Note [Combining case branches: andWithTail],
first bullet).  So 'go2' gets an arityType of \(C?)(C1).T, which is
what we want.

Note [Care with nested expressions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
    arityType (Just <big-expressions>)
We will take
    arityType Just = AT [(IsCheap,os)] topDiv
and then do
    arityApp (AT [(IsCheap os)] topDiv) (exprCost <big-expression>)
The result will be AT [] topDiv.  It doesn't matter what <big-expresison>
is!  The same is true of
    arityType (let x = <rhs> in <body>)
where the cost of <rhs> doesn't matter unless <body> has a useful
arityType.

TL;DR in `floatIn`, do not to look at the Cost argument until you have to.

I found this when looking at #24471, although I don't think it was really
the main culprit.

Note [Precise exceptions in arity analysis]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The Divergence in an ArityType may be `botDiv` (written ⊥ or `b`) or `exnDiv`
(written `x`).  The latter means "diverges, or throws a /precise/ exception"; see
Note [Precise exceptions and strictness analysis] in GHC.Types.Demand.  The
difference matters, because the ArityType of a bottoming function is turned into a
demand signature by `arityTypeBotSigs_maybe`; see `tryEtaExpandRhs` in
GHC.Core.Opt.Simplify.Utils.  If we say `b` when we should say `x`, a caller
may become too strict, and evaluate an argument (thereby throwing an imprecise
exception) before the precise exception is thrown (#28333).

So arity analysis takes care to preserve `exnDiv`:
* `arityTypeBotSigs_maybe` uses the Divergence from the ArityType.
* `andWithTail` combines Divergences with `lubDivergence`.
* An empty case with a visibly-bottoming scrutinee gets the Divergence of the
  scrutinee, e.g. (case raiseIO# e s of {}); see `arityType` and `cheapArityType`.

However, arity analysis is not a precise-exception analysis, and there are gaps in
which GHC may still turn a precise exception into an imprecise one (#28350).
In particular:

(PE1) A scrutinee that /might/ throw a precise exception.  Consider
         f n s = case maybeThrow n s of (# _, _ #) -> error "urk"
      where `maybeThrow` has divergence topDiv, but may call raiseIO#.  We
      give `f` the divergence of the alternatives, namely botDiv, but it
      should be exnDiv.  The demand analyser gets this right, using
      `exprMayThrowPreciseException` and `deferAfterPreciseException`.

      The same happens if the scrutinee /certainly/ throws a precise
      exception, but the case still has alternatives.  That is rare: see (PB1)
      in Note [Pedantic bottoms].

(PE2) An empty case whose scrutinee is not visibly bottom
         case h (\_ s' -> raiseIO# exn s') m s of {}
      We return botDiv, but the scrutinee might throw a precise exception.

      How can such an empty case arise?  Suppose
         k y s = h (\_ s' -> raiseIO# exn s') y s
      where demand analysis gives `k` a bottoming signature `<L><L>x`, but
      `h` has divergence topDiv.  Given (case k m s of alts) the Simplifier
      discards the `alts`, because the scrutinee is a dead end.  If `k` is
      then inlined, we get the empty case above, whose scrutinee is no
      longer visibly bottom.

(PE3) An empty case whose scrutinee applies a bottoming function under a code
      tick, such as an SCC
         case (scc<foo> throwIt) e s of {}    -- throwIt has signature <L><L>x
      `exprIsDeadEnd` looks through all ticks, so it sees that the scrutinee
      is bottom; that is how the Simplifier comes to discard the alternatives.
      But `arityType` and `cheapArityType` give up on a code tick around a
      function; see (ATE1) in Note [Arity of ticked expressions].  So they do
      not see the scrutinee's exnDiv, and we return botDiv.

In all three cases demand analysis later computes the correct signature, so
the gap is visible only if the signature from arity analysis survives, e.g.
with -fno-strictness.  Fixing (PE1) and (PE2) would need something like
`exprMayThrowPreciseException` (which lives in GHC.Core.Opt.DmdAnal, and
needs FamInstEnvs) in arity analysis.  Fixing (PE3) needs `arityType` to
cope with a code-ticked function that is applied to enough arguments.
Ticket #28350 documents these gaps.

Note [Combining case branches: andWithTail]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When combining the ArityTypes for two case branches (with andArityType)
and one side or the other has run out of ATLamInfo; then we get
into `andWithTail`.

* If one branch is guaranteed bottom (isDeadEndDiv), we just take
  the other. Consider   case x of
             True  -> \x.  error "urk"
             False -> \xy. error "urk2"

  Remember: \o1..on.⊥ means "if you apply to n args, it'll definitely
  diverge".  So we need \??.⊥ for the whole thing, the /max/ of both
  arities.

  We keep the lambdas of the other branch, but we must combine the two
  Divergences with `lubDivergence`, rather than just taking the Divergence
  of the other branch.  Consider (#28333)
        case x of
             True  -> case raiseIO# exn s of {}    -- \.x
             False -> \y. error "urk"              -- \?.⊥
  The True branch throws a /precise/ exception, so the result must be \?.x,
  not \?.⊥.  The latter would wrongly say that the function diverges, so a
  caller might evaluate something else first.  See Note [Precise exceptions
  and strictness analysis] in GHC.Types.Demand.

* Otherwise, if pedantic-bottoms is on, we just have to return
  AT [] topDiv.  E.g. if we have
    f x z = case x of True  -> \y. blah
                      False -> z
  then we can't eta-expand, because that would change the behaviour
  of (f False bottom().

* But if pedantic-bottoms is not on, we allow ourselves to push
  `z` under a lambda (much as we allow ourselves to put the `case x`
  under a lambda).  However we know nothing about the expensiveness
  or one-shot-ness of `z`, so we'd better assume it looks like
  (Expensive, NoOneShotInfo) all the way. Remembering
  Note [Combining case branches: optimistic one-shot-ness],
  we just add work to ever ATLamInfo, keeping the one-shot-ness.

Note [Eta expanding through CallStacks]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Just as it's good to eta-expand through dictionaries, so it is good to
do so through CallStacks.  #20103 is a case in point, where we got
  foo :: HasCallStack => Int -> Int
  foo = \(d::CallStack). let d2 = pushCallStack blah d in
        \(x:Int). blah

We really want to eta-expand this!  #20103 is quite convincing!
We do this regardless of -fdicts-cheap; it's not really a dictionary.

We also want to check both for (IP blah CallStack) and for CallStack itself.
We might have either
   d :: IP blah CallStack    -- Or HasCallStack
   d = (cs-expr :: CallStack) |> (nt-ax :: CallStack ~ IP blah CallStack)
or just
   cs :: CallStack
   cs = cs-expr

Test T20103 is an example of the latter.

Note [Eta expanding through dictionaries]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If the experimental -fdicts-cheap flag is on, we eta-expand through
dictionary bindings.  This improves arities. Thereby, it also
means that full laziness is less prone to floating out the
application of a function to its dictionary arguments, which
can thereby lose opportunities for fusion.  Example:
        foo :: Ord a => a -> ...
     foo = /\a \(d:Ord a). let d' = ...d... in \(x:a). ....
        -- So foo has arity 1

     f = \x. foo dInt $ bar x

The (foo DInt) is floated out, and makes ineffective a RULE
     foo (bar x) = ...

One could go further and make exprIsCheap reply True to any
dictionary-typed expression, but that's more work.
-}

---------------------------

data ArityEnv
  = AE { am_opts :: !ArityOpts

       , am_sigs :: !(IdEnv ArityType)
         -- NB: these ArityTypes need not be safe (Note [SafeArityType]);
         --     see the comments on `myIsCheapApp`
         -- See Note [Arity analysis] for details about fixed-point iteration,
         -- and esp (AA2).

       , am_free_joins :: !Bool  -- True <=> free join points allowed
         -- Used /only/ to support assertion checks

       , am_depth :: !Int
         -- The number of enclosing right-hand sides of non-recursive lets
         -- See (ATNR2) in Note [arityType for non-recursive let-bindings]
       }

arityTypeDepthLimit :: Int
-- `arityType` looks into the right-hand side of a non-recursive let
-- only when it is nested less deeply than this
-- See (ATNR2) in Note [arityType for non-recursive let-bindings]
arityTypeDepthLimit = 2

instance Outputable ArityEnv where
  ppr (AE { am_sigs = sigs, am_free_joins = free_joins })
    = text "AE" <+> braces (sep [ text "free joins:" <+> ppr free_joins
                                , text "sigs:" <+> ppr sigs ])

-- | The @ArityEnv@ used by 'findRhsArity'.
findRhsArityEnv :: ArityOpts -> Bool -> ArityEnv
findRhsArityEnv opts free_joins
  = AE { am_opts       = opts
       , am_free_joins = free_joins
       , am_depth      = 0
       , am_sigs       = emptyVarEnv }

freeJoinsOK :: ArityEnv -> Bool
freeJoinsOK (AE { am_free_joins = free_joins }) = free_joins

-- First some internal functions in snake_case for deleting in certain VarEnvs
-- of the ArityType. Don't call these; call delInScope* instead!

modifySigEnv :: (IdEnv ArityType -> IdEnv ArityType) -> ArityEnv -> ArityEnv
modifySigEnv f env@(AE { am_sigs = sigs }) = env { am_sigs = f sigs }
{-# INLINE modifySigEnv #-}

del_sig_env :: Id -> ArityEnv -> ArityEnv -- internal!
del_sig_env id = modifySigEnv (\sigs -> delVarEnv sigs id)
{-# INLINE del_sig_env #-}

del_sig_env_list :: [Id] -> ArityEnv -> ArityEnv -- internal!
del_sig_env_list ids = modifySigEnv (\sigs -> delVarEnvList sigs ids)
{-# INLINE del_sig_env_list #-}

-- end of internal deletion functions

extendSigEnv :: ArityEnv -> Id -> ArityType -> ArityEnv
extendSigEnv env id ar_ty
  = modifySigEnv (\sigs -> extendVarEnv sigs id ar_ty) $
    env

delInScope :: ArityEnv -> Id -> ArityEnv
delInScope env id = del_sig_env id env

delInScopeList :: ArityEnv -> [Id] -> ArityEnv
delInScopeList env ids = del_sig_env_list ids env

lookupSigEnv :: ArityEnv -> Id -> Maybe ArityType
lookupSigEnv (AE { am_sigs = sigs }) id = lookupVarEnv sigs id

-- | Whether the analysis should be pedantic about bottoms.
-- See Note [Pedantic bottoms].
-- NB: 'exprBotStrictness_maybe' takes no account of this flag; see (PB4).
pedanticBottoms :: ArityEnv -> Bool
pedanticBottoms (AE { am_opts = ArityOpts{ ao_ped_bot = ped_bot }}) = ped_bot

exprCost :: ArityEnv -> CoreExpr -> Maybe Type -> Cost
exprCost env e mb_ty
  | myExprIsCheap env e mb_ty = IsCheap
  | otherwise                 = IsExpensive

-- | A version of 'exprIsCheap' that considers results from arity analysis
-- and optionally the expression's type.
-- See (AA1) in Note [Arity analysis]
myExprIsCheap :: ArityEnv -> CoreExpr -> Maybe Type -> Bool
myExprIsCheap (AE { am_opts = opts, am_sigs = sigs }) e mb_ty
  = cheap_dict || cheap_fun e
  where
    cheap_dict = case mb_ty of
                     Nothing -> False
                     Just ty -> (ao_dicts_cheap opts && isDictTy ty)
                                || isCallStackPredTy ty || isCallStackTy ty
        -- See Note [Eta expanding through dictionaries]
        -- See Note [Eta expanding through CallStacks]

    cheap_fun e = exprIsCheapX (myIsCheapApp sigs) False e

-- | A version of 'isCheapApp' that considers results from arity analysis.
-- See Note [Arity analysis] for what's in the signature environment and why
-- it's important.
myIsCheapApp :: IdEnv ArityType -> CheapAppFun
myIsCheapApp sigs fn n_val_args
  = case lookupVarEnv sigs fn of
      Nothing -> -- Nothing means not a local function, fall back
                 -- to regular 'GHC.Core.Utils.isCheapApp'
                 isCheapApp fn n_val_args

      Just at ->  -- `Just at` means local function with `at`
                  -- as its current ArityType.
                  arityTypeAppIsCheap at n_val_args

arityTypeAppIsCheap :: ArityType -> Arity -> Bool
-- (arityTypeAppIsCheap at n_val_args) is True if
-- the application of a function with ArityType `at` to `n_val_args` is
-- cheap (i.e. can be pushed inside a lambda
--
-- NB: an ArityType may not be work-safe (Note [SafeArityType]), so we
-- first make it work-safe with `workSafeArityType`, which takes account
-- of the cost flags; then we can just look at its length.
-- E.g.  f = \x. let v = expensive in \y. e  has ArityType [(C,x),(X,y)],
-- but (f 3) is certainly not cheap.
-- Roughly approximate what 'isCheapApp' is doing.
arityTypeAppIsCheap at n_val_args
  | n_val_args == 0
  = True

  | AT lams div <- workSafeArityType at
  = isDeadEndDiv div   -- See Note [isCheapApp: bottoming functions] in GHC.Core.Utils
    || lams `lengthExceeds` n_val_args   -- Like isWorkFreeApp

----------------
arityType :: HasDebugCallStack => ArityEnv -> CoreExpr -> ArityType
-- Precondition: all the free join points of the expression
--               are bound by the ArityEnv
-- See Note [No free join points in arityType]
--
-- Returns ArityType, not SafeArityType.  The caller must use
-- safeArityType or trimArityTypeTy if necessary.
arityType env (Var v)
  | Just at <- lookupSigEnv env v -- Local binding
  = at
  | otherwise
  = assertPpr (freeJoinsOK env || not (isJoinId v)) (ppr v) $
    -- All join-point should be in the ae_sigs
    -- See Note [No free join points in arityType]
    envIdArityType env v

arityType env (Cast e _)
  = arityType env e

        -- Lambdas; increase arity
arityType env (Lam x e)
  | isId x    = arityLam x (arityType env' e)
  | otherwise = arityType env' e
  where
    env' = delInScope env x

        -- Applications; decrease arity, except for types
arityType env (App fun (Type _))
   = arityType env fun
arityType env (App fun arg )
   = arityApp fun_at arg_cost
   where
     fun_at   = arityType env fun
     arg_cost = exprCost env arg Nothing

        -- Case/Let; keep arity if either the expression is cheap
        -- or it's a 1-shot lambda
        -- The former is not really right for Haskell
        --      f x = case x of { (a,b) -> \y. e }
        --  ===>
        --      f x y = case x of { (a,b) -> e }
        -- The difference is observable using 'seq'
        --
arityType env (Case scrut bndr _ alts)
  | null alts
  = -- There are no alternatives, so the expression is certainly bottom
    -- Do not eta expand. See (PB1) in Note [Pedantic bottoms]
    case arityType env scrut of
      at@(AT [] scrut_div)
         | isDeadEndDiv scrut_div
         -> at             -- Keep scrut_div: it might be exnDiv (#28333)
                           -- e.g. (case raiseIO# e s of {})
      _  -> botArityType   -- See (PE2), (PE3) in Note [Precise exceptions in arity analysis]

  -- No test for a bottoming scrutinee when there are alternatives;
  -- see (PB1) in Note [Pedantic bottoms]

  | not (pedanticBottoms env)  -- See (PB2) in Note [Pedantic bottoms]
  , myExprIsCheap env scrut (Just (idType bndr))
  = alts_type

  | exprOkForSpeculation scrut  -- See (PB2) in Note [Pedantic bottoms]
  = alts_type

  | otherwise                -- In the remaining cases we may not push
  = addWork alts_type        -- evaluation of the scrutinee in

  -- In the last three cases we ignore the possibility that `scrut` might throw
  -- a precise exception; see (PE1) in Note [Precise exceptions in arity analysis]
  where
    env' = delInScope env bndr
    arity_type_alt (Alt _con bndrs rhs) = arityType (delInScopeList env' bndrs) rhs
    alts_type = foldr (andArityType env) botArityType (map arity_type_alt alts)
      -- botArityType is a unit for andArityType

arityType env (Let (NonRec b rhs) e)
  = -- See Note [arityType for non-recursive let-bindings]
    floatIn rhs_cost (arityType env' e)
  where
    id_ty    = idType b
    rhs_cost = exprCost env rhs (Just id_ty)
    env'     = extendSigEnv env b rhs_at
    rhs_at | depth < arityTypeDepthLimit
           = arityType (env { am_depth = depth + 1 }) rhs
           | otherwise   -- See (ATNR2) in the Note
           = envIdArityType env b
    depth    = am_depth env

arityType env (Let (Rec prs) e)
  = -- See Note [arityType for recursive let-bindings]
    floatIn (allCosts bind_cost prs) (arityType env' e)
  where
    bind_cost (b,e) = exprCost env' e (Just (idType b))
    env'            = foldl extend_rec env prs
    extend_rec :: ArityEnv -> (Id,CoreExpr) -> ArityEnv
    extend_rec env (b,_) = extendSigEnv env b  $
                           envIdArityType env b
      -- See Note [arityType for recursive let-bindings]

arityType env (Tick t e)
  | not (tickishIsCode t)           = arityType env e
  | at@(AT [] _) <- arityType env e = at  -- See Note [Arity of ticked expressions]

arityType _ _ = topArityType

--------------------
envIdArityType :: ArityEnv -> Id -> ArityType
-- Just like `idArityType`, except when -fpedantic-bottoms is on
-- See (PB4) in Note [Pedantic bottoms]
envIdArityType env id
  | pedanticBottoms env
  , AT lams div <- at
  , isDeadEndDiv div
  , lams `lengthExceeds` arity
  = AT (take arity lams) topDiv
  | otherwise
  = at
  where
    at    = idArityType id
    arity = idArity id

--------------------
idArityType :: Id -> ArityType
idArityType v
  | (ds, div) <- splitDmdSig (idDmdSig v)
  , isDeadEndDiv div
  = AT (takeList ds padded_one_shots) div
       -- For a bottoming function, take only as many lambdas as its demand
       -- signature has arguments, not as many as its type allows.  We don't
       -- bother to eta-expand a bottoming expression: the call will diverge
       -- anyway, so extra lambdas just add code (and with -fpedantic-bottoms
       -- they would make (e `seq` ()) converge).
       --
       -- But do take one lambda for each demand in the signature, even if the
       -- type of `v` has fewer visible arrows; hence the padding.  Example:
       --      v :: [Int] -> F Int    -- F is a type family; one visible arrow
       --      v []     = (\y. error "urk") |> co     -- Signature <1L><L>b
       --      v (_:ns) = v ns
       -- We return \??.⊥, with two lambdas.  We must not trim to \?.⊥,
       -- which would say that (v xs) is bottom!
       -- See (AT3) in Note [Arity trimming]

  -- No isEmptyTy check here; see (BE2) in Note [Bottoming expressions]

  | otherwise
  = AT (take (idArity v) one_shots) topDiv
       -- (idArity v) <= length one_shots, by (AIB1) in
       -- Note [Arity invariants for bindings]
  where
    -- We use the type of `v` only to get one-shot info for the lambdas
    one_shots :: [(Cost,OneShotInfo)]
    one_shots = repeat IsCheap `zip` typeOneShots (idType v)

    padded_one_shots :: [(Cost,OneShotInfo)]  -- Infinite
    padded_one_shots = one_shots ++ repeat (IsCheap, NoOneShotInfo)

--------------------
cheapArityType :: HasDebugCallStack => CoreExpr -> ArityType
-- A fast and cheap version of arityType.
-- Returns an ArityType with IsCheap everywhere
-- c.f. GHC.Core.Utils.exprIsDeadEnd
--
-- /Can/ encounter a free join-point Id; e.g. via the call
--   in exprBotStrictness_maybe, which is called in lots
--   of places
--
-- Returns ArityType, not SafeArityType.  The caller must use
-- safeArityType or trimArityTypeTy if necessary.
cheapArityType e = go e
  where
    go (Var v)                  = idArityType v
    go (Cast e _)               = go e
    go (Lam x e)  | isId x      = arityLam x (go e)
                  | otherwise   = go e
    go (App e a)  | isTypeArg a = go e
                  | otherwise   = arity_app a (go e)

    go (Tick t e) | not (tickishIsCode t) = go e
                  | at@(AT [] _) <- go e  = at  -- See Note [Arity of ticked expressions]

    -- Null alts: see Note [Empty case alternatives] in GHC.Core
    -- If the scrutinee is visibly bottom, keep its Divergence, which
    -- might be exnDiv:  (case raiseIO# e s of {}).  See #28333.
    -- But if scrut::Void, say, we just want to return `botArityType`
    -- See (PE2), (PE3) in Note [Precise exceptions in arity analysis]
    go (Case scrut _ _ alts)
      | null alts = case go scrut of
                      at@(AT [] div) | isDeadEndDiv div -> at
                      _                                 -> botArityType

    -- Look through a let if the body is a dead end, ignoring the cost of
    -- the binding; see Wrinkle [Bottoming functions] in Note [ArityType].
    -- This matches exprIsDeadEnd; see (BF7) in Note [Bottoming floats]
    -- in GHC.Core.Opt.SetLevels
    go (Let _ e) | at@(AT _ div) <- go e
                 , isDeadEndDiv div
                 = at

    -- Otherwise give up on let, case.  In particular, unlike arityType,
    -- we make no attempt to look inside let's.
    go _ = topArityType

    -- Specialised version of arityApp; all costs in ArityType are IsCheap
    -- See Note [exprArity for applications]
    -- NB: (1) coercions count as a value argument
    --     (2) we use the super-cheap exprIsTrivial rather than the
    --         more complicated and expensive exprIsCheap
    arity_app _ at@(AT [] _) = at
    arity_app arg at@(AT ((cost,_):lams) div)
       | assertPpr (cost == IsCheap) (ppr at $$ ppr arg) $
         isDeadEndDiv div  = AT lams div  -- Ignore the cost of `arg`; see
                                          -- Wrinkle [Bottoming functions]
       | exprIsTrivial arg = AT lams topDiv
       | otherwise         = topArityType

---------------
exprArity :: Type -> CoreExpr -> Arity
-- ^ An approximate, even faster, version of 'cheapArityType'
-- Roughly   exprArity ty e = arityTypeArity   $
--                            trimArityTypeTy ty $
--                            cheapArityType e
-- But it's a bit less clever about bottoms
--
-- Precondition: the Type argument is (exprType e); we pass it in
-- because the caller usually has it to hand
--
-- It returns an arity that is both work-safe and type-safe,
-- in the sense of Note [SafeArityType]
exprArity ty e
  = case untrimmedExprArity e of
      0 -> 0   -- Common case: avoid looking at the type at all
      n -> length (take n (typeOneShots ty))
           -- Trim to the typeArity of the expression, so that the result is
           -- type-safe.  The `take n` stops typeOneShots after n arrows.
           -- See Note [exprArity and casts]

untrimmedExprArity :: CoreExpr -> Arity
-- ^ Like `exprArity`, but looks straight through casts, and so returns an
-- arity that is work-safe, but maybe not type-safe.
-- See Note [exprArity and casts]
untrimmedExprArity e = go e
  where
    go (Var v)                     = idArity v
    go (Lam x e) | isId x          = go e + 1
                 | otherwise       = go e
    go (Tick t e) | not (tickishIsCode t) = go e
    go (Cast e _)                  = go e
    go (App e (Type _))            = go e
    go (App f a) | exprIsTrivial a = (go f - 1) `max` 0
        -- See Note [exprArity for applications]
        -- NB: coercions count as a value argument

    go _                           = 0

{- Note [exprArity and casts]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
    (\x y. blah) |> co   where co :: (Int -> Int -> Int) ~R# (Int -> F Int)
and F is a type family.  The lambdas suggest arity 2, but the typeArity of
the expression's type is only 1, so arity 2 is not type-safe (in the sense
of Note [SafeArityType]).  We must not give such an arity to a binding
(see (AIB1) in Note [Arity invariants for bindings]); and `etaExpand` could
not expand to it anyway.

So `exprArity` trims the arity computed by `untrimmedExprArity`, once, to the
typeArity of the whole expression.  That is enough to make the result
type-safe: type-safety is a property of the type of the whole expression,
and work-safety is unaffected by casts.  Indeed it is better than trimming
at each cast: in
    ((\x y. blah) |> co1) |> co2
where co1's right-hand type has typeArity 1 and co2's has typeArity 2, trimming
at each cast would give 1, but the correct answer is 2.

`untrimmedExprArity` is not exported; it is used by `findRhsArity` only to
compare against a SafeArityType, where trimming makes no difference
(see the comment on `old_arity` in `findRhsArity`).
-}

---------------
exprIsDeadEndOrEmpty :: CoreExpr -> Type -> Bool
-- If (exprIsDeadEndOrEmpty e ty) is True, then `e` is certainly bottom
-- It checks for `e` being a dead end and /also/ for its type `ty` being empty
-- Precondition: ty = exprType e
-- See Note [Bottoming expressions]
exprIsDeadEndOrEmpty e ty
  = exprIsDeadEnd e || isEmptyTy ty -- isEmptyTy: see (BE1)

exprIsDeadEnd :: CoreExpr -> Bool
-- If (exprIsDeadEnd e) is True then `e` is certainly bottom
-- See Note [Bottoming expressions]
--
-- This function is similar to, but cheaper than
--    case cheapArityType e of AT lams div -> null lams && isDeadEndDiv div
-- If exprIsDeadEnd says True then so must cheapArityType
-- see (BF7) in Note [Bottoming floats] in GHC.Core.Opt.SetLevels
-- See also exprBotStrictness_maybe, which uses cheapArityType
exprIsDeadEnd e
  = go 0 e
  where
    go :: Arity -> CoreExpr -> Bool
    -- (go n e) = True <=> expr applied to n value args is bottom
    go _ (Lit {})                = False
    go _ (Type {})               = False
    go _ (Coercion {})           = False
    go n (App e a) | isTypeArg a = go n e
                   | otherwise   = go (n+1) e
    go n (Tick _ e)              = go n e
       -- Look through all ticks, including code ticks: ((scc<c> err) arg)
       -- is bottom if (err arg) is.  For code ticks `cheapArityType` is
       -- less clever; see Note [Arity of ticked expressions]
    go n (Cast e _)              = go n e  -- No isEmptyTy here; see (BE2)
    go n (Let _ e)               = go n e
    go n (Lam v e) | isTyVar v   = go n e
                   | otherwise   = False

    go _ (Case _ _ _ alts)       = null alts
       -- See Note [Empty case alternatives] in GHC.Core

    go n (Var v) | isDeadEndAppSig (idDmdSig v) n = True
                 | otherwise                      = False
                 -- No isEmptyTy check here; see (BE2)

{- Note [exprArity for applications]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When we come to an application we check that the arg is trivial.
   eg  f (fac x) does not have arity 2,
                 even if f has arity 3!

* We require that is trivial rather merely cheap.  Suppose f has arity 2.
  Then    f (Just y)
  has arity 0, because if we gave it arity 1 and then inlined f we'd get
          let v = Just y in \w. <f-body>
  which has arity 0.  And we try to maintain the invariant that we don't
  have arity decreases.

*  The `max 0` is important!  (\x y -> f x) has arity 2, even if f is
   unknown, hence arity 0


Note [Bottoming expressions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
A bottoming expression is guaranteed to diverge, or raise an
exception.  We can test for it in two different ways, and
`exprIsDeadEndOrEmpty` checks for both of these situations:

* Visibly-bottom computations.  For example
      (error Int "Hello")
  is visibly bottom.  The strictness analyser also finds out if
  a function diverges or raises an exception, and puts that info
  in its strictness signature.  `exprIsDeadEnd` spots this.

* Empty types. The `isEmptyTy` function spots this. If a type is empty, its
  only inhabitant is bottom.  Computing the type of an expression is not free,
  so `exprIsDeadEndOrEmpty` takes the type as an argument; usually the caller has it
  to hand. For example:
      data Empty   -- No constructors
      f :: Empty -> Bool
      f = \(x:Empty). case x of Bool {}
  Since Empty has no data constructors, the case alternatives are of course
  empty.  However note that 'x' is not bound to a visibly-bottom value;
  it's the *type* that tells us it's going to diverge.

Wrinkles:

(BE1) In `exprIsDeadEndOrEmpty` We apply isEmptyTy to the type of the whole
   expression. For example
        (exprIsDeadEndOrEmpty (x |> co) Empty) where x :: F Bool
   returns `True` because `Empty` is empty; it does not matter whether
   or not `x` is bottoming or empty.

(BE2) It is tempting to return "yes, bottom" if we find a /sub/-expression
  with an empty type; notably we could check `isEmptyTy` on variables and casts.
  But we deliberately do not do so, because it is fragile.  Consider
     case (f (x |> co) |> sym co) of {}
  where
     f :: a -> a, x :: N, newtype N = MkN Void, co :: N ~ Void
  The expression (f (x |> co)) has type `Void`, so it's true that the
  scrutinee must be bottom.  But if `f` is just an identity function and
  we inline it, we'd get
     case x |> co |> sym co of {}
  and then do cast-cancellation to get (case x of {}), and lo!  No
  empty type in sight!  Nor can we look through newtypes becuase the same
  think can happen with type families.

  Conclusion:
  * exprIsDeadEndOrEmpty looks only at the type of the /whole/ expression
  * idArityType (and hence cheapArityType, arityType), and dmdAnal,
    do not test isEmptyTy at the leaves of the expression, or anywhere else.

(BE3) isEmptyTy: a GADT type may also be empty even though it has constructors:
        data G a where
          G1 :: a -> G Bool
          G2 :: G Int
        ...(case (x::G Char) of {})...
     Here (G Char) is uninhabited.  A more realistic case is (Int ~ Bool),
     which is likewise uninhabited.  See Note [Empty types] in GHC.Core.Utils

(BE4) Watch out: a "server loop" can be a bottoming expression:
      letrec { loop :: Int -> IO ()   -- Str=<L><L><L>b; never returns
               loop = \x y s. ...loop...  }
      in \s. loop 0 0
   Here `loop` never returns, but it does useful work; it is not "cold"
   error-handling code.  Worth remembering this when reasoning about inlining
   bottoming expressions.  E.g. see (BF5) in GHC.Core.Opt.SetLevels.

Note [Arity of ticked expressions]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For a non-code tick (e.g. a source note) arityType just looks through the
tick.  But for a code tick (e.g. an SCC) we must not report any lambdas,
because we must not eta-expand through it: that would change cost attribution.

However if the ticked expression has no lambdas, AT [] div, we can safely
return AT [] div: a tick does not change whether a thunk diverges, and there
are no lambdas to eta-expand.  This matters because `exprIsDeadEnd` looks
through all ticks (a tick never changes whether an expression diverges).
Suppose we have
    case (scc<c> f @ty) |> co of {}     -- f is a bottoming CAF
and FloatOut floats (scc<c> f @ty) to become lvl.  SetLevels uses
`exprBotStrictness_maybe`, which uses `cheapArityType`, to give lvl a
bottoming signature.  If that does not look through the tick, lvl gets no
signature, and Lint rejects (case lvl |> co of {}).  See test T19894
(profiling way).

(ATE1) `exprIsDeadEnd` is still cleverer than `arityType` and `cheapArityType`
   when a code tick wraps a bottoming /function/ that is then applied:
       (scc<c> err) arg         -- err has signature <L>b
   Here `exprIsDeadEnd` says True (rightly), but the ticked expression `err`
   has a lambda, so `arityType` gives up.  (-fprof-callers generates such
   expressions.)  See (BF7) in Note [Bottoming floats] in GHC.Core.Opt.SetLevels.

Note [No free join points in arityType]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose we call arityType on this expression (EX1)
   \x . case x of True  -> \y. e
                  False -> $j 3
where $j is a join point.  It really makes no sense to talk of the arity
of this expression, because it has a free join point.  In particular, we
can't eta-expand the expression because we'd have do the same thing to the
binding of $j, and we can't see that binding.

If we had (EX2)
   \x. join $j y = blah
       case x of True  -> \y. e
                 False -> $j 3
then it would make perfect sense: we can determine $j's ArityType, and
propagate it to the usage site as usual.

But how can we get (EX1)?  It doesn't make much sense, because $j can't
be a join point under the \x anyway.  So we make it a precondition of
arityType that the argument has no free join-point Ids.  (This is checked
with an assert in the Var case of arityType.)

Wrinkles

* We /do/ allow free join point when doing findRhsArity for join-point
  right-hand sides. See Note [Arity for recursive join bindings]
  point (5) in GHC.Core.Opt.Simplify.Utils.

* The invariant (no free join point in arityType) risks being
  invalidated by one very narrow special case: runRW#

   join $j y = blah
   runRW# (\s. case x of True  -> \y. e
                         False -> $j x)

  We have special magic in OccurAnal, and Simplify to allow continuations to
  move into the body of a runRW# call.

  So we are careful never to attempt to eta-expand the (\s.blah) in the
  argument to runRW#, at least not when there is a literal lambda there,
  so that OccurAnal has seen it and allowed join points bound outside.
  See Note [No eta-expansion in runRW#] in GHC.Core.Opt.Simplify.Iteration.

Note [arityType for non-recursive let-bindings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For non-recursive let-bindings, we just get the arityType of the RHS,
and extend the environment (but see (ATNR2)).  That works nicely for
things like this
(#18793):
  go = \ ds. case ds_a2CF of {
               []     -> id
               : y ys -> case y of { GHC.Types.I# x ->
                         let acc = go ys in
                         case x ># 42# of {
                            __DEFAULT -> acc
                            1# -> \x1. acc (negate x2)

Here we want to get a good arity for `acc`, based on the ArityType
of `go`.

All this is particularly important for join points. Consider this (#18328)

  f x = join j y = case y of
                      True -> \a. blah
                      False -> \b. blah
        in case x of
              A -> j True
              B -> \c. blah
              C -> j False

and suppose the join point is too big to inline.  Now, what is the
arity of f?  If we inlined the join point, we'd definitely say "arity
2" because we are prepared to push case-scrutinisation inside a
lambda. It's important that we extend the envt with j's ArityType, so
that we can use that information in the A/C branch of the case.

(ATNR1) In a non-recursive let { x = rhs }, there is no need to trim the
  ArityType of `rhs` to make it safe (see Note [SafeArityType]), before
  attaching it to `x`.

  * Work-safety: the cost flags in the ArityType are propagated to the ArityType
    of the whole expression; and `myIsCheapApp` takes account of them.

  * Type-safety: an over-long ArityType for `b` can only lengthen the ArityType
    of the whole expression.  `findRhsArity` trims that to the typeArity of the
    binder; and the result of `exprEtaExpandArity` need not be type-safe anyway.
    Trimming here would be expensive, because it walks the type of `b`, which
    may have many nested newtypes.  See Note [Arity trimming].

(ATNR2) We look into the RHS of a non-recursive let only to a limited depth.
  Why?  Consider deeply-nested bindings, each in the RHS of the one before
  (#28383):
      f = \x. let g1 = \y1. let g2 = \y2. let g3 = \y3. blah3
                                         in blah2
                            in blah1
              in blah0
  The Simplifier calls `findRhsArity` for `f`, and `arityType` looks into
  the RHS of `g1`, and thence into those of `g2` and `g3`.  Then the
  Simplifier calls `findRhsArity` for `g1`, and `arityType` again looks into
  the RHSs of `g2` and `g3`; and so on.  That is quadratic in the depth of
  nesting.

  So the ArityEnv records (in `am_depth`) how many let-RHSs we are inside,
  and when that reaches `arityTypeDepthLimit` we do not look into the RHS of
  a let at all.  Instead we use the binder's `idArity` (via `envIdArityType`),
  just as we do for recursive bindings; see Note [arityType for recursive
  let-bindings].  Now each RHS is analysed at most `arityTypeDepthLimit`
  times more than it would be anyway, so the analysis is linear.

  * This is sound: an `idArity` is always safe (Note [SafeArityType]).

  * It loses little.  `findRhsArity` is called on a RHS that the Simplifier
    has already simplified, so every binder nested inside that RHS has had its
    arity (and bottoming signature) set by its own call to `findRhsArity`.
    What we lose is the cost flags and any lambdas beyond that safe arity,
    which (ATNR1) would otherwise propagate; and, during the fixpoint iteration
    for a recursive binding, a deeply-nested binder does not see the latest
    ArityType of the binder being analysed, only the one from the previous
    Simplifier iteration.

  * In both examples above, the binding (`acc`, `j`) is at depth zero when
    we analyse the function that encloses it, so a limit of 2 is ample.

  * Only the right-hand sides of non-recursive lets count towards the depth.
    A let nested in the /body/ of another let is not deeper; and we never
    look into the RHS of a recursive let.

  Deeply nested bindings are common for join points: a big `case` on string
  literals makes a chain of several hundred, each in the RHS of the one
  before (test T26425).  We used to dodge the quadratic behaviour by using a
  cheaper analysis for non-recursive join points; but that was ad hoc, it
  got poor arities for the join points, and it was wrong with
  -fpedantic-bottoms (test T28300j).  The depth limit deals with join points
  and ordinary bindings alike.  Test ArityLetDepth is quadratic without it.

Note [arityType for recursive let-bindings]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
For /recursive/ bindings it's more difficult, to call arityType
(as we do in Note [arityType for non-recursive let-bindings])
because we don't have an ArityType to put in the envt for the
recursively bound Ids.  So for we satisfy ourselves with whizzing up
up an ArityType from the idArity of the function, via idArityType.

That is nearly equivalent to deleting the binder from the envt, at
which point we'll call idArityType at the occurrences.  But doing it
here means

  (a) we only call idArityType once, no matter how many
      occurrences, and

  (b) we can check (in the arityType (Var v) case) that
      we don't mention free join-point Ids. See
      Note [No free join points in arityType].

But see Note [Arity for recursive join bindings] in
GHC.Core.Opt.Simplify.Utils for dark corners.
-}

{-
%************************************************************************
%*                                                                      *
              The main eta-expander
%*                                                                      *
%************************************************************************

We go for:
   f = \x1..xn -> N  ==>   f = \x1..xn y1..ym -> N y1..ym
                                 (n >= 0)

where (in both cases)

        * The xi can include type variables

        * The yi are all value variables

        * N is a NORMAL FORM (i.e. no redexes anywhere)
          wanting a suitable number of extra args.

The biggest reason for doing this is for cases like

        f = \x -> case x of
                    True  -> \y -> e1
                    False -> \y -> e2

Here we want to get the lambdas together.  A good example is the nofib
program fibheaps, which gets 25% more allocation if you don't do this
eta-expansion.

We may have to sandwich some coerces between the lambdas
to make the types work.   exprEtaExpandArity looks through coerces
when computing arity; and etaExpand adds the coerces as necessary when
actually computing the expansion.

Note [No crap in eta-expanded code]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The eta expander is careful not to introduce "crap".  In particular,
given a CoreExpr satisfying the 'CpeRhs' invariant (in CorePrep), it
returns a CoreExpr satisfying the same invariant. See Note [Eta
expansion and the CorePrep invariants] in CorePrep.

This means the eta-expander has to do a bit of on-the-fly
simplification but it's not too hard.  The alternative, of relying on
a subsequent clean-up phase of the Simplifier to de-crapify the result,
means you can't really use it in CorePrep, which is painful.

Note [Eta expansion for join points]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The no-crap rule is very tiresome to guarantee when
we have join points. Consider eta-expanding
   let j :: Int -> Int -> Bool
       j x = e
   in b

The simple way is
  \(y::Int). (let j x = e in b) y

The no-crap way is
  \(y::Int). let j' :: Int -> Bool
                 j' x = e y
             in b[j'/j] y
where I have written b[j'/j] to stress that j's type has
changed.  Note that (of course!) we have to push the application
inside the RHS of the join as well as into the body.  AND if j
has an unfolding we have to push it into there too.  AND j might
be recursive...

So for now I'm abandoning the no-crap rule in this case, conscious that this
causes the ugly Wrinkle (EA1) of Note [Eta expansion of arguments in CorePrep].

(Moreover, I think that casts can make the no-crap rule fail too.)

Note [Eta expansion and SCCs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Note that SCCs are not treated specially by etaExpand.  If we have
        etaExpand 2 (\x -> scc "foo" e)
        = (\xy -> (scc "foo" e) y)
So the costs of evaluating 'e' (not 'e y') are attributed to "foo"

Note [Eta expansion and source notes]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
CorePrep puts floatable ticks outside of value applications, but not
type applications. As a result we might be trying to eta-expand an
expression like

  (src<...> v) @a

which we want to lead to code like

  \x -> src<...> v @a x

This means that we need to look through type applications and be ready
to re-add floats on the top.

Note [Eta expansion with ArityType]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The etaExpandAT function takes an ArityType (not just an Arity) to
guide eta-expansion.  Why? Because we want to preserve one-shot info.
Consider
  foo = \x. case x of
              True  -> (\s{os}. blah) |> co
              False -> wubble
We'll get an ArityType for foo of \?1.T.

Then we want to eta-expand to
  foo = (\x. \eta{os}. (case x of ...as before...) eta) |> some_co

That 'eta' binder is fresh, and we really want it to have the
one-shot flag from the inner \s{os}.  By expanding with the
ArityType gotten from analysing the RHS, we achieve this neatly.

This makes a big difference to the one-shot monad trick;
see Note [The one-shot state monad trick] in GHC.Utils.Monad.
-}

-- | @etaExpand n e@ tries to eta expand @e@ to have @n@ value arguments
-- The result may have fewer than @n@ value lambdas, if the type of @e@ does
-- not expose enough arrows, or because of representation polymorphism.  See
-- Note [Arity trimming] and (AIB2) in Note [Arity invariants for bindings].
--
-- Given:
--
-- > e' = etaExpand n e
--
-- We should have that:
--
-- > ty = exprType e = exprType e'

etaExpand :: HasDebugCallStack => Arity -> CoreExpr -> CoreExpr
etaExpand n orig_expr
  | n==0      = orig_expr
  | otherwise = case doEtaExpansion in_scope (replicate n NoOneShotInfo) orig_expr of
                  Just (_, expr') -> expr'
                  Nothing         -> orig_expr
  where
    in_scope = {-#SCC "eta_expand:in-scopeX" #-}
               mkInScopeSet (exprFreeVars orig_expr)

etaExpandAT :: InScopeSet -> ArityType -> CoreExpr
            -> Maybe (SafeArityType, CoreExpr)
-- (etaExpandAT in_scope at e) eta-expands `e` to match `at`, returning
--    Nothing       if it could not add any value lambdas
--    Just (at',e') if it could; e' has as many value lambdas as at',
--                  which is `at`, perhaps trimmed
-- The input `at` should be work-safe, but need not be type-safe
-- (Note [SafeArityType]).  We may get less than we asked for because
-- `at` is not type-safe, or because of representation polymorphism;
-- see Note [Arity trimming] and (AIB2) in Note [Arity invariants for bindings].
-- See Note [Eta expansion with ArityType]
--
-- We pass in the InScopeSet from the simplifier to avoid recomputing
-- it here, which can be jolly expensive if the casts are big
-- In #18223 it took 10% of compile time just to do the exprFreeVars!
etaExpandAT in_scope at@(AT lams _) orig_expr
  | null lams = Nothing   -- Nothing asked for: fast path
  | otherwise = case doEtaExpansion in_scope (map snd lams) orig_expr of
                  Just (n, expr') -> Just (trimArityType n at, expr')
                  Nothing         -> Nothing

doEtaExpansion :: HasDebugCallStack => InScopeSet -> [OneShotInfo] -> CoreExpr
               -> Maybe (Arity, CoreExpr)
-- This is the main workhorse eta-expansion function
-- (doEtaExpansion in_scope oss expr) returns (Just (n, e)), where e
-- is an expression
--      (\a b c. expr') |> co
-- with one manifest value lambda for each element of `oss`, all possibly
-- wrapped in an outer cast; and n is the number of value lambdas.
--
-- But
--  * It may return fewer value lambdas than `oss` asks for, because of
--    representation polymorphism; see (AIB2) in
--    Note [Arity invariants for bindings]
--  * It returns Nothing if it adds no value lambdas beyond those already
--    manifest in `expr` (looking through casts); e.g. if `expr` already
--    has enough lambdas
--
-- Why `one_shots` rather than just an arity?
-- See Note [Eta expansion with ArityType]
--
-- doEtaExpansion deals with for-alls. For example:
--              doEtaExpansion [os] e
-- where  e :: forall a. a -> a
-- would return
--      (/\b. \y::a -> e b y)

-- Deal with a cast at the top
-- See Note [Eta expansion and casts]
doEtaExpansion in_scope one_shots (Cast expr co)
  | orig_ar  >= n_wanted = Nothing                  -- Already enough lambdas
  | inner_ar >= n_wanted = Just (inner_ar, inner)   -- Usual case, do not look at outer
  | inner_ar >= outer_ar = progress inner_ar inner  -- Inner is better
  | otherwise            = progress outer_ar outer  -- Outer is better
  where
    n_wanted = length one_shots
    orig_ar  = manifestArity expr   -- = manifestArity (expr |> co)

    inner = mkCast (doEtaExpansionNoCast in_scope one_shots expr) co
      -- This mkCast is important, because doEtaExpansionNoCast might return an
      -- expression with a cast at the outside; and tryCastWorkerWrapper
      -- assumes that we don't have nested casts. Makes a difference
      -- in compile-time for T18223
    outer    = doEtaExpansionNoCast in_scope one_shots (Cast expr co)
    inner_ar = manifestArity inner
    outer_ar = manifestArity outer

    progress n e | n > orig_ar = Just (n,e)
                 | otherwise      = Nothing
      -- Both sides may achieve only orig_ar: expanding outside the cast in
      -- ((\y. blah) |> co) may make a binder for the arrow of the existing \y;
      -- that is not progress (test T28287b)

-- The general case
doEtaExpansion in_scope one_shots expr
  | orig_ar >= n_wanted = Nothing   -- Already enough lambdas
  | new_ar  >  orig_ar  = Just (new_ar, expr')
  | otherwise           = Nothing   -- No useful eta-expansion
  where
    n_wanted = length one_shots
    orig_ar  = manifestArity expr
    expr'    = doEtaExpansionNoCast in_scope one_shots expr
    new_ar   = manifestArity expr'

doEtaExpansionNoCast :: InScopeSet -> [OneShotInfo] -> CoreExpr -> CoreExpr
-- Returns `orig_expr` itself if there is obviously nothing to do
--
-- The `collectBinders` strips off existing lambdas before handing off to mkEtaWW
-- This is entirely to avoid spending time cloning binders and substituting
-- when there is actually nothing to do.  We only look past a cast at
-- the very top (see the Cast equation of `doEtaExpansion`); we do not attempt to move
-- casts in the middle of a group of lambdas.  If we find one, we just
-- hand off to mkEtaWW.  The Simplifier's `rebuildLam` moves casts
-- outwards anyway (controlled by `sm_cast_swizzle`), so we don't expect
-- to see lambdas and casts interleaved; and swizzling is complicated
-- see Note [Casts and lambdas] esp (CLS2) in GHC.Core.Opt.Simplify.Utils
--
-- We do nothing special for ticks at the moment:
-- see Note [Eta expansion and SCCs]
doEtaExpansionNoCast in_scope one_shots orig_expr
  | null body_oss = orig_expr
  | otherwise     = retick $
                    etaInfoAbs top_eis $
                    etaInfoApp in_scope' sbody eis
  where
    (top_bndrs, body) = collectBinders orig_expr
    body_oss          = drop (count isId top_bndrs) one_shots
    body_ty           = exprType body
    in_scope_body     = extendInScopeSetList in_scope top_bndrs

    (in_scope', eis@(EI eta_bndrs mco)) = mkEtaWW body_oss in_scope_body body_ty
    top_eis        = EI (top_bndrs ++ eta_bndrs) (mkPiMCos top_bndrs mco)

    -- Find ticks behind type apps.
    -- See Note [Eta expansion and source notes]
    -- I don't really understand this code SLPJ May 21
    (body', args)   = collectArgs body
    (ticks, body'') = stripTicksTop tickishFloatable body'
    sbody           = mkApps body'' args
    retick expr = foldr mkTickCpe expr ticks
      -- Defensive programming: use 'mkTickCpe' instead of 'mkTick',
      -- as this code can be called by Core Prep.
      -- See Note [mkTick breaks ANF] in GHC.CoreToStg.Prep


{- Note [Eta expansion and casts]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
When eta-expanding (e |> co) we can expand either inside the cast, using the
type of `e`, or outside it, using the type of the whole expression; and either
may do better than the other.  Consider
    doEtaExpansion [o1,o2] ((\b. blah) |> co)
    where co :: (Bool -> F Int) ~R# (Bool -> Int -> Int)
          F is a type family, with F Int = Int -> Int
Expanding (\b. blah) gets no further than arity 1 (mkEtaWW stops at F Int),
whereas expanding outside the cast achieves arity 2 (test T28287a is a more
elaborate example).

The opposite can happen too, if the type of the whole expression is
(Bool -> F Int), and that of `e` is (Bool -> Int -> Int).  And representation
polymorphism may stop mkEtaWW on one side but not the other (test T28287d).
See the `typeHasFixedRuntimeRep` test in `mkEtaWW`.

Rather than predict which of the two is better, we try inside the cast first;
that is usually enough.  If not, we try outside it too, and take the better
result, preferring inside on a tie.  Laziness means that we build only the
result we choose, except for forcing the other one to WHNF in `manifestArity`.

We handle only a cast at the very top: we do not expect nested casts,
because `mkCast` merges them.
-}

{- *********************************************************************
*                                                                      *
              The EtaInfo mechanism
          mkEtaWW, etaInfoAbs, etaInfoApp
*                                                                      *
********************************************************************* -}

{- Note [The EtaInfo mechanism]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Suppose we have (e :: ty) and we want to eta-expand it to arity N.
This what doEtaExpansion does.  We do it in two steps:

1.  mkEtaWW: from 'ty' and 'N' build a EtaInfo which describes
    the shape of the expansion necessary to expand to arity N.

2.  Build the term
       \ v1..vn.  e v1 .. vn
    where those abstractions and applications are described by
    the same EtaInfo.  Specifically we build the term

       etaInfoAbs etas (etaInfoApp in_scope e etas)

   where etas :: EtaInfo
         etaInfoAbs builds the lambdas
         etaInfoApp builds the applications

   Note that the /same/ EtaInfo drives both etaInfoAbs and etaInfoApp

To a first approximation EtaInfo is just [Var].  But casts complicate
the question.  If we have
   newtype N a = MkN (S -> a)
     axN :: N a  ~  S -> a
and
   e :: N (N Int)
then the eta-expansion should look like
   (\(x::S) (y::S) -> (e |> co) x y) |> sym co
where
  co :: N (N Int) ~ S -> S -> Int
  co = axN @(N Int) ; (S -> axN @Int)

We want to get one cast, at the top, to account for all those
nested newtypes. This is expressed by the EtaInfo type:

   data EtaInfo = EI [Var] MCoercionR

Precisely, here is the (EtaInfo Invariant):

  EI bs co :: EtaInfo

describes a particular eta-expansion, thus:

  Abstraction:  (\b1 b2 .. bn. []) |> sym co
  Application:  ([] |> co) b1 b2 .. bn

  e  :: T
  co :: T ~R (t1 -> t2 -> .. -> tn -> tr)
  e = (\b1 b2 ... bn. (e |> co) b1 b2 .. bn) |> sym co


Note [Check for reflexive casts in eta expansion]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
It turns out that the casts created by the above mechanism are often Refl.
When casts are very deeply nested (as happens in #18223), the repetition
of types can make the overall term very large.  So there is a big
payoff in cancelling out casts aggressively wherever possible.
(See also Note [No crap in eta-expanded code].)

This matters particularly in etaInfoApp, where we
* Do beta-reduction on the fly
* Use getArg_maybe to get a cast out of the way,
  so that we can do beta reduction
Together this makes a big difference.  Consider when e is
   case x of
      True  -> (\x -> e1) |> c1
      False -> (\p -> e2) |> c2

When we eta-expand this to arity 1, say, etaInfoAbs will wrap
a (\eta) around the outside and use etaInfoApp to apply each
alternative to 'eta'.  We want to beta-reduce all that junk
away.

#18223 was a dramatic example in which the intermediate term was
grotesquely huge, even though the next Simplifier iteration squashed
it.  Better to kill it at birth.

The crucial spots in etaInfoApp are:
* `checkReflexiveMCo` in the (Cast e co) case of `go`
* `checkReflexiveMCo` in `pushCoArg`
* Less important: checkReflexiveMCo in the final case of `go`
Collectively these make a factor-of-5 difference to the total
allocation of T18223, so take care if you change this stuff!

Example:
   newtype N = MkN (Y->Z)
   f :: X -> N
   f = \(x::X). ((\(y::Y). blah) |> fco)

where fco :: (Y->Z) ~ N

mkEtaWW makes an EtaInfo of (EI [(eta1:X), (eta2:Y)] eta_co
  where
    eta_co :: (X->N) ~ (X->Y->Z)
    eta_co =  (<X> -> nco)
    nco :: N ~ (Y->Z)  -- Comes from topNormaliseNewType_maybe

Now, when we push that eta_co inward in etaInfoApp:
* In the (Cast e co) case, the 'fco' and 'nco' will meet, and
  should cancel.
* When we meet the (\y.e) we want no cast on the y.

-}

--------------
data EtaInfo = EI [Var] MCoercionR
     -- See Note [The EtaInfo mechanism]

instance Outputable EtaInfo where
  ppr (EI vs mco) = text "EI" <+> ppr vs <+> parens (ppr mco)


etaInfoApp :: InScopeSet -> CoreExpr -> EtaInfo -> CoreExpr
-- (etaInfoApp s e (EI bs mco) returns something equivalent to
--             ((substExpr s e) |> mco b1 .. bn)
-- See Note [The EtaInfo mechanism]
--
-- NB: With very deeply nested casts, this function can be expensive
--     In T18223, this function alone costs 15% of allocation, all
--     spent in the calls to substExprSC and substBindSC

etaInfoApp in_scope expr eis
  = go (mkEmptySubst in_scope) expr eis
  where
    go :: Subst -> CoreExpr -> EtaInfo -> CoreExpr
    -- 'go' pushed down the eta-infos into the branch of a case
    -- and the body of a let; and does beta-reduction if possible
    --   go subst fun co [b1,..,bn]  returns  (subst(fun) |> co) b1 .. bn
    go subst (Tick t e) eis
      = Tick (substTickish subst t) (go subst e eis)

    go subst (Cast e co) (EI bs mco)
      = go subst e (EI bs mco')
      where
        mco' = checkReflexiveMCo (Core.substCo subst co `mkTransMCoR` mco)
               -- See Note [Check for reflexive casts in eta expansion]

    go subst (Case e b ty alts) eis
      = Case (Core.substExprSC subst e) b1 ty' alts'
      where
        (subst1, b1) = Core.substBndr subst b
        alts' = map subst_alt alts
        ty'   = etaInfoAppTy (substTyUnchecked subst ty) eis
        subst_alt (Alt con bs rhs) = Alt con bs' (go subst2 rhs eis)
                 where
                  (subst2,bs') = Core.substBndrs subst1 bs

    go subst (Let b e) eis
      | not (isJoinBind b) -- See Note [Eta expansion for join points]
      = Let b' (go subst' e eis)
      where
        (subst', b') = Core.substBindSC subst b

    -- Beta-reduction if possible, pushing any intervening casts past
    -- the argument. See Note [The EtaInfo mechanism]
    go subst (Lam v e) (EI (b:bs) mco)
      | Just (arg,mco') <- pushMCoArg mco (varToCoreExpr b)
      = go (Core.extendSubst subst v arg) e (EI bs mco')

    -- Stop pushing down; just wrap the expression up
    -- See Note [Check for reflexive casts in eta expansion]
    go subst e (EI bs mco) = Core.substExprSC subst e
                             `mkCastMCo` checkReflexiveMCo mco
                             `mkVarApps` bs

--------------
etaInfoAppTy :: Type -> EtaInfo -> Type
-- If                    e :: ty
-- then   etaInfoApp e eis :: etaInfoApp ty eis
etaInfoAppTy ty (EI bs mco)
  = applyTypeToArgs ty1 (map varToCoreExpr bs)
  where
    ty1 = case mco of
             MRefl  -> ty
             MCo co -> coercionRKind co

--------------
etaInfoAbs :: EtaInfo -> CoreExpr -> CoreExpr
-- See Note [The EtaInfo mechanism]
etaInfoAbs (EI bs mco) expr = (mkLams bs expr) `mkCastMCo` mkSymMCo mco

--------------
-- | @mkEtaWW oss in_scope ty@ will compute the 'EtaInfo' necessary for
-- eta-expanding an expression @e :: ty@ to take a value argument for each
-- element of @oss :: [OneShotInfo]@.
--
-- Note that this function is entirely unconcerned about cost centres and other
-- semantically-irrelevant source annotations, so call sites must take care to
-- preserve that info. See Note [Eta expansion and SCCs].
--
-- If   mkEtaWW ty = EI [b1,..,bn] co
-- then co :: ty ~ (b1_ty -> .. -> bn_ty -> body_ty)
-- That is, the RHS type has all arrows visible, and is the type
--          of a core lambda (\b1...\bn. body)
mkEtaWW
  :: [OneShotInfo]
  -- ^ How many value arguments to eta-expand.  We may produce fewer,
  -- lambdas than this if we meet a representation-polymorphic arrow,
  -- or a type that is not a function type (e.g a type-family application)
  -> InScopeSet
  -- ^ A super-set of the free vars of the expression to eta-expand.
  -> Type
  -> (InScopeSet, EtaInfo)
  -- ^ The variables in 'EtaInfo' are fresh wrt. to the incoming 'InScopeSet'.
  -- The outgoing 'InScopeSet' extends the incoming 'InScopeSet' with the
  -- fresh variables in 'EtaInfo'.

mkEtaWW orig_oss in_scope orig_ty
  = go 0 orig_oss empty_subst orig_ty
  where
    empty_subst = mkEmptySubst in_scope

    go :: Int                -- For fresh names
       -> [OneShotInfo]      -- Number of value args to expand to
       -> Subst -> Type   -- We are really looking at subst(ty)
       -> (InScopeSet, EtaInfo)
    -- (go [o1,..,on] subst ty) = (in_scope, EI [b1,..,bm] co)
    --    co :: subst(ty) ~ b1_ty -> ... -> bm_ty -> tr
    -- Usually m=n, but m<n if we meet a representation-polymorphic arrow,
    -- or a type that is not a function type

    go _ [] subst _
       ----------- Done!  No more expansion needed
       = (substInScopeSet subst, EI [] MRefl)

    go n oss@(one_shot:oss1) subst ty
       ----------- Forall types  (forall a. ty)
       | Just (Bndr tcv vis, ty') <- splitForAllForAllTyBinder_maybe ty
       , (subst', tcv') <- Type.substVarBndr subst tcv
       , let oss' | isTyVar tcv = oss
                  | otherwise   = oss1
         -- A forall can bind a CoVar, in which case
         -- we consume one of the [OneShotInfo]
       , (in_scope, EI bs mco) <- go n oss' subst' ty'
       = (in_scope, EI (tcv' : bs) (mkEtaForAllMCo (Bndr tcv' vis) ty' mco))

       ----------- Function types  (t1 -> t2)
       | Just (_af, mult, arg_ty, res_ty) <- splitFunTy_maybe ty
       = if typeHasFixedRuntimeRep arg_ty
            -- See Note [Representation polymorphism invariants] in GHC.Core
            -- See also test case typecheck/should_run/EtaExpandLevPoly

         then let (subst', eta_id) = freshEtaId n subst (Scaled mult arg_ty)
                     -- freshEtaId: avoid free vars of the original expression
                  eta_id' = eta_id `setIdOneShotInfo` one_shot
                  !(in_scope, EI bs mco) = go (n+1) oss1 subst' res_ty
              in  (in_scope, EI (eta_id' : bs) (mkFunResMCo eta_id' mco))

         else -- Rare case: we cannot make a lambda binder whose type does
              -- not have a fixed runtime representation, so stop expanding,
              -- quietly. See (AIB2) in Note [Arity invariants for bindings]
              -- Test case: typecheck/should_run/EtaExpandLevPoly
              (substInScopeSet subst, EI [] MRefl)

       ----------- Newtypes
       -- Given this:
       --      newtype T = MkT ([T] -> Int)
       -- Consider eta-expanding this
       --      doEtaExpansion 1 e T
       -- We want to get
       --      coerce T (\x::[T] -> (coerce ([T]->Int) e) x)
       | Just (co, ty') <- topNormaliseNewType_maybe ty
       , -- co :: ty ~ ty'
         let co' = Type.substCo subst co
             -- Remember to apply the substitution to co (#16979)
             -- (or we could have applied to ty, but then
             --  we'd have had to zap it for the recursive call)
       , (in_scope, EI bs mco) <- go n oss subst ty'
         -- mco :: subst(ty') ~ b1_ty -> ... -> bn_ty -> tr
       = (in_scope, EI bs (mkTransMCoR co' mco))

       | otherwise       -- We have been asked for more arity than the type exposes:
                         -- its type isn't a function.  Stop expanding, quietly.
       = (substInScopeSet subst, EI [] MRefl)
         -- This happens, for example, if we are asked to eta-expand
         --     case unsafeEqualityProof @(Int->Int->Int) @Any of
         --       UnsafeRefl co -> (\x y. e) |> (.. :: (Int->Int->Int) ~R# Any)
         -- `exprEtaExpandArity` looks through the case and the cast, and finds
         -- arity 2; but the type of the whole expression is Any.
         -- Happy-generated parsers do this a lot (#28287).
         -- See Note [Arity trimming]

mkEtaForAllMCo :: ForAllTyBinder -> Type -> MCoercion -> MCoercion
mkEtaForAllMCo (Bndr tcv vis) ty mco
  = case mco of
      MRefl | isCoreTyLamForAllTyFlag vis -> MRefl
            | otherwise                   -> mk_fco (mkRepReflCo ty)
      MCo co                              -> mk_fco co
  where
    mk_fco co = MCo (mkForAllCo tcv vis coreTyLamForAllTyFlag MRefl co)
    -- coreTyLamForAllTyFlag: See Note [The EtaInfo mechanism], particularly
    -- the (EtaInfo Invariant).  (sym co) wraps a lambda that always has
    -- a ForAllTyFlag of coreTyLamForAllTyFlag; see Note [Required foralls in Core]
    -- in GHC.Core.TyCo.Rep
    --
    -- Orientation: remember, the output of mkEtaForAllCo goes into an `EI bs mco`,
    -- and is SymCo'd in `etaInfoAbs`.  Hence the orientation of the visibility
    -- flags.  A bit of a brain-strain (#27557).


{-
************************************************************************
*                                                                      *
                Eta reduction
*                                                                      *
************************************************************************

Note [Eta reduction makes sense]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC's eta reduction transforms
   \x y. <fun> x y  --->  <fun>
We discuss when this is /sound/ in Note [Eta reduction soundness].
But even assuming it is sound, when is it /desirable/.  That
is what we discuss here.

This test is made by `ok_fun` in tryEtaReduce.

1. We want to eta-reduce only if we get all the way to a trivial
   expression; we don't want to remove extra lambdas unless we are
   going to avoid allocating this thing altogether.

   Trivial means *including* casts and type lambdas:
     * `\x. f x |> co  -->  f |> (ty(x) -> co)` (provided `co` doesn't mention `x`)
     * `/\a. \x. f @(Maybe a) x -->  /\a. f @(Maybe a)`
   See Note [Do not eta reduce PAPs] for why we insist on a trivial head.

Of course, eta reduction is not always sound. See Note [Eta reduction soundness]
for when it is.

When there are multiple arguments, we might get multiple eta-redexes. Example:
   \x y. e x y
   ==> { reduce \y. (e x) y in context \x._ }
   \x. e x
   ==> { reduce \x. e x in context _ }
   e
And (1) implies that we never want to stop with `\x. e x`, because that is not a
trivial expression. So in practice, the implementation works by considering a
whole group of leading lambdas to reduce.

These delicacies are why we don't simply use 'exprIsTrivial' and 'exprIsHNF'
in 'tryEtaReduce'. Alas.

Note [Eta reduction soundness]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC's eta reduction transforms
   \x y. <fun> x y  --->  <fun>
For soundness, we obviously require that `x` and `y`
to not occur free. But what /other/ restrictions are there for
eta reduction to be sound?

We discuss separately what it means for eta reduction to be
/desirable/, in Note [Eta reduction makes sense].

Eta reduction is *not* a sound transformation in general, because it
may change termination behavior if *value* lambdas are involved:
  `bot`  /=  `\x. bot x`   (as can be observed by a simple `seq`)
The past has shown that oversight of this fact can not only lead to endless
loops or exceptions, but also straight out *segfaults*.

Nevertheless, we can give the following criteria for when it is sound to
perform eta reduction on an expression with n leading lambdas `\xs. e xs`
(checked in 'is_eta_reduction_sound' in 'tryEtaReduce', which focuses on the
case where `e` is trivial):

(EtaA) It is sound to eta-reduce n arguments as long as n does not exceed the
    `exprArity` of `e`. (Needs Arity analysis.) This criterion exploits information
    about how `e` is *defined*.  For example:
      f = \xy. g x y   ===>    f = g
    This eta-reduction is good only if `g` has arity at least 2, otherwise
    f's arity will decrease from 2 to 1.
    c.f. Note [Arity robustness] in GHC.Core.Opt.Simplify.Env.

    Another example: If `e = \x. bot` then we know it won't diverge until it
    is called with one argument. Hence it is safe to eta-reduce `\x. e x` to `e`.
    By contrast, it would be *unsound* to eta-reduce 2 args, `\x y. e x y` to `e`:
    `e 42` diverges when `(\x y. e x y) 42` does not.

(EtaS) It is sound to eta-reduce n arguments in an evaluation context in which all
    calls happen with at least n arguments. (Needs Strictness analysis.)
    NB: This treats evaluations like a call with 0 args.
    NB: This criterion exploits information about how `e` is *used*.

    Example: Given a function `g` like
      `g c = Just (c 1 2 + c 2 3)`
    it is safe to eta-reduce the arg in `g (\x y. e x y)` to `g e` without
    knowing *anything* about `e` (perhaps it's a parameter occ itself), simply
    because `g` always calls its parameter with 2 arguments.
    It is also safe to eta-reduce just one arg, e.g., `g (\x. e x)` to `g e`.
    By contrast, it would *unsound* to eta-reduce 3 args in a call site
    like `g (\x y z. e x y z)` to `g e`, because that diverges when
    `e = \x y. bot`.

    Could we relax to "*At least one call in the same trace* is with n args"?
    No. Consider what happens for
      ``g2 c = c True `seq` c False 42``
    Here, `g2` will call `c` with 2 arguments (if there is a call at all).
    But it is unsound to eta-reduce the arg in `g2 (\x y. e x y)` to `g2 e`
    when `e = \x. if x then bot else id`, because the latter will diverge when
    the former would not. Fortunately, the strictness analyser will report
    "Not always called with two arguments" for `g2` and we won't eta-reduce.

    See Note [Eta reduction based on evaluation context] for the implementation
    details. This criterion is tested extensively in T21261.

(EtaR) Note [Eta reduction in recursive RHSs] tells us that we should not
    eta-reduce `f` in its own RHS and describes our fix.
    There we have `f = \x. f x` and we should not eta-reduce to `f=f`. Which
    might change a terminating program (think @f `seq` e@) to a non-terminating
    one.

(EtaE) (See fun_arity in tryEtaReduce.) As a perhaps special case on the
    boundary of (EtaA) and (EtaS), when we know that a fun binder `f` is in
    WHNF, we simply assume it has arity 1 and apply (EtaA).  Example:
       g f = f `seq` \x. f x
    Here it's sound eta-reduce `\x. f x` to `f`, because `f` can't be bottom
    after the `seq`. This turned up in #7542.

(EtaT) Type and dictionary abstraction. Regardless of whether 'f' is a value, it
   is always sound to reduce /type lambdas/, thus:
        (/\a -> f @a)  -->   f
   Moreover, we always want to, because it makes RULEs apply more often:
      This RULE:    `forall g. foldr (build (/\a -> g @a))`
      should match  `foldr (build (/\b -> ...something complex...))`
   and the simplest way to do so is eta-reduce `/\a -> g @a` in the RULE to `g`.

   More debatably, we extend this to dictionary arguments too, because the type
   checker can insert these eta-expanded versions, with both type and dictionary
   lambdas; hence the slightly ad-hoc (all ok_lam bndrs).  That is, we eta-reduce
        \(d::Num a). f d   -->   f
   regardless of f's arity. Its not clear whether or not this is important, and
   it is not in general sound.  But that's the way it is right now.

And here are a few more technical criteria for when it is *not* sound to
eta-reduce that are specific to Core and GHC:

(EtaJ) We may not undersaturate join points.
    See (JP1) in Note [Invariants on join points] in GHC.Core, and #20599.

(EtaB) We may not undersaturate functions with no binding.
    See Note [Eta expanding primops].

(EtaW) We may not undersaturate StrictWorkerIds.
    See Note [CBV Function Ids: overview] in GHC.Types.Id.Info.


Here is a list of historic notes surrounding unsound eta-reduction:

(EtaMult) We used to disable eta-reduction if performing it would change multiplicity.
  For example:
      (\x. K x) :: Int -> T    but    K :: Int %1 -> T
  But that (a) inhibits beneficial eta-reduction (b) costs extra work to check, and
  now we don't even try. See Note [Linting linearity] in GHC.Core.Lint, esp EXAMPLE 4

(EtaBot) Consider
        f = \x.f x
        h y = case (case y of { True -> f `seq` True; False -> False }) of
                True -> ...; False -> ...
  If we (unsoundly) eta-reduce f to get f=f, the strictness analyser
  says f=bottom, and replaces the (f `seq` True) with just
  (f `cast` unsafe-co).
  [SG in 2022: I don't think worker/wrapper would do this today.]
  BUT, as things stand, 'f' got arity 1, and it *keeps* arity 1 (perhaps also
  wrongly). So CorePrep eta-expands the definition again, so that it does not
  terminate after all.
  Result: seg-fault because the boolean case actually gets a function value.
  See #1947.

Note [Do not eta reduce PAPs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
I considered eta-reducing if the result is a PAP:
   \x. f e1 e2 x  ==>   f e1 e2

This reduces clutter, sometimes a lot. See Note [Do not eta-expand PAPs]
in GHC.Core.Opt.Simplify.Utils, where we are careful not to eta-expand
a PAP.  If eta-expanding is bad, then eta-reducing is good!

But note that we don't want to eta-reduce
     \x y.  f <expensive> x y
to
     f <expensive>
The former has arity 2, and repeats <expensive> for every call of the
function; the latter has arity 0, and shares <expensive>.  We don't want
to change behaviour.  Hence the call to exprIsCheap in ok_fun.

I noticed this when examining #18993 and, although it is delicate,
eta-reducing to a PAP happens to fix the regression in #18993.

HOWEVER, if we transform
   \x. f y x   ==>   f y
that might mean that f isn't saturated any more, and does not inline.
This led to some other regressions.

TL;DR currently we do /not/ eta reduce if the result is a PAP.

Note [Eta reduction with casted arguments]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider
    (\(x:t3). f (x |> g)) :: t3 -> t2
  where
    f :: t1 -> t2
    g :: t3 ~ t1
This should be eta-reduced to

    f |> (sym g -> t2)

So we need to accumulate a coercion, pushing it inward (past
variable arguments only) thus:
(ECA1)   \x. f (x |> co_arg) |> co  -->  (f |> (sym co_arg -> co))
(ECA2)   \x. f (x:t)         |> co  -->  (f |> (t -> co))
(ECA3)   \x. f (x:t1~#t2)    |> co  -->  (f |> (t1~#t2 => co))
(ECA4)   \x. f @ a           |> co  -->  (f |> (forall a.co))

(ECA1,2,4) are implemented by the `go` equations in `tryEtaReduce`.
However (ECA3) is not implemented -- it could be, perhaps by spotting
an argument that is (Coercion (CoVar x)), but it seems like a rare case.

Note [Eta reduction with casted function]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Since we are pushing a coercion inwards, it is easy to accommodate
    (\xy. (f x |> g) y)
    (\xy. (f x y) |> g)

See the `(Cast e co)` equation for `go` in `tryEtaReduce`.  The
eta-expander pushes those casts outwards, so you might think we won't
ever see a cast here, but if we have
  \xy. (f x y |> g)
we will call tryEtaReduce [x,y] (f x y |> g), and we'd like that to
work.  This happens in GHC.Core.Opt.Simplify.Utils.mkLam, where
eta-expansion may be turned off (by sm_eta_expand).

Note [Eta reduction based on evaluation context]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Note [Eta reduction soundness], criterion (EtaS) allows us to eta-reduce
`g (\x y. e x y)` to `g e` when we know that `g` always calls its parameter with
at least 2 arguments. So how do we read that off `g`'s demand signature?

Let's take the simple example of #21261, where `g` (actually, `f`) is defined as
  g c = c 1 2 + c 3 4
Then this is how the pieces are put together:

  * Demand analysis infers `<SC(S,C(1,L))>` for `g`'s demand signature

  * When the Simplifier next simplifies the argument in `g (\x y. e x y)`, it
    looks up the *evaluation context* of the argument in the form of the
    sub-demand `C(S,C(1,L))` and stores it in the 'SimplCont'.
    (Why does it drop the outer evaluation cardinality of the demand, `S`?
    Because it's irrelevant! When we simplify an expression, we do so under the
    assumption that it is currently under evaluation.)
    This sub-demand literally says "Whenever this expression is evaluated, it
    is called with at least two arguments, potentially multiple times".

  * Then the simplifier takes apart the lambda and simplifies the lambda group
    and then calls 'tryEtaReduce' when rebuilding the lambda, passing the
    evaluation context `C(S,C(1,L))` along. Then we simply peel off 2 call
    sub-demands `Cn` and see whether all of the n's (here: `S=C_1N` and
    `1=C_11`) were strict. And strict they are! Thus, it will eta-reduce
    `\x y. e x y` to `e`.

Note [Eta reduction in recursive RHSs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Consider the following recursive function:
  f = \x. ....g (\y. f y)....
The recursive call of f in its own RHS seems like a fine opportunity for
eta-reduction because f has arity 1. And often it is!

Alas, that is unsound in general if the eta-reduction happens in a tail context.
Making the arity visible in the RHS allows us to eta-reduce
  f = \x -> f x
to
  f = f
which means we optimise terminating programs like (f `seq` ()) into
non-terminating ones. Nor is this problem just for tail calls.  Consider
  f = id (\x -> f x)
where we have (for some reason) not yet inlined `id`.  We must not eta-reduce to
  f = id f
because that will then simplify to `f = f` as before.

An immediate idea might be to look at whether the called function is a local
loopbreaker and refrain from eta-expanding. But that doesn't work for mutually
recursive function like in #21652:
  f = g
  g* x = f x
Here, g* is the loopbreaker but f isn't.

What can we do?

Fix 1: Zap `idArity` when analysing recursive RHSs and re-attach the info when
    entering the let body.
    Has the disadvantage that other transformations which make use of arity
    (such as dropping of `seq`s when arity > 0) will no longer work in the RHS.
    Plus it requires non-trivial refactorings to both the simple optimiser (in
    the way `subst_opt_bndr` is used) as well as the Simplifier (in the way
    `simplRecBndrs` and `simplRecJoinBndrs` is used), modifying the SimplEnv's
    substitution twice in the process. A very complicated stop-gap.

Fix 2: Pass the set of enclosing recursive binders to `tryEtaReduce`; these are
    the ones we should not eta-reduce. All call-site must maintain this set.
    Example:
      rec { f1 = ....rec { g = ... (\x. g x)...(\y. f2 y)... }...
          ; f2 = ...f1... }
    when eta-reducing those inner lambdas, we need to know that we are in the
    rec group for {f1, f2, g}.
    This is very much like the solution in Note [Speculative evaluation] in
    GHC.CoreToStg.Prep.
    It is a bit tiresome to maintain this info, because it means another field
    in SimplEnv and SimpleOptEnv.

We implement Fix (2) because of it isn't as complicated to maintain as (1).
Plus, it is the correct fix to begin with. After all, the arity is correct,
but doing the transformation isn't. The moving parts are:
  * A field `scRecIds` in `SimplEnv` tracks the enclosing recursive binders
  * We extend the `scRecIds` set in `GHC.Core.Opt.Simplify.simplRecBind`
  * We consult the set in `is_eta_reduction_sound` in `tryEtaReduce`
The situation is very similar to Note [Speculative evaluation] which has the
same fix.
-}

-- | `tryEtaReduce [x,y,z] e sd` returns `Just e'` if `\x y z -> e` is evaluated
-- according to `sd` and can soundly and gainfully be eta-reduced to `e'`.
tryEtaReduce :: UnVarSet -> [Var] -> CoreExpr -> SubDemand -> Maybe CoreExpr
-- Return an expression equal to (\bndrs. body)
-- See Note [Eta reduction soundness]
-- and Note [Eta reduction makes sense] when that is the case.
-- and Note [Eta reduction based on evaluation context] for the `eval_sd` arg
tryEtaReduce rec_ids bndrs body eval_sd
  = go (reverse bndrs) body MRefl
  where
    incoming_arity = count isId bndrs -- See (EtaA) in Note [Eta reduction soundness]

    go :: [Var]            -- Binders, innermost first, types [a3,a2,a1]
       -> CoreExpr         -- Of type tr
       -> MCoercion        -- Of type tr ~ ts
       -> Maybe CoreExpr   -- Of type a1 -> a2 -> a3 -> ts
    -- See Note [Eta reduction with casted arguments]
    -- for why we have an accumulating coercion
    --
    -- Invariant: (go bs body co) returns an expression
    --            equivalent to (\(reverse bs). (body |> co))

    -- See Note [Eta reduction with casted function]
    go bs (Cast e co1) co2
      = go bs e (co1 `mkTransMCoR` co2)

    go bs (Tick t e) co
      | tickishFloatable t
      = fmap (Tick t) $ go bs e co
      -- Float app ticks: \x -> Tick t (e x) ==> Tick t e

    -- Implements (ECA4)
    go all_bs@(b : bs) all_e@(App fun (Type arg_ty)) mco
      | Just tv <- getTyVar_maybe arg_ty
      , b == tv
      , Just (bndr, body_ty) <- splitForAllForAllTyBinder_maybe (exprType fun)
      = go bs fun (mkEtaReduceForAllMCo bndr body_ty tv mco)

      | otherwise
      = go_finish all_bs all_e mco
        -- Want to go to the finish case; see the call
        -- to (all isTyVar remaining_bndrs) there

    -- Implements (ECA1,2)
    go (b : bs) (App fun val_arg) mco
      | Just (v, arg_mco, arg_ticks) <- getTrivialHead_maybe val_arg
      , b == v
      , Just co' <- mkEtaReduceFunCo (exprType fun) arg_mco mco
      = fmap (flip (foldr mkTick) arg_ticks) $
        go bs fun co'
        -- Float arg ticks: \x -> e (Tick t x) ==> Tick t e

    go bs fun co = go_finish bs fun co

    go_finish remaining_bndrs fun co
      | all isTyVar remaining_bndrs
            -- If all the remaining_bnrs are tyvars, then the etad_exp
            --    will be trivial, which is what we want.
            -- e.g. We might have  /\a \b. f [a] b, and we want to
            --      eta-reduce to  /\a. f [a]
            -- We don't want to give up on this one: see #20040
            -- See Note [Eta reduction makes sense], point (1)
      , remaining_bndrs `ltLength` bndrs
            -- Only reply Just if /something/ has happened
      , ok_fun fun
      , let used_vars     = exprFreeVars fun `unionVarSet` tyCoVarsOfMCo co
            reduced_bndrs = mkVarSet (dropList remaining_bndrs bndrs)
            -- reduced_bndrs are the ones we are eta-reducing away
      , used_vars `disjointVarSet` reduced_bndrs
          -- Check for any of the reduced_bndrs (about to be dropped)
          -- free in the result, including the accumulated coercion.
          -- See Note [Eta reduction makes sense], intro and point (1)
          -- NB: don't compute used_vars from exprFreeVars (mkCast fun co)
          --     because the latter may be ill formed if the guard fails (#21801)
      = Just (mkLams (reverse remaining_bndrs) (mkCastMCo fun co))

      | otherwise
      = Nothing

    ---------------
    -- See Note [Eta reduction makes sense], point (1)
    ok_fun (App fun (Type {})) = ok_fun fun
    ok_fun (Cast fun _)        = ok_fun fun
    ok_fun (Tick _ expr)       = ok_fun expr
    ok_fun (Var fun_id)        = is_eta_reduction_sound fun_id
    ok_fun _fun                = False

    ---------------
    -- See Note [Eta reduction soundness], this is THE place to check soundness!
    is_eta_reduction_sound fun
      | fun `elemUnVarSet` rec_ids          -- Criterion (EtaR)
      = False -- Don't eta-reduce in fun in its own recursive RHSs

      | cantEtaReduceFun fun                -- Criteria (EtaJ), (EtaW), (EtaB)
      = False -- Function can't be eta reduced to arity 0
              -- without violating invariants of Core and GHC

      | otherwise
      = -- Check that eta-reduction won't make the program stricter...
        fun_arity fun >= incoming_arity          -- Criterion (EtaA) and (EtaE)
        || all_calls_with_arity incoming_arity   -- Criterion (EtaS)
        || all ok_lam bndrs                      -- Criterion (EtaT)

    all_calls_with_arity n = isStrict (fst $ peelManyCalls n eval_sd)
       -- See Note [Eta reduction based on evaluation context]

    ---------------
    fun_arity fun
       | arity > 0                           = arity
       | isEvaldUnfolding (idUnfolding fun)  = 1
           -- See Note [Eta reduction soundness], criterion (EtaE)
       | otherwise                           = 0
       where
         arity = idArity fun

    ---------------
    ok_lam v = isTyVar v || isEvId v
    -- See Note [Eta reduction soundness], point (EtaT)


-----------------
getTrivialHead_maybe :: CoreExpr -> Maybe (Id, MCoercion, [CoreTickish])
-- (getTrivialHead_maybe e) returns (Just (fn, co,ts))
-- if `e` looks like (Tick ts (fn |> co)) and ts are floatable
-- So  co :: fn_ty ~ arg_ty

getTrivialHead_maybe (Var v)
   = Just (v, MRefl, [])

getTrivialHead_maybe (Cast e co_outer)
   = do { (v, mco_inner, ticks) <- getTrivialHead_maybe e
        ; return (v, mco_inner `mkTransMCoL` co_outer, ticks) }

getTrivialHead_maybe (Tick t arg)
   | tickishFloatable t
   = do { (v, co, ticks) <- getTrivialHead_maybe arg
        ; return (v, co, t:ticks) }

getTrivialHead_maybe _ = Nothing

-----------------
mkEtaReduceFunCo :: Type -> MCoercion -> MCoercion -> Maybe MCoercion
mkEtaReduceFunCo _ MRefl MRefl
  = Just MRefl    -- Very common case
mkEtaReduceFunCo fun_ty arg_mco res_mco
  | Just (ftf, mult, arg_ty, res_ty) <- splitFunTy_maybe fun_ty
  --   fun_ty = arg_ty -> res_ty
  --   sym arg_mco : arg_ty ~ inner_arg_ty
  --       res_mco : res_ty ~ outer_res_ty
  , let arg_co  = mCoToCo Representational arg_ty arg_mco
        res_co  = mCoToCo Representational res_ty res_mco
        mult_co = multToCo mult
        ftf'    = chooseFunTyFlag (coercionLKind arg_co) (coercionRKind res_co)
  = Just (MCo (mkFunCo2 Representational ftf ftf' mult_co (mkSymCo arg_co) res_co))
              -- (arg_ty -> res_ty) ~ (inner_arg_ty -> outer_res_ty)
  | otherwise
  = Nothing

-----------------
mkEtaReduceForAllMCo :: ForAllTyBinder -> Type -> TyVar -> MCoercion -> MCoercion
-- Very similar to mkEtaForAllMCo, but with
-- the visibilities the other way around.  Tiresome.
--   mkEtaReduceForAllMCo (forall a[vis]. body_ty) b (co :: ty1 ~ ty2)
--     (where `b` may be free in `ty1` and `ty2`)
--   = ForAllCo b[vis]~[spec]. (co :: ty1 ~ ty2)
-- where `coreTyLamForAllTyFlag` is  [spec]
mkEtaReduceForAllMCo (Bndr fun_tv vis) body_ty tv mco
  = case mco of
      MRefl  | isCoreTyLamForAllTyFlag vis
                -- The lambda we are eta-reducing always has visibility
                -- 'coreTyLamForAllTyFlag' which may or may not match the
                -- visibility on the inner function (#24014)
             -> MRefl
             | otherwise
             -> MCo $ mkForAllCo fun_tv vis coreTyLamForAllTyFlag MRefl refl_co
      MCo co -> MCo $ mkForAllCo tv     vis coreTyLamForAllTyFlag MRefl co
                -- Tricky: `fun_tv` scopes over `body_ty` and hence over `refl_co`
                --    but: `tv` scopes over `mco` and hence over `co`
  where
    refl_co = mkRepReflCo body_ty

{- *********************************************************************
*                                                                      *
              The "push rules"
*                                                                      *
************************************************************************

Here we implement the "push rules" from FC papers:

* The push-argument rules, where we can move a coercion past an argument.
  We have
      (fun |> co) arg
  and we want to transform it to
    (fun arg') |> co'
  for some suitable co' and transformed arg'.

* The PushK rule for data constructors.  We have
       (K e1 .. en) |> co
  and we want to transform to
       (K e1' .. en')
  by pushing the coercion into the arguments
-}

pushCoArgs :: CoercionR -> [CoreArg] -> Maybe ([CoreArg], MCoercion)
pushCoArgs co []         = return ([], MCo co)
pushCoArgs co (arg:args) = do { (arg',  m_co1) <- pushCoArg  co  arg
                              ; case m_co1 of
                                  MCo co1 -> do { (args', m_co2) <- pushCoArgs co1 args
                                                 ; return (arg':args', m_co2) }
                                  MRefl  -> return (arg':args, MRefl) }

pushMCoArg :: MCoercionR -> CoreArg -> Maybe (CoreArg, MCoercion)
pushMCoArg MRefl    arg = Just (arg, MRefl)
pushMCoArg (MCo co) arg = pushCoArg co arg

pushCoArg :: CoercionR -> CoreArg -> Maybe (CoreArg, MCoercion)
-- We have (fun |> co) arg, and we want to transform it to
--         (fun arg) |> co
-- This may fail, e.g. if (fun :: N) where N is a newtype
-- C.f. simplCast in GHC.Core.Opt.Simplify
-- 'co' is always Representational
pushCoArg co arg
  | Type ty <- arg
  = do { (_, ty', m_co') <- pushCoTyArg co ty
       ; return (Type ty', m_co') }
  | otherwise
  = do { (_, arg_mco, m_co') <- pushCoValArg co
       ; let arg_mco' = checkReflexiveMCo arg_mco
             -- checkReflexiveMCo: see Note [Check for reflexive casts in eta expansion]
             -- The coercion is very often (arg_co -> res_co), but without
             -- the argument coercion actually being ReflCo
       ; return (arg `mkCastMCo` arg_mco', m_co') }

pushCoTyArg :: CoercionR -> Type -> Maybe (Type, Type, MCoercionR)
-- We have (fun |> co) @ty
-- Push the coercion through to return
--         (fun @ty') |> co'
-- 'co' is always Representational
-- If the returned coercion is Nothing, then it would have been reflexive;
-- it's faster not to compute it, though.
pushCoTyArg co arg_ty
  -- The following is inefficient - don't do `eqType` here, the coercion
  -- optimizer will take care of it. See #14737.
  -- -- | tyL `eqType` tyR
  -- -- = Just (ty, Nothing)

  | Just (ty, _) <- isReflCo_maybe co
  = Just (ty, arg_ty, MRefl)

  | isForAllTy_ty tyL
  = assertPpr (isForAllTy_ty tyR) (ppr co $$ ppr arg_ty) $
    Just (tyL, arg_ty `mkCastTy` co1, MCo co2)

  | otherwise
  = Nothing
  where
    -- co :: tyL ~R tyR
    -- tyL = forall (a1 :: k1). ty1
    -- tyR = forall (a2 :: k2). ty2
    tyL = coercionLKind co
    tyR = coercionRKind co -- Used only in assertions and debug messages

    co1 = mkSymCo (mkSelCo SelForAll co)
       -- co1 :: k2 ~N k1
       -- Note that SelCo extracts a Nominal equality between the
       -- kinds of the types related by a coercion between forall-types.
       -- See the SelCo case in GHC.Core.Lint.

    co2 = mkInstCo co (mkGReflLeftCo Nominal arg_ty co1)
        -- co2 :: ty1[ (arg_ty|>co1)/a1 ] ~R ty2[ arg_ty/a2 ]
        -- Arg of mkInstCo is always nominal, hence Nominal

-- | If @pushCoValArg co = Just (tyL, co_arg, co_res)@, then
--
--   co :: tyL ~R# tyR
-- and
--   (\x.body) |> co  =  (\y. let { x = y |> co_arg } in body) |> co_res)
--
-- or, equivalently
--
--    (fun |> co) arg  =  (fun (arg |> co_arg)) |> co_res
--
-- If the LHS is well-typed, then so is the RHS. In particular, the argument
-- @arg |> co_arg@ is guaranteed to have a fixed 'RuntimeRep', in the sense of
-- Note [Fixed RuntimeRep] in GHC.Tc.Utils.Concrete.
pushCoValArg :: CoercionR -> Maybe (Type, MCoercionR, MCoercionR)
pushCoValArg co
  -- The following is inefficient - don't do `eqType` here, the coercion
  -- optimizer will take care of it. See #14737.
  -- -- | tyL `eqType` tyR
  -- -- = Just (mkRepReflCo arg, Nothing)

  | Just (ty, _) <- isReflCo_maybe co
  = Just (ty, MRefl, MRefl)

  | isFunTy tyL
  , (_, co1, co2) <- decomposeFunCo co
      -- If   co  :: (tyL1 -> tyL2) ~ (tyR1 -> tyR2)
      -- then co1 :: tyL1 ~ tyR1
      --      co2 :: tyL2 ~ tyR2

  , typeHasFixedRuntimeRep new_arg_ty
    -- We can't push the coercion inside if it would give rise to
    -- a representation-polymorphic argument.
    --
    -- See Note [Representation polymorphism invariants] in GHC.Core
    -- test: typecheck/should_run/EtaExpandLevPoly

  = assertPpr (isFunTy tyL && isFunTy tyR)
     (vcat [ text "co:" <+> ppr co
           , text "old_arg_ty:" <+> ppr old_arg_ty
           , text "new_arg_ty:" <+> ppr new_arg_ty ]) $
    Just (tyL, coToMCo (mkSymCo co1), coToMCo co2)
    -- Critically, coToMCo to checks for ReflCo; the whole coercion may not
    -- be reflexive, but either of its components might be
    -- We could use isReflexiveCo, but it's not clear if the benefit
    -- is worth the cost, and it makes no difference in #18223

  | otherwise
  = Nothing
  where
    tyL        = coercionLKind co
    new_arg_ty = funArgTy tyL

    -- These two are used only in assertions and debug messages
    tyR        = coercionRKind co
    old_arg_ty = funArgTy tyR

pushCoercionIntoLambda
    :: HasDebugCallStack => InScopeSet -> Var -> CoreExpr -> CoercionR -> Maybe (Var, CoreExpr)
-- This implements the Push rule from the paper on coercions
--    (\x. e) |> co
-- ===>
--    (\x'. e |> co')
pushCoercionIntoLambda in_scope x e co
    | assert (not (isTyVar x) && not (isCoVar x)) True
    , Pair s1s2 t1t2 <- coercionKind co
    , Just {}              <- splitFunTy_maybe s1s2
    , Just (_, w1, t1,_t2) <- splitFunTy_maybe t1t2
    , (_, co1, co2)  <- decomposeFunCo co
    , typeHasFixedRuntimeRep t1
      -- We can't push the coercion into the lambda if it would create
      -- a representation-polymorphic binder.
    = let
          -- Should we optimize the coercions here?
          -- Otherwise they might not match too well
          x' = x `setIdType` t1 `setIdMult` w1
          in_scope' = in_scope `extendInScopeSet` x'
          subst' =
            extendIdSubst (setInScope emptySubst in_scope')
              x
              (mkCast (Var x') (mkSymCo co1))
            -- We substitute x' for x, except we need to preserve types.
            -- The types are as follows:
            --   x :: s1,  x' :: t1,  co1 :: s1 ~# t1,
            -- so we extend the substitution with x |-> (x' |> sym co1).
      in Just (x', substExpr subst' e `mkCast` co2)
    | otherwise
    = Nothing

pushCoDataCon :: DataCon -> [CoreExpr] -> MCoercionR
              -> Maybe (DataCon
                       , [Type]      -- Universal type args
                       , [CoreExpr]) -- All other args incl existentials
-- Implement the KPush reduction rule as described in "Down with kinds"
-- The transformation applies iff we have
--      (C e1 ... en) `cast` co
-- where co :: (T t1 .. tn) ~ (T s1 .. sn)
-- The left-hand one must be a T, because exprIsConApp returned True
-- but the right-hand one might not be.  (Though it usually will.)
pushCoDataCon dc dc_args MRefl    = Just $! (push_dc_refl dc dc_args)
pushCoDataCon dc dc_args (MCo co) = push_dc_gen  dc dc_args co (coercionKind co)

push_dc_refl :: DataCon -> [CoreExpr] -> (DataCon, [Type], [CoreExpr])
push_dc_refl dc dc_args
  = (dc, map exprToType univ_ty_args, rest_args)
  where
    !(univ_ty_args, rest_args) = splitAtList (dataConUnivTyVars dc) dc_args

push_dc_gen :: DataCon -> [CoreExpr] -> CoercionR -> Pair Type
            -> Maybe (DataCon, [Type], [CoreExpr])
push_dc_gen dc dc_args co (Pair from_ty to_ty)
  | from_ty `eqType` to_ty  -- try cheap test first
  = Just $! (push_dc_refl dc dc_args)

  | Just (to_tc, to_tc_arg_tys) <- splitTyConApp_maybe to_ty
  , to_tc == dataConTyCon dc
        -- These two tests can fail; we might see
        --      (C x y) `cast` (g :: T a ~ S [a]),
        -- where S is a type function.  In fact, exprIsConApp
        -- will probably not be called in such circumstances,
        -- but there's nothing wrong with it
  = Just (push_data_con to_tc to_tc_arg_tys dc dc_args co Representational)

  | otherwise
  = Nothing


push_data_con :: TyCon -> [Type] -> DataCon -> [CoreExpr]
              -> CoercionR -> Role                  -- Coercion and its role
              -> (DataCon, [Type], [CoreExpr])
push_data_con to_tc to_tc_arg_tys dc dc_args co role
  = assertPpr (eqTypeIgnoringMultiplicity from_ty dc_app_ty) dump_doc $
    assertPpr (equalLength val_args arg_tys) dump_doc $
    assertPpr (role == coercionRole co)      dump_doc $
    assertPpr (isInjectiveTyCon to_tc role)  dump_doc $
    -- isInjectiveTyCon: see (UCM9) in Note [Unary class magic]
    --                   in GHC.Core.TyCon
    (dc, to_tc_arg_tys, to_ex_args ++ new_val_args)
  where
    Pair from_ty to_ty = coercionKind co
    tc_arity       = tyConArity to_tc
    dc_univ_tyvars = dataConUnivTyVars dc
    dc_ex_tcvars   = dataConExTyCoVars dc
    arg_tys        = dataConRepArgTys dc

    dc_app_ty = mkTyConApp to_tc (map exprToType $ takeList dc_univ_tyvars dc_args)

    non_univ_args  = dropList dc_univ_tyvars dc_args
    (ex_args, val_args) = splitAtList dc_ex_tcvars non_univ_args

    -- Make the "Psi" from the paper
    omegas = decomposeCo tc_arity co (tyConRolesX role to_tc)
    (psi_subst, to_ex_arg_tys)
      = liftCoSubstWithEx dc_univ_tyvars
                          omegas
                          dc_ex_tcvars
                          (map exprToType ex_args)

      -- Cast the value arguments (which include dictionaries)
    new_val_args = zipWith cast_arg (map scaledThing arg_tys) val_args
    cast_arg arg_ty arg = mkCast arg (psi_subst arg_ty)

    to_ex_args = map Type to_ex_arg_tys

    dump_doc = vcat [ppr dc, ppr dc_univ_tyvars, ppr dc_ex_tcvars
                    , ppr arg_tys, ppr dc_args
                    , ppr ex_args, ppr val_args, ppr co, ppr from_ty, ppr to_ty, ppr to_tc
                    , ppr $ mkTyConApp to_tc (map exprToType $ takeList dc_univ_tyvars dc_args) ]

collectBindersPushingCo :: CoreExpr -> ([Var], CoreExpr)
-- Collect lambda binders, pushing coercions inside if possible
-- E.g.   (\x.e) |> g         g :: <Int> -> blah
--        = (\x. e |> SelCo (SelFun SelRes) g)
--
-- That is,
--
-- collectBindersPushingCo ((\x.e) |> g) === ([x], e |> SelCo (SelFun SelRes) g)
collectBindersPushingCo e
  = go [] e
  where
    -- Peel off lambdas until we hit a cast.
    go :: [Var] -> CoreExpr -> ([Var], CoreExpr)
    -- The accumulator is in reverse order
    go bs (Lam b e)   = go (b:bs) e
    go bs (Cast e co) = go_c bs e co
    go bs e           = (reverse bs, e)

    -- We are in a cast; peel off casts until we hit a lambda.
    go_c :: [Var] -> CoreExpr -> CoercionR -> ([Var], CoreExpr)
    -- (go_c bs e c) is same as (go bs e (e |> c))
    go_c bs (Cast e co1) co2 = go_c bs e (co1 `mkTransCo` co2)
    go_c bs (Lam b e)    co  = go_lam bs b e co
    go_c bs e            co  = (reverse bs, mkCast e co)

    -- We are in a lambda under a cast; peel off lambdas and build a
    -- new coercion for the body.
    go_lam :: [Var] -> Var -> CoreExpr -> CoercionR -> ([Var], CoreExpr)
    -- (go_lam bs b e c) is same as (go_c bs (\b.e) c)
    go_lam bs b e co
      | isTyVar b
      , let Pair tyL tyR = coercionKind co
      , assert (isForAllTy_ty tyL) $
        isForAllTy_ty tyR
      , isReflCo (mkSelCo SelForAll co)  -- See Note [collectBindersPushingCo]
      = go_c (b:bs) e (mkInstCo co (mkNomReflCo (mkTyVarTy b)))

      | isCoVar b
      , let Pair tyL tyR = coercionKind co
      , assert (isForAllTy_co tyL) $
        isForAllTy_co tyR
      , isReflCo (mkSelCo SelForAll co)  -- See Note [collectBindersPushingCo]
      , let cov = mkCoVarCo b
      = go_c (b:bs) e (mkInstCo co (mkNomReflCo (mkCoercionTy cov)))

      | isId b
      , let Pair tyL tyR = coercionKind co
      , assert (isFunTy tyL) $ isFunTy tyR
      , (co_mult, co_arg, co_res) <- decomposeFunCo co
      , isReflCo co_mult -- See Note [collectBindersPushingCo]
      , isReflCo co_arg  -- See Note [collectBindersPushingCo]
      = go_c (b:bs) e co_res

      | otherwise = (reverse bs, mkCast (Lam b e) co)

{- Note [collectBindersPushingCo]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
We just look for coercions of form
   <type> % w -> blah
(and similarly for foralls) to keep this function simple.  We could do
more elaborate stuff, but it'd involve substitution etc.
-}

{- *********************************************************************
*                                                                      *
                Join points
*                                                                      *
********************************************************************* -}

-------------------
-- | Split an expression into the given number of binders and a body,
-- eta-expanding if necessary. Counts value *and* type binders.
etaExpandToJoinPoint :: JoinArity -> CoreExpr -> ([CoreBndr], CoreExpr)
etaExpandToJoinPoint join_arity expr
  = go join_arity [] expr
  where
    go 0 rev_bs e         = (reverse rev_bs, e)
    go n rev_bs (Lam b e) = go (n-1) (b : rev_bs) e
    go n rev_bs e         = case etaBodyForJoinPoint n e of
                              (bs, e') -> (reverse rev_bs ++ bs, e')

etaExpandToJoinPointRule :: JoinArity -> CoreRule -> CoreRule
etaExpandToJoinPointRule _ rule@(BuiltinRule {})
  = warnPprTrace True "Can't eta-expand built-in rule:" (ppr rule)
      -- How did a local binding get a built-in rule anyway? Probably a plugin.
    rule
etaExpandToJoinPointRule join_arity rule@(Rule { ru_bndrs = bndrs, ru_rhs = rhs
                                               , ru_args  = args })
  | need_args == 0
  = rule
  | need_args < 0
  = pprPanic "etaExpandToJoinPointRule" (ppr join_arity $$ ppr rule)
  | otherwise
  = rule { ru_bndrs = bndrs ++ new_bndrs
         , ru_args  = args ++ new_args
         , ru_rhs   = new_rhs }
  -- new_rhs really ought to be occ-analysed (see GHC.Core Note
  -- [OccInfo in unfoldings and rules]), but it makes a module loop to
  -- do so; it doesn't happen often; and it doesn't really matter if
  -- the outer binders have bogus occurrence info; and new_rhs won't
  -- have dead code if rhs didn't.

  where
    need_args = join_arity - length args
    (new_bndrs, new_rhs) = etaBodyForJoinPoint need_args rhs
    new_args = varsToCoreExprs new_bndrs

-- Adds as many binders as asked for; assumes expr is not a lambda
etaBodyForJoinPoint :: Int -> CoreExpr -> ([CoreBndr], CoreExpr)
etaBodyForJoinPoint need_args body
  = go need_args body_ty (mkEmptySubst in_scope) [] body
  where
    go 0 _  _     rev_bs e
      = (reverse rev_bs, e)
    go n ty subst rev_bs e
      | Just (tv, res_ty) <- splitForAllTyCoVar_maybe ty
      , let (subst', tv') = substVarBndr subst tv
      = go (n-1) res_ty subst' (tv' : rev_bs) (e `App` varToCoreExpr tv')
        -- The varToCoreExpr is important: `tv` might be a coercion variable

      | Just (_, mult, arg_ty, res_ty) <- splitFunTy_maybe ty
      , let (subst', b) = freshEtaId n subst (Scaled mult arg_ty)
      = go (n-1) res_ty subst' (b : rev_bs) (e `App` varToCoreExpr b)
        -- The varToCoreExpr is important: `b` might be a coercion variable

      | otherwise
      = pprPanic "etaBodyForJoinPoint" $ int need_args $$
                                         ppr body $$ ppr (exprType body)

    body_ty = exprType body
    in_scope = mkInScopeSet (exprFreeVars body)
    -- We are wrapping `body` in lambdas, so the in-scope set must contain the
    -- /deep/ free vars of `body` (exprFreeVars returns deep free vars).
    -- Why? See Note [No type-shadowing in Core]: if body is just a variable
    --        (g :: forall (a::k). T k a -> Int)
    -- we must not shadow that `k` when adding the /\a (#23026).

--------------
freshEtaId :: Int -> Subst -> Scaled Type -> (Subst, Id)
-- Make a fresh Id, with specified type (after applying substitution)
-- It should be "fresh" in the sense that it's not in the in-scope set
-- of the TvSubstEnv; and it should itself then be added to the in-scope
-- set of the TvSubstEnv
--
-- The Int is just a reasonable starting point for generating a unique;
-- it does not necessarily have to be unique itself.
freshEtaId n subst ty
      = (subst', eta_id')
      where
        Scaled mult' ty' = Type.substScaledTyUnchecked subst ty
        eta_id' = uniqAway (substInScopeSet subst) $
                  mkSysLocalOrCoVar (fsLit "eta") (mkBuiltinUnique n) mult' ty'
                  -- "OrCoVar" since this can be used to eta-expand
                  -- coercion abstractions
        subst'  = extendSubstInScope subst eta_id'
