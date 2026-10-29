-----------------------------------------------------------------------------
--
-- Cmm optimisation
--
-- (c) The University of Glasgow 2006
--
-----------------------------------------------------------------------------
module GHC.Cmm.Opt (
        constantFoldNode,
        constantFoldExpr,
        cmmMachOpFold,
        cmmMachOpFoldM
 ) where

import GHC.Prelude

import GHC.Cmm.Utils
import GHC.Cmm
import GHC.Utils.Misc

import GHC.Utils.Panic
import GHC.Utils.Outputable
import GHC.Platform
import GHC.Types.Literal.Floating

import Data.Maybe
import Control.Monad (zipWithM, guard)
import GHC.Float


constantFoldNode :: Platform -> CmmNode e x -> CmmNode e x
constantFoldNode platform = mapExp (constantFoldExpr platform)

constantFoldExpr :: Platform -> CmmExpr -> CmmExpr
constantFoldExpr platform expr = case expr of
  CmmLoad addr ty align -> CmmLoad (fold addr) ty align
  CmmMachOp op args     -> cmmMachOpFold platform op (map fold args)
  CmmRegOff r 0         -> CmmReg r
  _                     -> expr
  where fold = constantFoldExpr platform

-- -----------------------------------------------------------------------------
-- MachOp constant folder

-- Now, try to constant-fold the MachOps.  The arguments have already
-- been optimized and folded.

cmmMachOpFold
    :: Platform
    -> MachOp       -- The operation from an CmmMachOp
    -> [CmmExpr]    -- The optimized arguments
    -> CmmExpr
cmmMachOpFold platform op args = fromMaybe (CmmMachOp op args) (cmmMachOpFoldM platform op args)

-- Returns Nothing if no rule applies, useful for Hoopl, also reduces
-- allocation!  A sum of a term and an integer comes back as it is, in a Just.
cmmMachOpFoldM
    :: Platform
    -> MachOp
    -> [CmmExpr]
    -> Maybe CmmExpr
cmmMachOpFoldM _ (MO_V_Broadcast lg _w) exprs =
  case exprs of
    [CmmLit l] -> Just $! CmmLit (CmmVec $ replicate lg l)
    _ -> Nothing
cmmMachOpFoldM _ (MO_VF_Broadcast lg _w) exprs =
  case exprs of
    [CmmLit l] -> Just $! CmmLit (CmmVec $ replicate lg l)
    _ -> Nothing

cmmMachOpFoldM plat (MO_V_Extract l _)  [v, (CmmLit (CmmInt idx W32))]
  | idx >= 0, idx < fromIntegral l
  = do
    es <- vectorElements_maybe plat v
    es !! fromInteger idx

cmmMachOpFoldM plat (MO_VF_Extract l _) [v, (CmmLit (CmmInt idx W32))]
  | idx >= 0, idx < fromIntegral l
  = do
    es <- vectorElements_maybe plat v
    es !! fromInteger idx

cmmMachOpFoldM plat op [v, newval@(CmmLit _), CmmLit (CmmInt idx W32)]
  | MO_V_Insert  l _ <- op = foldToVecLit l
  | MO_VF_Insert l _ <- op = foldToVecLit l
  where foldToVecLit l = do
          guard (idx >= 0 && idx < fromIntegral l)
          ls <- vectorElements_maybe plat v
          lits <- sequence $ map toLit_maybe (replaceAt (fromIntegral idx) (Just newval) ls)
          Just $! CmmLit (CmmVec lits)
        toLit_maybe (Just (CmmLit l)) = Just l
        toLit_maybe _ = Nothing

cmmMachOpFoldM _ op [CmmLit (CmmInt x rep)]
  | MO_WF_Bitcast width <- op = case width of
      W32 | res <- castWord32ToFloat (fromInteger x)
          -> Just (CmmLit (CmmFloat (floatToLitFloating res) LitFloat))
      W64 | res <- castWord64ToDouble (fromInteger x)
          -> Just (CmmLit (CmmFloat (doubleToLitFloating res) LitDouble))
      _ -> Nothing
  | otherwise
  = Just $! case op of
      MO_S_Neg _ -> CmmLit (CmmInt (narrowS rep (-x)) rep)
      MO_Not _   -> CmmLit (CmmInt (complement x) rep)

      -- these are interesting: we must first narrow to the
      -- "from" type, in order to truncate to the correct size.
      -- The final narrow/widen to the destination type
      -- is implicit in the CmmLit.
      MO_SS_Conv  from to -> CmmLit (CmmInt (narrowS from x) to)
      MO_UU_Conv  from to -> CmmLit (CmmInt (narrowU from x) to)
      MO_XX_Conv  from to -> CmmLit (CmmInt (narrowS from x) to)

      MO_SF_Round from to ->
        -- No ExcessPrecision for Cmm constant folding, so narrow appropriately.
        let (f, fty) = case to of
                  W32 -> ( floatToLitFloating (fromInteger $ narrowS from x), LitFloat)
                  W64 -> (doubleToLitFloating (fromInteger $ narrowS from x), LitDouble)
                  _ -> pprPanic "MO_SF_Round" (ppr to)
        in CmmLit (CmmFloat f fty)

      MO_F_Neg{}          -> invalidArgPanic
      MO_FS_Truncate{}    -> invalidArgPanic
      MO_FF_Conv{}        -> invalidArgPanic
      MO_FW_Bitcast{}     -> invalidArgPanic
      MO_VS_Neg{}         -> invalidArgPanic
      MO_VF_Neg{}         -> invalidArgPanic
      MO_RelaxedRead{}    -> invalidArgPanic
      MO_AlignmentCheck{} -> invalidArgPanic

      _ -> panic $ "cmmMachOpFoldM: unknown unary op: " ++ show op
      where invalidArgPanic = pprPanic "cmmMachOpFoldM" $
              text "Found" <+> pprMachOp op
                <+> text "illegally applied to an int literal"

-- Eliminate shifts that are wider than the shiftee
cmmMachOpFoldM _ op [_shiftee, CmmLit (CmmInt shift _)]
  | Just width <- isShift op
  , shift >= fromIntegral (widthInBits width)
  = Just $! CmmLit (CmmInt 0 width)
  where
    isShift (MO_Shl   w) = Just w
    isShift (MO_U_Shr w) = Just w
    isShift (MO_S_Shr w) = Just w
    isShift _            = Nothing

-- Eliminate conversion NOPs
cmmMachOpFoldM _ (MO_SS_Conv rep1 rep2) [x] | rep1 == rep2 = Just x
cmmMachOpFoldM _ (MO_UU_Conv rep1 rep2) [x] | rep1 == rep2 = Just x
cmmMachOpFoldM _ (MO_XX_Conv rep1 rep2) [x] | rep1 == rep2 = Just x

-- Eliminate nested conversions where possible
cmmMachOpFoldM platform conv_outer [CmmMachOp conv_inner [x]]
  | Just (rep1,rep2,signed1) <- isIntConversion conv_inner,
    Just (_,   rep3,signed2) <- isIntConversion conv_outer
  = case () of
        -- widen then narrow to the same size is a nop
      _ | rep1 < rep2 && rep1 == rep3 -> Just x
        -- Widen then narrow to different size: collapse to single conversion
        -- but remember to use the signedness from the widening, just in case
        -- the final conversion is a widen.
        | rep1 < rep2 && rep2 > rep3 ->
            Just $! cmmMachOpFold platform (intconv signed1 rep1 rep3) [x]
        -- Nested widenings: collapse if the signedness is the same
        | rep1 < rep2 && rep2 < rep3 && signed1 == signed2 ->
            Just $! cmmMachOpFold platform (intconv signed1 rep1 rep3) [x]
        -- Nested narrowings: collapse
        | rep1 > rep2 && rep2 > rep3 ->
            Just $! cmmMachOpFold platform (MO_UU_Conv rep1 rep3) [x]
        | otherwise ->
            Nothing
  where
        isIntConversion (MO_UU_Conv rep1 rep2)
          = Just (rep1,rep2,False)
        isIntConversion (MO_SS_Conv rep1 rep2)
          = Just (rep1,rep2,True)
        isIntConversion _ = Nothing

        intconv True  = MO_SS_Conv
        intconv False = MO_UU_Conv

cmmMachOpFoldM platform mop [CmmLit (CmmInt x xrep), CmmLit (CmmInt y _)]
  = case mop of
        -- for comparisons: don't forget to narrow the arguments before
        -- comparing, since they might be out of range.
        MO_Eq _   -> Just $! CmmLit (CmmInt (if x_u == y_u then 1 else 0) (wordWidth platform))
        MO_Ne _   -> Just $! CmmLit (CmmInt (if x_u /= y_u then 1 else 0) (wordWidth platform))

        MO_U_Gt _ -> Just $! CmmLit (CmmInt (if x_u >  y_u then 1 else 0) (wordWidth platform))
        MO_U_Ge _ -> Just $! CmmLit (CmmInt (if x_u >= y_u then 1 else 0) (wordWidth platform))
        MO_U_Lt _ -> Just $! CmmLit (CmmInt (if x_u <  y_u then 1 else 0) (wordWidth platform))
        MO_U_Le _ -> Just $! CmmLit (CmmInt (if x_u <= y_u then 1 else 0) (wordWidth platform))

        MO_S_Gt _ -> Just $! CmmLit (CmmInt (if x_s >  y_s then 1 else 0) (wordWidth platform))
        MO_S_Ge _ -> Just $! CmmLit (CmmInt (if x_s >= y_s then 1 else 0) (wordWidth platform))
        MO_S_Lt _ -> Just $! CmmLit (CmmInt (if x_s <  y_s then 1 else 0) (wordWidth platform))
        MO_S_Le _ -> Just $! CmmLit (CmmInt (if x_s <= y_s then 1 else 0) (wordWidth platform))

        MO_Add r -> Just $! CmmLit (CmmInt (narrowU r $ x + y) r)
        MO_Sub r -> Just $! CmmLit (CmmInt (narrowS r $ x - y) r)
        MO_Mul r -> Just $! CmmLit (CmmInt (narrowU r $ x * y) r)
        MO_U_Quot r | y /= 0 -> Just $! CmmLit (CmmInt (x_u `quot` y_u) r)
        MO_U_Rem  r | y /= 0 -> Just $! CmmLit (CmmInt (x_u `rem`  y_u) r)
        MO_S_Quot r | y /= 0 -> Just $! CmmLit (CmmInt (x_s `quot` y_s) r)
        MO_S_Rem  r | y /= 0 -> Just $! CmmLit (CmmInt (x_s `rem`  y_s) r)

        MO_And   r -> Just $! CmmLit (CmmInt (x .&. y) r)
        MO_Or    r -> Just $! CmmLit (CmmInt (x .|. y) r)
        MO_Xor   r -> Just $! CmmLit (CmmInt (x `xor` y) r)

        MO_Shl   r -> Just $! CmmLit (CmmInt (narrowU r $ x   `shiftL` fromIntegral y) r)
        MO_U_Shr r -> Just $! CmmLit (CmmInt (x_u `shiftR` fromIntegral y) r)
        MO_S_Shr r -> Just $! CmmLit (CmmInt (x_s `shiftR` fromIntegral y) r)

        _          -> Nothing

   where
        x_u = narrowU xrep x
        y_u = narrowU xrep y
        x_s = narrowS xrep x
        y_s = narrowS xrep y


-- When possible, shift the constants to the right-hand side, so that we
-- can match for strength reductions.  Note that the code generator will
-- also assume that constants have been shifted to the right when
-- possible.

cmmMachOpFoldM platform op [x@(CmmLit _), y]
   | not (isLit y) && isCommutableMachOp op
   = Just $! (cmmMachOpFold platform op [y, x])

-- See Note [Literals last].
cmmMachOpFoldM platform op [x, y]
  | isAssociativeMachOp op
  , Just e <- case (splitLit op x, splitLit op y) of
      (Just (a, k), _)
        -- (a + k) + l  ==>  a + (k + l)
        | isLit y, k'@CmmLit{} <- fold k y -> Just (fold a k')
        -- (a + k) + y  ==>  (a + y) + k
        | not (isLit y) -> Just (fold (fold a y) k)
      -- x + (b + k)  ==>  (x + b) + k
      (_, Just (b, k)) -> Just (fold (fold x b) k)
      _ -> Nothing
  = Just $! e
  where fold e1 e2 = cmmMachOpFold platform op [e1, e2]

-- x - l  ==>  x + (-l)
cmmMachOpFoldM platform (MO_Sub w) [x, CmmLit (CmmInt i _)]
  = Just $! cmmMachOpFold platform (MO_Add w) [x, CmmLit (CmmInt (negate i) w)]

-- An integer goes into the offset of a register or a label. We don't do this if
-- rep is greater than the host word size because we use an Int to store the
-- offset. See #24893 and #24700. This should be fixed to ensure that
-- optimizations don't depend on the compiler host platform.
cmmMachOpFoldM platform (MO_Add rep) [x, CmmLit (CmmInt i _)]
  | validOffsetRep rep
  = Just $! cmmOffset platform x (fromInteger (narrowS rep i))
cmmMachOpFoldM platform op@MO_Add{} [i@(CmmLit CmmInt{}), lbl@CmmLit{}]
  = cmmMachOpFoldM platform op [lbl, i]

-- Comparison of a widened operand with a literal or an operand widened alike:
-- perform the comparison at the smaller width, as long as the literal is within
-- range.  A widening keeps the unsigned order, and a sign extension the signed
-- one too.

-- We can't do the reverse trick, when the operand is narrowed:
-- narrowing throws away bits from the operand, there's no way to do
-- the same comparison at the larger size.

cmmMachOpFoldM platform cmp [CmmMachOp conv [x], y]
  |     -- if the operand is widened:
    Just (rep, signed, narrow_fn) <- maybe_conversion conv,
        -- and this is a comparison operation:
    Just narrow_cmp <- maybe_comparison cmp rep signed,
        -- and the other operand is widened alike, or fits in the smaller size:
    Just y' <- case y of
      CmmMachOp conv' [z] | conv' == conv        -> Just z
      CmmLit (CmmInt i _) | i == narrow_fn rep i -> Just (CmmLit (CmmInt i rep))
      _                                          -> Nothing,
        -- and the target compares sub-word registers. RISC-V and LoongArch
        -- compare whole ones, which costs an extension of each operand. RISC-V
        -- leaves it out in places (#28133)
    platformArch platform `notElem` [ArchRISCV64, ArchLoongArch64]
        -- then we can do the comparison at the smaller size
  = Just $! (cmmMachOpFold platform narrow_cmp [x, y'])
 where
    maybe_conversion (MO_UU_Conv from to)
        | to > from
        = Just (from, False, narrowU)
    maybe_conversion (MO_SS_Conv from to)
        | to > from
        = Just (from, True, narrowS)

        -- don't attempt to apply this optimisation when the source
        -- is a float; see #1916
    maybe_conversion _ = Nothing

        -- careful (#2080): if the original comparison was signed, but
        -- we were doing an unsigned widen, then we must do an
        -- unsigned comparison at the smaller size.
    maybe_comparison (MO_U_Gt _) rep _     = Just (MO_U_Gt rep)
    maybe_comparison (MO_U_Ge _) rep _     = Just (MO_U_Ge rep)
    maybe_comparison (MO_U_Lt _) rep _     = Just (MO_U_Lt rep)
    maybe_comparison (MO_U_Le _) rep _     = Just (MO_U_Le rep)
    maybe_comparison (MO_Eq   _) rep _     = Just (MO_Eq   rep)
    maybe_comparison (MO_Ne   _) rep _     = Just (MO_Ne   rep)
    maybe_comparison (MO_S_Gt _) rep True  = Just (MO_S_Gt rep)
    maybe_comparison (MO_S_Ge _) rep True  = Just (MO_S_Ge rep)
    maybe_comparison (MO_S_Lt _) rep True  = Just (MO_S_Lt rep)
    maybe_comparison (MO_S_Le _) rep True  = Just (MO_S_Le rep)
    maybe_comparison (MO_S_Gt _) rep False = Just (MO_U_Gt rep)
    maybe_comparison (MO_S_Ge _) rep False = Just (MO_U_Ge rep)
    maybe_comparison (MO_S_Lt _) rep False = Just (MO_U_Lt rep)
    maybe_comparison (MO_S_Le _) rep False = Just (MO_U_Le rep)
    maybe_comparison _ _ _ = Nothing

-- We can often do something with constants of 0 and 1 ...
-- See Note [Comparison operators]

cmmMachOpFoldM platform mop [x, y@(CmmLit (CmmInt 0 _))]
  = case mop of
        -- Arithmetic
        MO_Add   _ -> Just x   -- x + 0 = x
        MO_Mul   _ -> Just y   -- x * 0 = 0

        -- Logical operations
        MO_And   _ -> Just y   -- x &     0 = 0
        MO_Or    _ -> Just x   -- x |     0 = x
        MO_Xor   _ -> Just x   -- x `xor` 0 = x

        -- Shifts
        MO_Shl   _ -> Just x   -- x << 0 = x
        MO_S_Shr _ -> Just x   -- ditto shift-right
        MO_U_Shr _ -> Just x

        -- Comparisons; these ones are trickier
        -- See Note [Comparison operators]
        MO_Ne    _ | isComparisonExpr x -> Just x                -- (x > y) != 0  =  x > y
        MO_Eq    _ | Just x' <- maybeInvertCmmExpr x -> Just x'  -- (x > y) == 0  =  x <= y
        MO_U_Gt  _ | isComparisonExpr x -> Just x                -- (x > y) > 0   =  x > y
        MO_S_Gt  _ | isComparisonExpr x -> Just x                -- ditto
        MO_U_Lt  _ | isComparisonExpr x -> Just zero             -- (x > y) < 0  =  0
        MO_S_Lt  _ | isComparisonExpr x -> Just zero
        MO_U_Ge  _ | isComparisonExpr x -> Just one              -- (x > y) >= 0  =  1
        MO_S_Ge  _ | isComparisonExpr x -> Just one

        MO_U_Le  _ | Just x' <- maybeInvertCmmExpr x -> Just x'  -- (x > y) <= 0  =  x <= y
        MO_S_Le  _ | Just x' <- maybeInvertCmmExpr x -> Just x'
        _ -> Nothing
  where
    zero = CmmLit (CmmInt 0 (wordWidth platform))
    one  = CmmLit (CmmInt 1 (wordWidth platform))

cmmMachOpFoldM platform mop [x, (CmmLit (CmmInt 1 rep))]
  = case mop of
        -- Arithmetic: x*1 = x, etc
        MO_Mul    _ -> Just x
        MO_S_Quot _ -> Just x
        MO_U_Quot _ -> Just x
        MO_S_Rem  _ -> Just $! CmmLit (CmmInt 0 rep)
        MO_U_Rem  _ -> Just $! CmmLit (CmmInt 0 rep)

        -- Comparisons; trickier
        -- See Note [Comparison operators]
        MO_Ne    _ | Just x' <- maybeInvertCmmExpr x -> Just x'  -- (x>y) != 1  =  x<=y
        MO_Eq    _ | isComparisonExpr x -> Just x                -- (x>y) == 1  =  x>y
        MO_U_Lt  _ | Just x' <- maybeInvertCmmExpr x -> Just x'  -- (x>y) < 1   =  x<=y
        MO_S_Lt  _ | Just x' <- maybeInvertCmmExpr x -> Just x'  -- ditto
        MO_U_Gt  _ | isComparisonExpr x -> Just zero             -- (x>y) > 1   = 0
        MO_S_Gt  _ | isComparisonExpr x -> Just zero
        MO_U_Le  _ | isComparisonExpr x -> Just one              -- (x>y) <= 1  = 1
        MO_S_Le  _ | isComparisonExpr x -> Just one
        MO_U_Ge  _ | isComparisonExpr x -> Just x                -- (x>y) >= 1  = x>y
        MO_S_Ge  _ | isComparisonExpr x -> Just x
        _ -> Nothing
  where
    zero = CmmLit (CmmInt 0 (wordWidth platform))
    one  = CmmLit (CmmInt 1 (wordWidth platform))

-- Now look for multiplication/division by powers of 2 (integers).
--
-- Naively this is as simple a matter as left/right bit shifts,
-- but the Cmm representation if integral values quickly complicated the matter.
--
-- We must carefully narrow the value to be within the range of values for the
-- type's logical bit-width. However, Cmm only represents values as *signed*
-- integers internally yet the logical type may be unsigned. If we are dealing
-- with a negative integer type at width @_w@, the only negative number that
-- wraps around to be a positive power of 2 after calling narrowU is -2^(_w - 1)
-- which wraps round to 2^(_w - 1), and multiplying by -2^(_w - 1) is indeed
-- the same as a left shift by (w - 1), so this is OK.
--
-- ToDo: See #25664 (comment 605821) describing a change to the Cmm literal representation.
-- When/If this is completed, this code must be refactored to account for the explicit width sizes.
cmmMachOpFoldM platform mop [x, (CmmLit (CmmInt n _w))]
  = case mop of
        MO_Mul rep
           | Just p <- exactLog2 (narrowU rep n) ->
                 Just $! (cmmMachOpFold platform (MO_Shl rep) [x, CmmLit (CmmInt p $ wordWidth platform)])
        MO_U_Quot rep
           | Just p <- exactLog2 (narrowU rep n) ->
                 Just $! (cmmMachOpFold platform (MO_U_Shr rep) [x, CmmLit (CmmInt p $ wordWidth platform)])
        MO_U_Rem rep
           | Just _ <- exactLog2 (narrowU rep n)  ->
                 Just $! (cmmMachOpFold platform (MO_And rep) [x, CmmLit (CmmInt (n - 1) rep)])
        MO_S_Quot rep
           | Just p <- exactLog2 (narrowS rep n),
             CmmReg _ <- x ->   -- We duplicate x in signedQuotRemHelper, hence require
                                -- it is a reg.  FIXME: remove this restriction.
                Just $! (cmmMachOpFold platform (MO_S_Shr rep)
                  [signedQuotRemHelper rep p, CmmLit (CmmInt p $ wordWidth platform)])
        MO_S_Rem rep
           | Just p <- exactLog2 (narrowS rep n),
             CmmReg _ <- x ->   -- We duplicate x in signedQuotRemHelper, hence require
                                -- it is a reg.  FIXME: remove this restriction.
                -- We replace (x `rem` 2^p) by (x - (x `quot` 2^p) * 2^p).
                -- Moreover, we fuse MO_S_Shr (last operation of MO_S_Quot)
                -- and MO_S_Shl (multiplication by 2^p) into a single MO_And operation.
                Just $! (cmmMachOpFold platform (MO_Sub rep)
                    [x, cmmMachOpFold platform (MO_And rep)
                      [signedQuotRemHelper rep p, CmmLit (CmmInt (- n) rep)]])
        _ -> Nothing
  where
    -- In contrast with unsigned integers, for signed ones
    -- shift right is not the same as quot, because it rounds
    -- to minus infinity, whereas quot rounds toward zero.
    -- To fix this up, we add one less than the divisor to the
    -- dividend if it is a negative number.
    --
    -- to avoid a test/jump, we use the following sequence:
    --      x1 = x >> word_size-1  (all 1s if -ve, all 0s if +ve)
    --      x2 = y & (divisor-1)
    --      result = x + x2
    -- this could be done a bit more simply using conditional moves,
    -- but we're processor independent here.
    --
    -- we optimise the divide by 2 case slightly, generating
    --      x1 = x >> word_size-1  (unsigned)
    --      return = x + x1
    signedQuotRemHelper :: Width -> Integer -> CmmExpr
    signedQuotRemHelper rep p = CmmMachOp (MO_Add rep) [x, x2]
      where
        bits = fromIntegral (widthInBits rep) - 1
        shr = if p == 1 then MO_U_Shr rep else MO_S_Shr rep
        x1 = CmmMachOp shr [x, CmmLit (CmmInt bits $ wordWidth platform)]
        x2 = if p == 1 then x1 else
             CmmMachOp (MO_And rep) [x1, CmmLit (CmmInt (n-1) rep)]

-- Many vector MachOps are simply element-wise scalar MachOps. For these, we reduce
-- to the scalar case using 'vectorMachOpScalarMachOp_maybe' and 'vectorElements_maybe'.

-- Unary vector MachOps.
cmmMachOpFoldM plat op [v]
  | Just scalar_op <- vectorMachOpToScalarMachOp_maybe op
  = do es <- vectorElements_maybe plat v
       ls <- mapM (foldToLit plat scalar_op) es
       Just $! CmmLit $ CmmVec ls

  where foldToLit plat mop (Just a) = do
          CmmLit l <- cmmMachOpFoldM plat mop [a]
          return l
        foldToLit _ _ _ = Nothing

-- Binary vector MachOps.
cmmMachOpFoldM plat op [v1, v2]
  | Just scalar_op <- vectorMachOpToScalarMachOp_maybe op
  = do
      es1 <- vectorElements_maybe plat v1
      es2 <- vectorElements_maybe plat v2
      ls <- zipWithM (foldToLit plat scalar_op) es1 es2
      Just $! CmmLit $ CmmVec ls
  -- MIN/MAX don't have scalar equivalents, so handle them manually.
  | MO_VS_Max _ w <- op = do
      es1 <- vectorElements_maybe plat v1
      es2 <- vectorElements_maybe plat v2
      ls <- zipWithM (foldOp (narrowS w) max) es1 es2
      Just $! CmmLit $ CmmVec ls
  | MO_VU_Max _ w <- op = do
      es1 <- vectorElements_maybe plat v1
      es2 <- vectorElements_maybe plat v2
      ls <- zipWithM (foldOp (narrowU w) max) es1 es2
      Just $! CmmLit $ CmmVec ls
  | MO_VS_Min _ w <- op = do
      es1 <- vectorElements_maybe plat v1
      es2 <- vectorElements_maybe plat v2
      ls <- zipWithM (foldOp (narrowS w) min) es1 es2
      Just $! CmmLit $ CmmVec ls
  | MO_VU_Min _ w <- op = do
      es1 <- vectorElements_maybe plat v1
      es2 <- vectorElements_maybe plat v2
      ls <- zipWithM (foldOp (narrowU w) min) es1 es2
      Just $! CmmLit $ CmmVec ls

  where
    foldToLit plat mop (Just a1) (Just a2) = do
      CmmLit l <- cmmMachOpFoldM plat mop [a1, a2]
      return l
    foldToLit _ _ _ _  = Nothing

    foldOp do_narrow op
      (Just (CmmLit (CmmInt x rep)))
      (Just (CmmLit (CmmInt y _)))
        = Just $! CmmInt (do_narrow x `op` do_narrow y) rep
    foldOp _ _ _ _ = Nothing


-- ToDo (#7116): optimise floating-point multiplication, e.g. x*2.0 -> x+x
-- Unfortunately this needs a unique supply because x might not be a
-- register.  See #2253 (program 6) for an example.


-- Anything else is just too hard.

cmmMachOpFoldM _ _ _ = Nothing

{- Note [Literals last]
~~~~~~~~~~~~~~~~~~~~~~~
The literals of a sum are gathered into one, which is added last: all of
(a + 1) + b, a + (b + 1) and (a + 2) + (b - 1) become (a + b) + 1, and an
array's element after i, p + ((i + 1) << 3), becomes (p + (i << 3)) + 8. So are
those of a product, where a power of two has not become a shift, and of a chain
of one bitwise operation. x86's getAmode makes one address of each such sum.

The operands of a subtraction stay where they are, but for a literal, which is
added instead. As a + (1 - b), (a + 1) - b would have a literal on the left
of a subtraction, where x86 cannot encode it as an immediate.

Each rule is an identity of the integers modulo 2^w, the arithmetic of width w.
It looks no deeper than the top of its operands, or below their shifts, since
they are in this form already.
Two literals that make no literal together both stay: two labels, or a label
and an integer too large for its offset (cmmOffset).
-}

-- | (a, k) for a + k with a literal k, + being the given operation.
splitLit :: MachOp -> CmmExpr -> Maybe (CmmExpr, CmmExpr)
-- PicBaseReg stays with its label: %rip, as x86-64 has it, takes no other term
splitLit _ (CmmMachOp _ [CmmReg (CmmGlobal (GlobalRegUse PicBaseReg _)), _])
  = Nothing
splitLit op (CmmMachOp op' [a, k@CmmLit{}])
  | op' == op = Just (a, k)
splitLit MO_Add{} (CmmRegOff r i)
  = Just (CmmReg r, CmmLit (CmmInt (toInteger i) (cmmRegWidth r)))
-- (a + k) << n  ==>  (a << n) + (k << n)
splitLit op@MO_Add{} (CmmMachOp shl@(MO_Shl w) [x, n@(CmmLit (CmmInt i _))])
  | Just (a, CmmLit (CmmInt k _)) <- splitLit op x
  = Just ( CmmMachOp shl [a, n]
         , CmmLit (CmmInt (narrowS w (k `shift` fromInteger i)) w) )
splitLit _ _ = Nothing

-- | Check that a literal width is compatible with the host word size used to
-- store offsets. This should be fixed properly (using larger types to store
-- literal offsets). See #24893
validOffsetRep :: Width -> Bool
validOffsetRep rep = widthInBits rep <= finiteBitSize (undefined :: Int)


-- Is this a vector 'MachOp' that is an element-wise lift of
-- a scalar 'MachOp'? If so, returns the corresponding scalar 'MachOp'.
vectorMachOpToScalarMachOp_maybe :: MachOp -> Maybe MachOp
vectorMachOpToScalarMachOp_maybe m = case m of
  MO_VS_Neg _ w -> Just $ MO_S_Neg w
  MO_VF_Neg _ w -> Just $ MO_F_Neg w
  MO_V_Add  _ w -> Just $ MO_Add w
  MO_V_Sub  _ w -> Just $ MO_Sub w
  MO_V_Mul  _ w -> Just $ MO_Mul w
  MO_VF_Add _ w -> Just $ MO_F_Add w
  MO_VF_Sub _ w -> Just $ MO_F_Sub w
  MO_VF_Mul _ w -> Just $ MO_F_Mul w
  MO_VF_Min _ w -> Just $ MO_F_Min w
  MO_VF_Max _ w -> Just $ MO_F_Max w
  MO_V_And  _ w -> Just $ MO_And w
  MO_V_Or   _ w -> Just $ MO_Or w
  MO_V_Xor  _ w -> Just $ MO_Xor w
  _ -> Nothing


-- | Helper function that tells us what we know about the elements of a vector.
--
-- Returns 'Nothing' for non-vectors, and @[Nothing, Nothing, ...]@ for vectors
-- with unknown elements.
vectorElements_maybe :: Platform -> CmmExpr -> Maybe [Maybe CmmExpr]
vectorElements_maybe _plat (CmmLit (CmmVec es)) = Just $! map (Just . CmmLit) es

vectorElements_maybe _plat (CmmMachOp (MO_V_Broadcast l _) args)
  | [CmmLit v] <- args = Just $! replicate l (Just $! CmmLit v)
vectorElements_maybe _plat (CmmMachOp (MO_VF_Broadcast l _) args)
  | [CmmLit v] <- args = Just $! replicate l (Just $! CmmLit v)

vectorElements_maybe plat (CmmMachOp (MO_V_Insert _ _) args)
  | [v, e, (CmmLit (CmmInt i _w))] <- args
  , Just es <- vectorElements_maybe plat v
      = Just $! (replaceAt (fromInteger i) (Just $! e) es)

vectorElements_maybe plat (CmmMachOp (MO_VF_Insert _ _) args)
  | [v, e, (CmmLit (CmmInt i _w))] <- args
  , Just es <- vectorElements_maybe plat v
    = Just $! (replaceAt (fromInteger i) (Just $! e) es)

vectorElements_maybe plat (CmmMachOp mop _)
  | isVecType result_type = Just $! replicate (vecLength result_type) Nothing
  where result_type = machOpResultType plat mop []

vectorElements_maybe _plat (CmmReg reg)
  | isVecType reg_type = Just $! replicate (vecLength reg_type) Nothing
  where reg_type = cmmRegType reg

vectorElements_maybe _ _ = Nothing


{- Note [Comparison operators]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
If we have
   CmmCondBranch ((x>#y) == 1) t f
we really want to convert to
   CmmCondBranch (x>#y) t f

That's what the constant-folding operations on comparison operators do above.
-}
