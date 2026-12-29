module ArityLetDepth (top) where

-- A test for quadratic behaviour in arity analysis (#28383).
--
-- After inlining, `top` has 256 local functions, each nested in the
-- right-hand side of the one before:
--    top = \a. let g b = let a1 = a+b in
--                        let g1 b1 = let a2 = a1+b1 in
--                                    let g2 b2 = ...
--                                    in if a2 > 0 then g2 (a2+1) else 1 + g2 a2
--                        in if a1 > 0 then g1 (a1+1) else 1 + g1 a1
--              in if a > 0 then g (a+1) else 1 + g a
--
-- * `g1` cannot float out of `g`, because it mentions `a1`.
-- * `g1` is not a join point, because of the non-tail call (1 + g1 a1).
-- * But `g1` is also called in tail position, so arity analysis of the
--   right-hand side of `g` wants the ArityType of `g1`.
--
-- If arity analysis for each binding looked all the way into the bindings
-- nested inside it, it would be quadratic in the depth of nesting; and it
-- used to do so.  See (ATNR2) in Note [arityType for non-recursive
-- let-bindings] in GHC.Core.Opt.Arity.

wrap :: (Int -> Int) -> Int -> Int
wrap k a = let g :: Int -> Int
               g b = k (a + b)
               {-# NOINLINE g #-}
           in if a > 0 then g (a + 1) else 1 + g a
{-# INLINE wrap #-}

w2, w4, w8, w16, w32, w64, w128, w256 :: (Int -> Int) -> Int -> Int
w2   k = wrap (wrap k)
w4   k = w2   (w2 k)
w8   k = w4   (w4 k)
w16  k = w8   (w8 k)
w32  k = w16  (w16 k)
w64  k = w32  (w32 k)
w128 k = w64  (w64 k)
w256 k = w128 (w128 k)
{-# INLINE w2 #-}
{-# INLINE w4 #-}
{-# INLINE w8 #-}
{-# INLINE w16 #-}
{-# INLINE w32 #-}
{-# INLINE w64 #-}
{-# INLINE w128 #-}
{-# INLINE w256 #-}

top :: Int -> Int
top = w256 id
