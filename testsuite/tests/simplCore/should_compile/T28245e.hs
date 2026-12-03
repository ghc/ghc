-- Core Lint used to reject this, after the final run of demand analysis:
--    Bottoming function j has arity 2 but demand signature <1S>b
--
-- `app` evaluates its argument `f`, but calls it only on some paths, so the
-- join point `j` is analysed in the context C(M,L).  `h2` calls its argument
-- exactly once, so demand analysis sees that (j xs) diverges, and gives `j` a
-- bottoming signature of depth 1.  But arity analysis does not see the
-- divergence of an argument of a strict function; and for a recursive join
-- point it uses the call cards of j's demand, C(S,C(M,L)), whose
-- at-most-once card used to give `j` arity 2.  Now `findRhsArity` never
-- gives `j` an arity greater than the depth of its bottoming signature.
-- See (IDA1) in Note [idArity varies independently of dmdTypeDepth]
-- in GHC.Core.Opt.Arity.
--
-- We need -fno-full-laziness, else `j` floats to top level, and is
-- not a join point at all.

module T28245e where

app :: Int -> (Int -> Int) -> Int
app x f = if x > 0 then f `seq` (if x > 5 then f x else 0) else 0
{-# NOINLINE app #-}

h2 :: (Int -> r) -> r
h2 k = k 3
{-# NOINLINE h2 #-}

foo :: [Int] -> Int -> Int
foo xs y = app y (let j :: [Int] -> Int -> Int
                      j []     = h2 (\z -> error (show (z + y)))
                      j (_:ys) = j ys
                      {-# NOINLINE j #-}
                  in j xs)
