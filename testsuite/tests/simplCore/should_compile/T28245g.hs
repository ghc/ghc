{-# LANGUAGE BangPatterns #-}

-- Core Lint used to reject this, after demand analysis:
--    Bottoming function j has arity 2 but demand signature <1S>b
--
-- This is T28245e the other way round.  There, `j` got its bottoming
-- signature first, and then arity analysis wanted to give it too big an arity.
-- Here `j` gets its arity first: it is a recursive join point with join-arity
-- 1, but arity analysis gives it arity 2, because (print r) has a one-shot
-- state-token lambda, and arity analysis does not see that the call to `h2`
-- diverges.  Then demand analysis does see that, and gives `j` a bottoming
-- signature of depth 1.  Now demand analysis trims the arity of `j` to match.
-- See (DAJ3) in Note [Demand analysis for join points] in GHC.Core.Opt.DmdAnal.
--
-- We need -fno-full-laziness, else `j` floats to top level, and is
-- not a join point at all.

module T28245g where

h2 :: (Int -> r) -> r
h2 k = k 3
{-# NOINLINE h2 #-}

foo :: (IO () -> r) -> [Int] -> Int -> r
foo k xs y = k (let j :: [Int] -> IO ()
                    j []     = case h2 (\z -> error (show (z + y))) of
                                 !r -> print (r :: Int)
                    j (_:ys) = j ys
                in j xs)
