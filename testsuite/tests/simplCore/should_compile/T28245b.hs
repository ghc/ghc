-- Core Lint used to reject this (#28245):
--    Bottoming function $wj has arity 2 but demand signature <S>b
--
-- The join point `j` has join arity 1, but (because `app` calls its argument
-- once) a bottoming demand signature with two demands; see (DAJ2) in
-- Note [Demand analysis for join points] in GHC.Core.Opt.DmdAnal.
-- Worker/wrapper splits `j` on its one argument.  The worker `$wj` must get
-- both demands, not just one: ($wj x#) returns a lambda and does not diverge.
-- See `extra_dmds` in `splitFun` in GHC.Core.Opt.WorkWrap.

module T28245b where

{-# NOINLINE app #-}
app :: Int -> (Int -> (Int,Int)) -> (Int,Int)
app x f = if x>0 then f x else (0,0)

foo :: String -> Bool -> Bool -> Int -> (Int,Int)
foo s b b2 y = app y (let {-# NOINLINE j #-}
                          j :: Int -> Int -> (Int,Int)
                          j x = \z -> if z > x then error s else error ('b':s)
                      in case b of
                         True  -> j y
                         False -> case b2 of
                                    True  -> \x -> (x-1, x+1)
                                    False -> j (y+1))
