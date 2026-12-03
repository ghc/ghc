-- This makes a join point that is demand-analysed in a call context
-- See (DAJ2) in Note [Demand analysis for join points]

module T28245 where
import Control.Exception

data T = A Int | B Int Int

eqT :: T -> Int -> Bool
eqT (A a)   x = a == x
eqT (B a b) x = a == x && b == x

g :: (Int -> IO ()) -> T -> Int -> IO ()
g exit t x = catch (if eqT t x then exit 0 else print x)
                   (\e -> putStrLn (displayException (e :: SomeException)))
