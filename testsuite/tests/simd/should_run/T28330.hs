-- With -ticky, the calls to unknown functions in T28330_A use the ticky
-- counters SLOW_CALL_fast_v32_ctr and SLOW_CALL_fast_v64_ctr. The RTS must
-- define them, else the program does not link (#28330). The vector code does
-- not run, thus any x86-64 CPU can run the test.
module Main (main) where

import T28330_A

-- OPAQUE, so that the program keeps its references to app4 and app8 with all
-- the back ends, and links their code
{-# OPAQUE keep #-}
keep :: a -> IO ()
keep x = x `seq` pure ()

main :: IO ()
main = keep app4 >> keep app8 >> putStrLn "linked"
