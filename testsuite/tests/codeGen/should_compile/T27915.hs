module T27915 (h) where

-- On x86-64 a conversion of a Word to a Double splits its block. With two in one
-- block the graph of the blocks was not that of the code, and the compiler
-- panicked where register allocation put a block on the way back into the loop.
h :: Word -> Word -> Double -> Double
h a b x | a == b    = x
        | otherwise = h (b + 1) a (x + (fromIntegral a + fromIntegral b))
