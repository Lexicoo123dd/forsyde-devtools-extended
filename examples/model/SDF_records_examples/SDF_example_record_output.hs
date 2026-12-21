module SDF_example_record_output where

import ForSyDe.Shallow

-- Test Struct
data Test = Test { 
    valX :: Int, 
    valY :: Int
}

-- Netlist
system :: Signal Int -> Signal Test
system s_in = s_out
    where
        s_out = a_a s_in

-- Process specification
a_a :: Signal Int -> Signal Test
a_a s_in = actor11SDF 1 1 f_1 s_in

-- Function definition
f_1 :: [Int] -> [Test]
f_1 [x] = [Test {valX = x, valY = 0}]
