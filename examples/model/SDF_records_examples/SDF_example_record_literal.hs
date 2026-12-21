module SDF_example_record_literal where

import ForSyDe.Shallow

-- Test Struct
data Test = Test { 
    valX :: Int, 
    valY :: Int
}

-- Netlist
system :: Signal Bool -> Signal Int
system s_in = s_out
    where
        s_out = a_a s_in

-- Process specification
a_a :: Signal Bool -> Signal Int
a_a s_in = actor11SDF 1 1 f_1 s_in

-- Function definition
f_1 :: [Bool] -> [Int]
f_1 [x] = let exampleTest = Test {
        valX = 10,
        valY = 20
    }
    in if x then [valX exampleTest] else [valY exampleTest]
