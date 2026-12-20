module SDF_example_record_multitype where

import ForSyDe.Shallow

-- Test Struct
data Test = Test {
    selector :: Bool, 
    valX :: Int,
    valY :: Int
}

-- Netlist
system :: Signal Test -> Signal Int
system s_in = s_out
    where
        s_out = a_a s_in

-- Process specification
a_a :: Signal Test -> Signal Int
a_a s_in = actor11SDF 1 1 inverse_struct s_in

-- Function definition
inverse_struct :: [Test] -> [Int]
inverse_struct [struct] = case selector struct of
    False -> [valY struct]
    True -> [valX struct]
