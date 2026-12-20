module SDF_example_record_nested where

import ForSyDe.Shallow

-- Test Struct
data TestVal = TestVal {
    valX :: Int,
    valY :: Int
}

data Test = Test {
    selector :: Bool, 
    values :: TestVal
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
    False -> [valY (values struct)]
    True -> [valX (values struct)]
