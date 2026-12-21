module SDF_example_record_io where

import ForSyDe.Shallow

-- Test Struct
data Example_Struct = Example_Struct {
    valX :: Int, 
    valY :: Int
}

-- Netlist
system :: Signal Example_Struct -> Signal Example_Struct
system s_in = s_out
    where
        s_out = a_a s_in

-- Process specification
a_a :: Signal Example_Struct -> Signal Example_Struct
a_a s_in = actor11SDF 1 1 inverse_struct s_in

-- Function definition
inverse_struct :: [Example_Struct] -> [Example_Struct]
inverse_struct [in_struct] = [Example_Struct {valX = valY in_struct, valY = valX in_struct}]
