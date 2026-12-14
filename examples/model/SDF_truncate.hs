module SDF_truncate where

import ForSyDe.Shallow

system :: Signal Float -> Signal Int
system s_in = s_out
  where
    s_out = a_add s_in

a_add :: Signal Float -> Signal Int
a_add s_in = actor11SDF 1 1 f_add s_in

f_add :: [Float] -> [Int]
f_add [x] = [truncate $ x + 1.5]
