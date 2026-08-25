module PrimeiroProg where

num 1 = 5.0
num 2 = 10.0
num 3 = 15.0
num 4 = 20.0
num 5 = 25.0

soma :: Int->Float
soma 0 = 0
soma n = soma(n-1) + num n

media :: Int->Float
media n = (soma n) / (fromIntegral n) 