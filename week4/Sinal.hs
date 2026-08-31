module Sinal where

ehNegativo :: Float -> Bool
ehNegativo x
  | x < 0 = True
  | otherwise = False

ehPositivo :: Float -> Bool
ehPositivo x
  | x > 0 = True
  | otherwise = False

ehZero :: Float -> Bool
ehZero x
  | x == 0 = True
  | otherwise = False

filtra :: [Float] -> (Float -> Bool) -> [Float]
filtra lista f = [x | x <- lista, f x == True]

filtraRec :: [Float] -> (Float -> Bool) -> [Float]
filtraRec [] _ = []
filtraRec (h:t) f = if f h 
  then h : filtraRec t f
  else filtraRec t f