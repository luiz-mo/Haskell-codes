module Ex1 where
pode_beber :: Int->String
pode_beberG :: Int->String

pode_beber a = if a >= 18
  then "sim"
  else "nao"

pode_beberG a 
  | a >= 18 = "sim"
  | otherwise = "nao"

sinal :: Float->String
sinalG :: Float->String

sinal a = if a > 0
  then "positivo"
  else if a < 0
  then "negativo"
  else "zero"

sinalG a
  | a > 0 = "positivo"
  | a < 0 = "negativo"
  | otherwise = "zero"

ehBissexto :: Int->Bool
ehBissextoW :: Int->Bool
ehBissextoG :: Int->Bool


ehBissexto a = if (mod a 4 == 0) && (mod a 100 /= 0)|| (mod a 400 == 0)
  then True
  else False

ehBissextoW a = if cond1 || cond2
  then True
  else False
  where
    cond1 = (mod a 4 == 0) && (mod a 100 /= 0)
    cond2 = (mod a 400 == 0)

ehBissextoG a 
  | cond1 = True
  | cond2 = True
  | otherwise = False
  where
    cond1 = (mod a 4 == 0) && (mod a 100 /= 0)
    cond2 = (mod a 400 == 0)