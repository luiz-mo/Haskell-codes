module Lista where

numPares :: [Int]
numPares = [x*2 | x <- [0..10]]

numParesl :: [Int] -> [Int]
numParesl lista = [x * 2 | x <- lista]

quadImpares :: [Int] -> [Int]
quadImpares lista = [x * x | x <- lista, mod x 2 == 1]

type Nome = String
type Media = Int
type Aluno = (Nome, Media)
type Turma = [Aluno]

aprovados :: Turma -> Int -> [Nome]

aprovados turma nota = [nome | (nome,media) <- turma, media >= nota]

cubo :: Int -> Int
cubo x = x * x * x
 
aoCubo :: [Int] -> [Int]
aoCubo [] = []
aoCubo (h:t) = cubo h : aoCubo t

somaLista :: [Int] -> Int
somaLista [] = 0
somaLista (h:t) = somaLista t + h

removePar :: [Int] -> [Int]
removePar [] = []
removePar (h:t)
  | mod h 2 == 1 = h : removePar t
  | otherwise = removePar t

inverteLista :: [Float] -> [Float]
inverteLista [] = []
inverteLista (h:t) = inverteLista t ++ [h]

startA :: [Nome] -> [Nome]
startA [] = []
startA (h:t)
  | head(h) == 'a' = h : startA t
  | otherwise = startA t
