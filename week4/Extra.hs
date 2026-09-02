module Extra where

type Produto = (String, Float, Int)
type Estoque = [Produto]

filtraPreco :: Estoque -> Float -> [String]
filtraPreco [] _ = []
filtraPreco ((a, b, c):t) x
  | b < x && c > 0 = a : filtraPreco t x
  | otherwise = filtraPreco t x

type Jogador = (String, Int, Int)
type Time = [Jogador]

artilheiros :: Time -> [(String, Int)]
artilheiros [] = []
artilheiros ((a, b, c):t)
  | b >= 5 && c >= 3 = (a,b) : artilheiros t
  | otherwise = artilheiros t

type Aluno = (String, Float)
type Turma = [Aluno]


f1 :: Float -> Bool
f1 x
  | x < 5 = True
  | otherwise = False

f2 :: Float -> Bool
f2 x
  | x > 7 = True
  | otherwise = False

seleciona :: Turma -> (Float -> Bool) -> [String]
seleciona [] _ = []
seleciona ((nome, nota):t) f = if f nota
  then nome : seleciona t f
  else seleciona t f

type Filme = (String, String, Int, Float)
filtraFilmes :: [Filme] -> String -> Int -> Float -> [String]
filtraFilmes [] _ _ _ = []
filtraFilmes ((nome, gen, ano, nota):t) g a n
  | gen == g && ano >= a && nota >= n = nome:filtraFilmes t g a n
  | otherwise = filtraFilmes t g a n

type Registro = (String, Int)
type Registros = [Registro]

f x = x*2

transforma :: Registros -> (Int -> Int) -> Registros
transforma [] _ = []
transforma ((nome, valor):t) f = (nome, f valor) : transforma t f

type Venda = (String, Float, Int)
type Vendas = [Venda]

total :: Vendas -> Float
total [] = 0.0
total ((nome, valor, quant):t) = valor * fromIntegral quant + total t