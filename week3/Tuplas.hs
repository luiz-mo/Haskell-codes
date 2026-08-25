module Tuplas where

--Faça uma função que receba um inteiro e retorne uma tupla, contendo: o dobro deste
--número na primeira coordenada, o triplo na segunda, o quádruplo na terceira e o
--quíntuplo na quarta

multiplos :: Int -> (Int, Int, Int, Int)

multiplos x = (2*x, 3*x, 4*x, 5*x) 

--Faça uma função que receba um número inteiro e retorne uma tupla contendo o
--resultado da divisão inteira desse número por dois e uma string indicando se o número
--é par ou ímpar

divPar :: Int -> (Int, String)

divPar x = (div x 2, if par x then "Par" else "Impar")
  where
    par x
      | mod x 2 == 0 = True
      | otherwise = False

--Faça uma função recursiva que receba uma lista de números inteiros (positivos e
--negativos) e retorne uma tupla contendo a soma dos números positivos e o produto

--dos números negativos.
funcao :: [Int] -> (Int, Int)
funcao [] = (0, 1)
funcao (h:t)
  | h >= 0 = (h + soma, produto)
  | otherwise = (soma, h * produto)
    where
      (soma, produto) = funcao t

--Escreva uma função que receba uma lista dos pontos turísticos de Curitiba e sua
--avaliação (0 a 10). A função deve retornar uma lista com os nomes e avaliação dos
--pontos turísticos de Curitiba que possuem nota acima de um valor de referência
--fornecido e que sejam parques ou museus. 

type Nome = String
type Nota = Int
type Tipo = String
type Ponto = (Nome, Nota, Tipo)
type Lista = [Ponto]

pontosT :: Lista -> Int -> [(Nome, Nota)]
pontosT lista x = [(nome, nota) | (nome, nota, tipo) <- lista, nota >= x && (tipo == "parque" || tipo == "museu")]
