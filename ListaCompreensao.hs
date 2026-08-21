module ListaCompreensao where

listaA :: [Int]
listaA = [x | x <- [0,3..15]]

listaB :: [[Int]]
listaB = [[x] | x <- [1..5]]