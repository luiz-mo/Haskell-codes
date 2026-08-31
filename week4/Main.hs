module Main where
import Tratamento
main :: IO ()
main = do
    let lista = ["Amanda", "Rachel", "Elisangela"]
    print (addTratamento lista addSra)