module Tratamento where

addSr :: String -> String
addSr nome = "Sr " ++ nome

addSra :: String -> String
addSra nome = "Sra " ++ nome

addSrta :: String -> String
addSrta nome = "Srta " ++ nome
    
addTratamento :: [String] -> (String -> String) -> [String]
addTratamento [] _ = []
addTratamento (h:t) f = (f h) : addTratamento t f
