module Week4 where

retPrim :: (String, String, Char) -> String
retSeg :: (String, String, Char) -> String
retTer :: (String, String, Char) -> Char

retPrim (prim, _, _) = prim
retSeg (_, seg, _) = seg
retTer (_, _, ter) = ter

base :: Int -> (String, String, Char)
base x
  |x == 1 = ("joao", "mestre", 'm')
  |x == 2 = ("jonas", "doutor", 'm')
  |x == 3 = ("joice", "mestre", 'f')
  |x == 4 = ("janete", "doutor", 'f')
  |x == 5 = ("jocileide", "doutor", 'f')
  |otherwise = ("ninguem", "x", 'x')

contMestre :: Int -> Int
contMestre 0 = 0
contMestre n = if retSeg (base n) == "mestre"
  then 1 + contMestre (n-1)
  else contMestre (n-1)

contDoc :: Int -> Int
contDoc 0 = 0
contDoc n = if retSeg (base n) == "doutor"
  then 1 + contDoc (n-1)
  else contDoc (n-1)

contMD :: String -> Int -> Int
contMD _ 0 = 0
contMD titulo n = if retSeg (base n) == titulo
  then 1 + contMD titulo (n-1)
  else contMD titulo (n-1)

cont :: String -> Char -> Int -> Int
cont _ _ 0 = 0
cont titulo genero n = if (retSeg (base n) == titulo && retTer (base n) == genero)
  then 1 + cont titulo genero (n-1)
  else cont titulo genero (n-1)

type Pesquisador = (String, String, Char)
type Grupo = [Pesquisador]

base2 :: Int -> Pesquisador
base2 x
  |x == 1 = ("joao", "mestre", 'm')
  |x == 2 = ("jonas", "doutor", 'm')
  |x == 3 = ("joice", "mestre", 'f')
  |x == 4 = ("janete", "doutor", 'f')
  |x == 5 = ("jocileide", "doutor", 'f')
  |otherwise = ("ninguem", "", 'x')

formaGrupo :: Int -> Grupo
formaGrupo 0 = []
formaGrupo n = base2 n : formaGrupo (n-1)

formaDocs :: Grupo -> [String]
formaDocs lista = [nome | (nome, titulo, genero) <- lista, retSeg (nome, titulo, genero) == "doutor"]

