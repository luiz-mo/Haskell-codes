module Ex2 where
fib :: Int->Int
fib 0 = 0
fib 1 = 1
fib n = fib (n-1) + fib (n-2)

conta_digitos :: Int->Int
conta_digitos n
  | n < 10 = 1
  | otherwise = conta_digitos (div n 10) + 1

soma_digitos :: Int->Int
soma_digitos n
  | n < 10 = n
  | otherwise = soma_digitos (div n 10) + (mod n 10)

