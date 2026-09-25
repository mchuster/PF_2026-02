bincompl2dec :: [Bool] -> Int
bincompl2dec [] = 0 -- caso base
bincompl2dec (x:xs) 
  | x         = -(2 ^ length xs) + bin2dec xs -- se o prmieiro bit é true, colocamos sinal negativo e fazemos o 2 elevado pelo tamanho, e depois chamamos a recursao com o da q1
  | otherwise = bin2dec xs -- apenas chama a recursao com q1

