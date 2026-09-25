bin2dec :: [Bool] -> Int
bin2dec [] = 0 -- caso de ser vazio
bin2dec (x:xs) -- separa a lista(xs) do primeiro elemento(x)
  | x         = 2 ^ length xs + bin2dec xs -- se x é true faz o 2 elevado pelo tamanho, pois é o peso da quela posicao, e chamando a recursao com xs
  | otherwise = bin2dec xs -- se for falso, so chama a recursao com xs