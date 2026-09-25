--questao 1
bin2dec :: [Bool] -> Int
bin2dec [] = 0 -- caso de ser vazio
bin2dec (x:xs) -- separa a lista(xs) do primeiro elemento(x)
  | x         = 2 ^ length xs + bin2dec xs -- se x é true faz o 2 elevado pelo tamanho, pois é o peso da quela posicao, e chamando a recursao com xs
  | otherwise = bin2dec xs -- se for falso, so chama a recursao com xs

-- bin2dec [True, False, True] -> 5
-- bin2dec [] (caso limite: lista vazia) -> 0


-- questao 2
dec2bin :: Int -> Int -> [Bool]
dec2bin dec bits
    | dec < 0   = error "dec2bin: o decimal deve ser nao negativo"
    | bits <= 0 = error "dec2bin: a quantidade de bits deve ser positiva"
    | bits == 1 = [odd dec] -- se tiver apenas um bit retorna o odd dec (se for par é false se for impar é true)
    | otherwise = dec2bin (dec `div` 2) (bits - 1) ++ [odd dec] -- chama a recursao dividindo por dois e diminuindo um bit, e a recursao vai formando com o ++ odd...

-- dec2bin 2 8 -> [False,False,False,False,False,False,True,False]
-- dec2bin 255 4 (caso limite: nao cabe em 4 bits, trunca) -> [True,True,True,True]


-- questao 3
bincompl2dec :: [Bool] -> Int
bincompl2dec [] = 0 -- caso base
bincompl2dec (x:xs)
  | x         = -(2 ^ length xs) + bin2dec xs -- se o primeiro bit é true, colocamos sinal negativo e fazemos o 2 elevado pelo tamanho, e depois chamamos a recursao com o da q1
  | otherwise = bin2dec xs -- apenas chama a recursao com q1

-- bincompl2dec [True,True,True,True,True,True,True,False] -> -2
-- bincompl2dec [False] (caso limite: 1 bit, valor 0) -> 0


-- questao 4
dec2bincompl :: Int -> Int -> [Bool]
dec2bincompl dec bits
    | bits <= 0 = error "dec2bincompl: a quantidade de bits deve ser positiva"
    | otherwise = dec2bin (dec `mod` (2 ^ bits)) bits -- chamamos a recursao da q2 com o dec mod 2 elevados aos bits, o mod é o resto da divisao e quando entra um negativo ela pega o divisor e diminui o numero negativo (ex: -2 mod 256 = 254)

-- dec2bincompl (-2) 8 -> [True,True,True,True,True,True,True,False]
-- dec2bincompl 0 4 (caso limite: zero) -> [False,False,False,False]


-- questao 5
somarBin :: [Bool] -> [Bool] -> Int -> ([Bool], Bool)
somarBin a b bits = (resultado, ocorreuOverflow) -- monta a tupla final (resultado da soma, se deu overflow) com os valores calculados la embaixo no where
  where
    somaDecimal = bincompl2dec a + bincompl2dec b -- converte os dois binarios pra decimal com sinal (usando a funcao da q3) e soma normal
    minimo = -(2 ^ (bits - 1)) -- menor valor que cabe em complemento de dois com essa quantidade de bits (ex: 8 bits -> -128)
    maximo = 2 ^ (bits - 1) - 1 -- maior valor que cabe (ex: 8 bits -> 127)
    ocorreuOverflow = somaDecimal < minimo || somaDecimal > maximo -- overflow = a soma estourou a faixa que cabe nesses bits
    resultado = dec2bincompl somaDecimal bits -- converte a soma de volta pra binario em complemento de dois, usando a funcao da q4

-- somarBin (dec2bincompl 5 8) (dec2bincompl 3 8) 8 -> ([False,False,False,False,True,False,False,False], False)  -- 5+3=8, sem overflow
-- somarBin (dec2bincompl 127 8) (dec2bincompl 1 8) 8 (caso limite: estoura) -> ([True,False,False,False,False,False,False,False], True)