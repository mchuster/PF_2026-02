somarBin :: [Bool] -> [Bool] -> Int -> ([Bool], Bool)
somarBin a b bits = (resultado, ocorreuOverflow) -- monta a tupla final (resultado da soma, se deu overflow) com os valores calculados la embaixo no where
  where
    somaDecimal = bincompl2dec a + bincompl2dec b -- converte os dois binarios pra decimal com sinal (usando a funcao da q3) e soma normal
    minimo = -(2 ^ (bits - 1)) -- menor valor que cabe em complemento de dois com essa quantidade de bits (ex: 8 bits -> -128)
    maximo = 2 ^ (bits - 1) - 1 -- maior valor que cabe (ex: 8 bits -> 127)
    ocorreuOverflow = somaDecimal < minimo || somaDecimal > maximo -- overflow = a soma estourou a faixa que cabe nesses bits
    resultado = dec2bincompl somaDecimal bits -- converte a soma de volta pra binario em complemento de dois, usando a funcao da q4