dec2bin :: Int -> Int -> [Bool]
dec2bin dec bits
    | dec < 0   = error "dec2bin: o decimal deve ser nao negativo"
    | bits <= 0 = error "dec2bin: a quantidade de bits deve ser positiva"
    | bits == 1 = [odd dec] -- se tiver apenas um beach retorna o odd dec (se for par é false se for impar é true)
    | otherwise = dec2bin (dec `div` 2) (bits - 1) ++ [odd dec] -- chama a recursao dividindo por dois e diminuindo um bit, e a recursao vai formando com o ++ odd...
