dec2bincompl :: Int -> Int -> [Bool]
dec2bincompl dec bits
    | bits <= 0 = error "dec2bincompl: a quantidade de bits deve ser positiva"
    | otherwise = dec2bin (dec `mod` (2 ^ bits)) bits -- chamamos a recursao da q2 com o dec mod 2 elevados aos bits, o mod é o resto da divisao e quando entra um negativo ela pega o divisor e diminui o numero negativo (ex: -2 mod 256 = 254)

