-- positivo perfeito. Dado um numero x , se ele for igaul a d=soma de todos seus divisores 
-- esseto ele, ele é um numero perfeito(fazer com cooprenecao de lista)
perfects :: Int -> [Int]
perfects n = [ x | x <- [1..n], sum [divisor | divisor <- [1 .. x-1], x `mod` divisor == 0] == x]