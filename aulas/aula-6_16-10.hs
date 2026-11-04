reverso :: [a] -> [a] --recursao pela calda
reverso [] = []
reverso (x:xs) = reverso xs ++ [x]

reverso2 :: [a] -> [a]
reverso2 = foldr(\x xs -> xs ++ [x]) []

filterExer :: (a -> Bool) -> [a]
filterExer f xs = [x | x <- xs, f x]

