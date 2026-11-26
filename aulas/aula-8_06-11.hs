data Tree a = Leaf a | Node (Tree a) a (Tree a)

data ArvBin a = Vazio | Nodo (ArvBin a) a (ArvBin a) deriving (Show, Eq)

data Expr = Val Int | Add Expr Expr | Mult Expr Expr deriving (Show, Eq)

size :: Expr -> Int 
size (Val n) = 1
size (Add x y) = size x + size y
size (Mult x y) = size x + size y

eval :: Expr -> Int
eval (Val n) = n
eval (Add x y) = eval x + eval y
eval (Mult x y) = eval x + eval y

--let e = Add (Val 1) (Mult (Val 2) (Val 3))
--size e = 3
--eval e = 7