--exemplo 2
type Pair a = (a,a)

copy :: a -> Pair a
copy x = (x,x)


-- Exercicio 
{-Considere um tipo de dados que representam movimentos (dica: use o pos) em um pleno : north, south, east, west.
Implemente uma funcao que recebe um movimento em um pos(x,y) e retorne a nova posicao apos o movimento -}

-- Exemplo de chamada da funcao: move o North origin 

data Move = North | South |  East | West deriving (Show) -- definicao do tipo de dado

--definicao da funcao que usa o Move
--move faz parte da classe Show -- ISTO É: tudo é convertido para string e assim, essas strings podem ser vistas no console 
-- use para todos os tipos que deseja ver no console 

move :: Move -> Pos -> Pos
move North (x,y) = (x,y+1)
move South(x,y) = (x,y-1)
move East (x,y) = (x+1,y)
move West (x,y) = (x-1,y)

moves :: [Move] -> Pos -> Pos
moves[] p = p
moves (m:ms) p ms = moves ms (moves m p)



data Tree a = Leaf a | Node (Tree a) a (Tree a) deriving Show
-- let arv = Node (Leaf 2) 1 (Leaf 3) 

--faca uma funcao que conte a ocorrencia de um valor nessa arvore
--ocrrs 1 arv > true
--ocrrs 4 arv > false

ocrrs :: Eq a => a -> Tree a -> Boll
ocrrs x (Leaf y) = x == y
ocrrs x (Node l y r) = x == y || ocrrs x l || ocrrs x r

--Percorrendo a árvore
-- Que Ordem? Pré, Central, Pos
flatten :: Tree a -> [a]
flatten (Leaf x) = [x]
flatten(Nodel l y r) = flatten l ++ [x] ++ flatten r 
