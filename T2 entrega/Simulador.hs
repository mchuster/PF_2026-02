-- Trabalho 2 (2026/2) - Programação Funcional
-- Mateus Huster e Lorenzo Kalil

-- TIPOS

-- "type" só dá um APELIDO a um tipo que já existe.
-- A memória é uma lista de pares (endereço, conteúdo).
-- Endereço que não aparece na lista vale 0.
type Memoria = [(Int, Int)]

-- "data" cria um tipo NOVO. Este guarda o estado de toda a CPU.
-- "deriving Show" só serve para poder IMPRIMIR a CPU no GHCi
data CPU = CPU Memoria Int Int Int Bool Int Int Bool
  deriving Show

-- As instruções do assembler. Cada uma guarda o endereço <end> (menos NOP e HCF).
data Instr = LOD Int | STO Int | JMP Int | JMZ Int
           | ADD Int | SUB Int | NOP | HCF
  deriving Show


-- FUNÇÕES AUXILIARES

-- "mod 256" faz o valor "dar a volta": 256 vira 0 e (-1) vira 255.
trunc8 :: Int -> Int
trunc8 x = x `mod` 256

-- Lê o conteúdo de um endereço, percorrendo a lista
--   (e, v) : resto -> a cabeça é um par; se e é o endereço, devolve v,
--senão procura no resto da lista
lerMem :: Memoria -> Int -> Int
lerMem [] _ = 0
lerMem ((e, v) : resto) end
  | e == end  = v
  | otherwise = lerMem resto end

-- Escreve um valor num endereço: se o endereço já existe, troca o valor;
-- se chegou ao fim da lista sem achar, acrescenta o par novo no fim.
escreveMem :: Memoria -> Int -> Int -> Memoria
escreveMem [] end v = [(end, v)]
escreveMem ((e, x) : resto) end v
  | e == end  = (e, v) : resto
  | otherwise = (e, x) : escreveMem resto end v

-- usado só para entregar a memória final ordenada.
-- "where" dá nome a contas auxiliares (menores e maiores que a cabeça x).
qsort :: Ord a => [a] -> [a]
qsort []       = []
qsort (x : xs) = qsort menores ++ [x] ++ qsort maiores
  where
    menores = [a | a <- xs, a <= x]
    maiores = [b | b <- xs, b > x]


-- CICLO DE EXECUÇÃO

-- o programa já está na memória a partir do endereço 0,
-- então o contador de instruções (CI) começa em 0.
cpuInicial :: Memoria -> CPU
cpuInicial m = CPU m 0 0 0 True 0 0 False

-- lê 2 bytes seguidos da memória (opcode e endereço), junta os dois
-- no RI de 16 bits e soma 2 ao CI para apontar para a próxima instrução.
-- O "_" significa que tem um valor aqui, mas não vou usar.
busca :: CPU -> CPU
busca (CPU m ci _ acc eqz _ _ p) =
  CPU m (trunc8 (ci + 2)) ri acc eqz (trunc8 (ci + 1)) opr p
  where
    opc = lerMem m ci
    opr = lerMem m (trunc8 (ci + 1))
    ri  = opc * 256 + opr

-- desfaz o RI e faz o que a instrução pede
-- Aqui o "where" vale para TODAS as guardas
executa :: CPU -> CPU
executa (CPU m ci ri acc eqz rem' rdm p)
  | opc == 2        = CPU m ci ri v (v == 0) opr v p                     -- LOD: ACC <- mem[end]
  | opc == 4        = CPU (escreveMem m opr acc) ci ri acc eqz opr acc p -- STO: mem[end] <- ACC
  | opc == 6        = CPU m opr ri acc eqz rem' rdm p                    -- JMP: CI <- end
  | opc == 8 && eqz = CPU m opr ri acc eqz rem' rdm p                    -- JMZ com ACC = 0: desvia
  | opc == 8        = CPU m ci ri acc eqz rem' rdm p                     -- JMZ com ACC /= 0: segue
  | opc == 10       = CPU m ci ri soma (soma == 0) opr v p               -- ADD: ACC <- ACC + mem[end]
  | opc == 12       = CPU m ci ri subt (subt == 0) opr v p               -- SUB: ACC <- ACC - mem[end]
  | opc == 14       = CPU m ci ri acc eqz rem' rdm p                     -- NOP: não faz nada
  | otherwise       = CPU m ci ri acc eqz rem' rdm True                  -- HCF (20): para a CPU
  where
    opc  = ri `div` 256
    opr  = ri `mod` 256
    v    = lerMem m opr            -- conteúdo do endereço pedido
    soma = trunc8 (acc + v)        -- a ULA trunca em 8 bits
    subt = trunc8 (acc - v)        -- e atualiza o EQZ (resultado == 0)

-- busca, depois executa.
passo :: CPU -> CPU
passo c = executa (busca c)

-- Funções para "tirar" um campo da CPU
estaParado :: CPU -> Bool
estaParado (CPU _ _ _ _ _ _ _ p) = p

memoriaDe :: CPU -> Memoria
memoriaDe (CPU m _ _ _ _ _ _ _) = m

-- Repete "passo" até a CPU parar
rodar :: Int -> CPU -> CPU
rodar n c
  | estaParado c || n <= 0 = c
  | otherwise              = rodar (n - 1) (passo c)


-- recebe a memória inicial e devolve a memória depois da simulação.
simular :: Memoria -> Memoria
simular m = qsort (memoriaDe (rodar 100000 (cpuInicial m)))

-- o valor dos endereços de vídeo, 251 a 255.
tela :: Memoria -> [(Int, Int)]
tela m = [(e, lerMem m e) | e <- [251 .. 255]] --para cada e de 251 a 255, faça o par (e, mem[e]).


-- MONTADOR

-- Cada instrução vira um par (opcode, endereço)
codifica :: Instr -> (Int, Int)
codifica (LOD e) = (2, e)
codifica (STO e) = (4, e)
codifica (JMP e) = (6, e)
codifica (JMZ e) = (8, e)
codifica (ADD e) = (10, e)
codifica (SUB e) = (12, e)
codifica NOP     = (14, 0)
codifica HCF     = (20, 14)   -- HCF seguido de um byte "NOP"

-- Coloca o programa a partir do endereço 0.
montar :: [Instr] -> Memoria
montar is = montarDesde 0 is

-- Cada instrução ocupa 2 endereços seguidos (end e end+1); a próxima
-- começa 2 endereços depois.
montarDesde :: Int -> [Instr] -> Memoria
montarDesde _ []         = []
montarDesde end (i : is) = [(end, a), (end + 1, b)] ++ montarDesde (end + 2) is
  where (a, b) = codifica i


-- PROGRAMAS DE TESTE

-- Programa 1: Resp = A + B - 2
-- Carrega A (240) no acumulador, soma B (241), subtrai a constante 2 (245)
-- e guarda o resultado em Resp (251).
programa1 :: Int -> Int -> Memoria
programa1 a b =
  montar [LOD 240, ADD 241, SUB 245, STO 251, HCF]
  ++ [(240, a), (241, b), (245, 2)]

-- tela (simular (programa1 3 4)) -> [(251,5),(252,0),(253,0),(254,0),(255,0)]  -- 3+4-2=5
-- tela (simular (programa1 1 0)) (caso limite: 1+0-2 = -1, trunca em 8 bits) -> [(251,255),(252,0),(253,0),(254,0),(255,0)]


-- Programa 2: Resp = A * B
-- Não existe multiplicação, então soma A em Resp, B vezes (somas sucessivas).
-- C (242) é o contador: começa valendo B e diminui 1 a cada volta;
-- quando chega a 0, o JMZ sai do laço. Constantes: 0 em 245 e 1 em 246.
programa2 :: Int -> Int -> Memoria
programa2 a b =
  montar [ LOD 245, STO 251, LOD 241, STO 242
         , LOD 242, JMZ 26, LOD 251, ADD 240, STO 251
         , LOD 242, SUB 246, STO 242, JMP 8, HCF ]
  ++ [(240, a), (241, b), (245, 0), (246, 1)]

-- tela (simular (programa2 6 7)) -> [(251,42),(252,0),(253,0),(254,0),(255,0)]  -- 6*7=42
-- tela (simular (programa2 5 0)) (caso limite: B=0, o laço nem executa) -> [(251,0),(252,0),(253,0),(254,0),(255,0)]


-- Programa 3: A = 0; Resp = 1; while (A < 5) { A = A + 1; Resp = Resp + 2; }
-- Não existe "menor que": calculamos 5 - A; se der 0, A chegou em 5 e o laço acaba.
-- A (240) começa em 0 e Resp (251) em 1; a cada volta A soma 1 e Resp soma 2.
-- Resultado final: A = 5 e Resp = 11.
-- Constantes: 0 em 245, 1 em 246, 5 em 247 e 2 em 248.
programa3 :: Memoria
programa3 =
  montar [ LOD 245, STO 240, LOD 246, STO 251
         , LOD 247, SUB 240, JMZ 28
         , LOD 240, ADD 246, STO 240
         , LOD 251, ADD 248, STO 251, JMP 8, HCF ]
  ++ [(245, 0), (246, 1), (247, 5), (248, 2)]

-- tela (simular programa3) -> [(251,11),(252,0),(253,0),(254,0),(255,0)]  -- Resp = 1 + 5*2 = 11
-- lerMem (simular programa3) 240 (valor final de A) -> 5


-- BÔNUS: LEITURA DA MEMÓRIA A PARTIR DE ARQUIVO

-- Lê um arquivo texto com a memória (uma lista de pares, ex: [(0,2),(1,240)]),
-- simula e devolve a memória final.
-- "readFile" lê o texto do arquivo, "read" transforma esse texto em Memoria
-- e o "<-" pega o resultado da leitura.
simularArquivo :: FilePath -> IO Memoria
simularArquivo nome = do
  texto <- readFile nome
  return (simular (read texto))

-- Igual à anterior, mas devolve só a tela (251 a 255).
telaArquivo :: FilePath -> IO [(Int, Int)]
telaArquivo nome = do
  m <- simularArquivo nome
  return (tela m)

-- telaArquivo "programa1.txt" -> [(251,5),(252,0),(253,0),(254,0),(255,0)]
-- telaArquivo "programa2.txt" -> [(251,42),(252,0),(253,0),(254,0),(255,0)]
-- telaArquivo "programa3.txt" -> [(251,11),(252,0),(253,0),(254,0),(255,0)]
