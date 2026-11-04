-- Trabalho 2 (2026/2) - Programação Funcional
-- Simulador de um computador hipotético de arquitetura simplificada.
--
-- Usa apenas o que foi visto na disciplina: definição de funções com
-- casamento de padrões e guardas (Cap. 4), compreensão de listas (Cap. 5),
-- recursão sobre listas (Cap. 6) e declaração de tipos (Cap. 8).
--
-- Compilar:  ghc Simulador.hs -o simulador      Executar:  ./simulador
-- No GHCi:   :load Simulador.hs   e depois   simular (programa1 3 4)

module Main where

-- ---------------------------------------------------------------------
-- 1. TIPOS
-- ---------------------------------------------------------------------

-- Memória: lista de pares (endereço, conteúdo). Endereço ausente vale 0.
type Memoria = [(Int, Int)]

-- Estado do computador. Os campos, na ordem, são:
--   memória, CI (contador de instruções), RI (registrador de instruções),
--   ACC (acumulador), EQZ (ACC == 0?), REM, RDM, parado (HCF executado?)
data CPU = CPU Memoria Int Int Int Bool Int Int Bool
  deriving Show

-- Instruções do assembler (para montar os programas de teste)
data Instr = LOD Int | STO Int | JMP Int | JMZ Int
           | ADD Int | SUB Int | NOP | HCF
  deriving Show

-- ---------------------------------------------------------------------
-- 2. FUNÇÕES AUXILIARES (aritmética de 8 bits, memória, ordenação)
-- ---------------------------------------------------------------------

-- Trunca em 8 bits (a ULA não tem carry, overflow nem underflow).
trunc8 :: Int -> Int
trunc8 x = x `mod` 256

-- Lê o conteúdo de um endereço (recursão sobre a lista de pares).
lerMem :: Memoria -> Int -> Int
lerMem [] _ = 0
lerMem ((e, v) : resto) end
  | e == end  = v
  | otherwise = lerMem resto end

-- Escreve um valor em um endereço: troca o par se já existir,
-- senão acrescenta no fim da lista.
escreveMem :: Memoria -> Int -> Int -> Memoria
escreveMem [] end v = [(end, v)]
escreveMem ((e, x) : resto) end v
  | e == end  = (e, v) : resto
  | otherwise = (e, x) : escreveMem resto end v

-- Quicksort dos slides (Cap. 6), usado para entregar a memória ordenada.
qsort :: Ord a => [a] -> [a]
qsort []       = []
qsort (x : xs) = qsort menores ++ [x] ++ qsort maiores
  where
    menores = [a | a <- xs, a <= x]
    maiores = [b | b <- xs, b > x]

-- ---------------------------------------------------------------------
-- 3. CICLO DE EXECUÇÃO: busca -> execução, repetidos até HCF
-- ---------------------------------------------------------------------

-- Estado inicial: programa a partir do endereço 0, CI = 0.
cpuInicial :: Memoria -> CPU
cpuInicial m = CPU m 0 0 0 True 0 0 False

-- BUSCA: carrega 16 bits (2 bytes) no RI e soma 2 ao contador.
busca :: CPU -> CPU
busca (CPU m ci _ acc eqz _ _ p) =
  CPU m (trunc8 (ci + 2)) ri acc eqz (trunc8 (ci + 1)) opr p
  where
    opc = lerMem m ci                    -- byte do código da instrução
    opr = lerMem m (trunc8 (ci + 1))     -- byte do endereço
    ri  = opc * 256 + opr                -- RI de 16 bits

-- EXECUÇÃO da instrução que está no RI (decodificação por guardas).
executa :: CPU -> CPU
executa (CPU m ci ri acc eqz rem' rdm p)
  | opc == 2          = CPU m ci ri v (v == 0) opr v p                 -- LOD
  | opc == 4          = CPU (escreveMem m opr acc) ci ri acc eqz opr acc p  -- STO
  | opc == 6          = CPU m opr ri acc eqz rem' rdm p                -- JMP
  | opc == 8 && eqz   = CPU m opr ri acc eqz rem' rdm p                -- JMZ (desvia)
  | opc == 8          = CPU m ci ri acc eqz rem' rdm p                 -- JMZ (segue)
  | opc == 10         = CPU m ci ri soma (soma == 0) opr v p           -- ADD
  | opc == 12         = CPU m ci ri subt (subt == 0) opr v p           -- SUB
  | opc == 14         = CPU m ci ri acc eqz rem' rdm p                 -- NOP
  | otherwise         = CPU m ci ri acc eqz rem' rdm True              -- HCF (20)
  where
    opc  = ri `div` 256
    opr  = ri `mod` 256
    v    = lerMem m opr                  -- conteúdo do endereço <end>
    soma = trunc8 (acc + v)
    subt = trunc8 (acc - v)

-- Um passo completo da CPU.
passo :: CPU -> CPU
passo c = executa (busca c)

estaParado :: CPU -> Bool
estaParado (CPU _ _ _ _ _ _ _ p) = p

memoriaDe :: CPU -> Memoria
memoriaDe (CPU m _ _ _ _ _ _ _) = m

-- Repete 'passo' até a CPU parar (o contador n evita loop infinito).
rodar :: Int -> CPU -> CPU
rodar n c
  | estaParado c || n <= 0 = c
  | otherwise              = rodar (n - 1) (passo c)

-- FUNÇÃO PRINCIPAL: memória inicial -> memória após a simulação.
simular :: Memoria -> Memoria
simular m = qsort (memoriaDe (rodar 100000 (cpuInicial m)))

-- "Tela": valores em decimal dos endereços de vídeo (251 a 255).
tela :: Memoria -> [(Int, Int)]
tela m = [(e, lerMem m e) | e <- [251 .. 255]]

-- ---------------------------------------------------------------------
-- 4. MONTADOR: lista de instruções -> memória a partir do endereço 0
-- ---------------------------------------------------------------------

-- Código (opcode, operando) de cada instrução.
codifica :: Instr -> (Int, Int)
codifica (LOD e) = (2, e)
codifica (STO e) = (4, e)
codifica (JMP e) = (6, e)
codifica (JMZ e) = (8, e)
codifica (ADD e) = (10, e)
codifica (SUB e) = (12, e)
codifica NOP     = (14, 0)
codifica HCF     = (20, 14)     -- HCF seguido do byte "NOP"

montar :: [Instr] -> Memoria
montar is = montarDesde 0 is

-- Cada instrução ocupa 2 endereços consecutivos.
montarDesde :: Int -> [Instr] -> Memoria
montarDesde _ []         = []
montarDesde end (i : is) = [(end, a), (end + 1, b)] ++ montarDesde (end + 2) is
  where (a, b) = codifica i

-- ---------------------------------------------------------------------
-- 5. PROGRAMAS DE TESTE (assembler + dados)
-- ---------------------------------------------------------------------
-- Resp = 251;  A, B, C, D, E = 240 a 244;  constantes a partir de 245.

-- Programa 1: Resp = A + B - 2            (constante 2 em 245)
--   0 LOD 240 | 2 ADD 241 | 4 SUB 245 | 6 STO 251 | 8 HCF
programa1 :: Int -> Int -> Memoria
programa1 a b =
  montar [LOD 240, ADD 241, SUB 245, STO 251, HCF]
  ++ [(240, a), (241, b), (245, 2)]

-- Programa 2: Resp = A * B  (somas sucessivas; C = 242 é o contador)
-- Constantes: 0 em 245, 1 em 246.
--   0 LOD 245 | 2 STO 251 | 4 LOD 241 | 6 STO 242
--   8 LOD 242 | 10 JMZ 26 | 12 LOD 251 | 14 ADD 240 | 16 STO 251
--  18 LOD 242 | 20 SUB 246 | 22 STO 242 | 24 JMP 8 | 26 HCF
programa2 :: Int -> Int -> Memoria
programa2 a b =
  montar [ LOD 245, STO 251, LOD 241, STO 242
         , LOD 242, JMZ 26, LOD 251, ADD 240, STO 251
         , LOD 242, SUB 246, STO 242, JMP 8, HCF ]
  ++ [(240, a), (241, b), (245, 0), (246, 1)]

-- Programa 3: A = 0; Resp = 1; while (A < 5) { A = A + 1; Resp = Resp + 2; }
-- Constantes: 0 em 245, 1 em 246, 5 em 247, 2 em 248.
--   0 LOD 245 | 2 STO 240 | 4 LOD 246 | 6 STO 251
--   8 LOD 247 | 10 SUB 240 | 12 JMZ 28          (5 - A == 0 -> sai do laço)
--  14 LOD 240 | 16 ADD 246 | 18 STO 240
--  20 LOD 251 | 22 ADD 248 | 24 STO 251 | 26 JMP 8 | 28 HCF
programa3 :: Memoria
programa3 =
  montar [ LOD 245, STO 240, LOD 246, STO 251
         , LOD 247, SUB 240, JMZ 28
         , LOD 240, ADD 246, STO 240
         , LOD 251, ADD 248, STO 251, JMP 8, HCF ]
  ++ [(245, 0), (246, 1), (247, 5), (248, 2)]

-- ---------------------------------------------------------------------
-- 6. PARTE INTERATIVA (e BÔNUS: leitura da memória a partir de arquivo)
-- ---------------------------------------------------------------------
-- Formato do arquivo: lista de pares, por exemplo
--   [(0,2),(1,240),(2,10),(3,241),(4,4),(5,251),(6,20),(7,14),(240,5),(241,7)]

mostra :: String -> Memoria -> IO ()
mostra titulo m = do
  putStrLn titulo
  putStrLn ("  Memoria final: " ++ show (simular m))
  putStrLn ("  Tela (251..255): " ++ show (tela (simular m)))

simularArquivo :: FilePath -> IO ()
simularArquivo nome = do
  texto <- readFile nome
  case reads texto :: [(Memoria, String)] of
    [(m, _)] -> mostra ("Arquivo " ++ nome ++ ":") m
    _        -> putStrLn "Formato invalido no arquivo."

main :: IO ()
main = do
  putStrLn "=== Simulador - Trabalho 2 ==="
  mostra "Programa 1 (A=3, B=4): Resp = A + B - 2" (programa1 3 4)
  mostra "Programa 2 (A=6, B=7): Resp = A * B" (programa2 6 7)
  mostra "Programa 3: while (A < 5)" programa3
  putStrLn "Nome de um arquivo com a memoria (Enter para sair):"
  nome <- getLine
  if nome == "" then putStrLn "Fim." else simularArquivo nome
