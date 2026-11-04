{-# LANGUAGE ScopedTypeVariables #-}
-- Trabalho 2 (2026/2) - Programação Funcional
-- Simulador de um computador hipotético de arquitetura simplificada.
--
-- Compilar:  ghc Simulador.hs -o simulador
-- Executar:  ./simulador        (menu interativo)
-- Ou no GHCi: ghci Simulador.hs  e então  simular (programa1 3 4)

module Main where

import Data.List (sortOn)
import System.IO (hFlush, stdout, stdin, hSetEncoding, utf8)
import Control.Exception (catch, IOException)

-- ---------------------------------------------------------------------
-- 1. Estruturas de dados
-- ---------------------------------------------------------------------

-- Memória: lista de tuplas (endereço, conteúdo). Só os endereços usados
-- precisam aparecer; endereços ausentes valem 0.
type Memoria = [(Int, Int)]

-- Estado do computador: memória + todos os registradores da Figura 1.
data CPU = CPU
  { memoria :: Memoria
  , regCI   :: Int      -- contador de instruções (8 bits)
  , regRI   :: Int      -- registrador de instruções (16 bits)
  , regACC  :: Int      -- acumulador (8 bits)
  , flagEQZ :: Bool     -- flag: ACC == 0
  , regREM  :: Int      -- registrador de endereços da memória (8 bits)
  , regRDM  :: Int      -- registrador de dados da memória (8 bits)
  , parado  :: Bool     -- True depois de HCF
  } deriving Show

-- Instruções do assembler (usadas para montar os programas de teste)
data Instr = LOD Int | STO Int | JMP Int | JMZ Int
           | ADD Int | SUB Int | NOP | HCF
           deriving (Show, Eq)

-- ---------------------------------------------------------------------
-- 2. Memória e aritmética de 8 bits
-- ---------------------------------------------------------------------

trunc8 :: Int -> Int
trunc8 x = x `mod` 256

lerMem :: Memoria -> Int -> Int
lerMem m e = maybe 0 id (lookup e m)

escreveMem :: Memoria -> Int -> Int -> Memoria
escreveMem m e v = sortOn fst ((e, trunc8 v) : filter ((/= e) . fst) m)

-- ---------------------------------------------------------------------
-- 3. Ciclo de execução (um passo = busca + decodificação + execução)
-- ---------------------------------------------------------------------

cpuInicial :: Memoria -> CPU
cpuInicial m = CPU m 0 0 0 True 0 0 False

-- Busca: carrega 16 bits (dois bytes) em RI e soma 2 ao contador.
busca :: CPU -> CPU
busca c = c { regRI  = ri
            , regREM = trunc8 (ci + 1)
            , regRDM = opr
            , regCI  = trunc8 (ci + 2) }
  where ci  = regCI c
        opc = lerMem (memoria c) ci
        opr = lerMem (memoria c) (trunc8 (ci + 1))
        ri  = opc * 256 + opr

-- Execução da instrução que está em RI.
executa :: CPU -> CPU
executa c = case opc of
  2  -> let c1 = acessa c opr                 -- LOD
        in c1 { regACC = regRDM c1, flagEQZ = regRDM c1 == 0 }
  4  -> c { regREM = opr, regRDM = regACC c   -- STO
          , memoria = escreveMem (memoria c) opr (regACC c) }
  6  -> c { regCI = opr }                     -- JMP
  8  -> if flagEQZ c then c { regCI = opr } else c   -- JMZ
  10 -> let c1 = acessa c opr                 -- ADD
        in ula c1 (regACC c1 + regRDM c1)
  12 -> let c1 = acessa c opr                 -- SUB
        in ula c1 (regACC c1 - regRDM c1)
  14 -> c                                     -- NOP
  _  -> c { parado = True }                   -- HCF (20) e códigos inválidos
  where opc = regRI c `div` 256
        opr = regRI c `mod` 256

-- Leitura de memória: REM <- endereço, RDM <- conteúdo.
acessa :: CPU -> Int -> CPU
acessa c e = c { regREM = e, regRDM = lerMem (memoria c) e }

-- ULA: resultado truncado em 8 bits, sem carry/overflow/underflow; atualiza EQZ.
ula :: CPU -> Int -> CPU
ula c r = c { regACC = r', flagEQZ = r' == 0 } where r' = trunc8 r

passo :: CPU -> CPU
passo = executa . busca

-- Repete passo até HCF (ou até o limite de passos, evitando loop infinito).
rodar :: Int -> CPU -> CPU
rodar limite c
  | parado c || limite <= 0 = c
  | otherwise               = rodar (limite - 1) (passo c)

limitePassos :: Int
limitePassos = 100000

-- Função principal pedida: memória inicial -> memória final.
simular :: Memoria -> Memoria
simular = memoria . rodar limitePassos . cpuInicial

-- "Tela": valores decimais dos endereços de vídeo 251..255.
tela :: Memoria -> [(Int, Int)]
tela m = [(e, lerMem m e) | e <- [251 .. 255]]

-- ---------------------------------------------------------------------
-- 4. Montador: lista de instruções -> memória a partir do endereço 0
-- ---------------------------------------------------------------------

codifica :: Instr -> (Int, Int)
codifica (LOD e) = (2, e)
codifica (STO e) = (4, e)
codifica (JMP e) = (6, e)
codifica (JMZ e) = (8, e)
codifica (ADD e) = (10, e)
codifica (SUB e) = (12, e)
codifica NOP     = (14, 0)
codifica HCF     = (20, 14)   -- HCF seguido do byte "NOP"

montar :: [Instr] -> Memoria
montar is = concat (zipWith (\end i -> let (a, b) = codifica i
                                       in [(end, a), (end + 1, b)])
                            [0, 2 ..] is)

-- ---------------------------------------------------------------------
-- 5. Programas de teste (assembler + dados)
-- ---------------------------------------------------------------------
-- Variáveis: Resp=251, A=240, B=241, C=242, D=243, E=244.
-- Constantes: a partir de 245, na ordem em que aparecem.

-- Programa 1: Resp = A + B - 2        (constante 2 em 245)
--   0 LOD 240 | 2 ADD 241 | 4 SUB 245 | 6 STO 251 | 8 HCF
programa1 :: Int -> Int -> Memoria
programa1 a b = montar [LOD 240, ADD 241, SUB 245, STO 251, HCF]
                ++ [(240, a), (241, b), (245, 2)]

-- Programa 2: Resp = A * B  (somas sucessivas; C é o contador)
-- Constantes: 0 em 245, 1 em 246.
--   0 LOD 245 | 2 STO 251 | 4 LOD 241 | 6 STO 242
--   8 LOD 242 | 10 JMZ 26 | 12 LOD 251 | 14 ADD 240 | 16 STO 251
--  18 LOD 242 | 20 SUB 246 | 22 STO 242 | 24 JMP 8 | 26 HCF
programa2 :: Int -> Int -> Memoria
programa2 a b = montar
  [ LOD 245, STO 251, LOD 241, STO 242
  , LOD 242, JMZ 26, LOD 251, ADD 240, STO 251
  , LOD 242, SUB 246, STO 242, JMP 8, HCF ]
  ++ [(240, a), (241, b), (245, 0), (246, 1)]

-- Programa 3: A = 0; Resp = 1; while (A < 5) { A = A + 1; Resp = Resp + 2; }
-- Constantes: 0 em 245, 1 em 246, 5 em 247, 2 em 248.
--   0 LOD 245 | 2 STO 240 | 4 LOD 246 | 6 STO 251
--   8 LOD 247 | 10 SUB 240 | 12 JMZ 28      (5 - A == 0 -> sai)
--  14 LOD 240 | 16 ADD 246 | 18 STO 240
--  20 LOD 251 | 22 ADD 248 | 24 STO 251 | 26 JMP 8 | 28 HCF
programa3 :: Memoria
programa3 = montar
  [ LOD 245, STO 240, LOD 246, STO 251
  , LOD 247, SUB 240, JMZ 28
  , LOD 240, ADD 246, STO 240
  , LOD 251, ADD 248, STO 251, JMP 8, HCF ]
  ++ [(245, 0), (246, 1), (247, 5), (248, 2)]

-- ---------------------------------------------------------------------
-- 5b. Leitura de arquivo texto (bônus)
-- ---------------------------------------------------------------------
-- Formato do arquivo: uma lista Haskell de tuplas, ex.:
--   [(0,2),(1,240),(2,10),(3,241),(4,4),(5,251),(6,20),(7,14),(240,5),(241,7)]

lerArquivo :: FilePath -> IO (Maybe Memoria)
lerArquivo f = (do
  txt <- readFile f
  return $ case reads txt :: [(Memoria, String)] of
    [(m, resto)] | all (`elem` " \t\r\n") resto && valida m -> Just m
    _ -> Nothing) `catch` (\e -> const (return Nothing) (e :: IOException))
  where valida = all (\(e, v) -> e >= 0 && e <= 255 && v >= 0 && v <= 255)

-- ---------------------------------------------------------------------
-- 6. Interface interativa
-- ---------------------------------------------------------------------

mostra :: Memoria -> Memoria -> IO ()
mostra entrada final = do
  putStrLn "\nMemória inicial:"
  print (sortOn fst entrada)
  putStrLn "Memória final:"
  print final
  putStrLn "Tela (vídeo, endereços 251..255):"
  mapM_ (\(e, v) -> putStrLn ("  [" ++ show e ++ "] = " ++ show v)) (tela final)

pedeInt :: String -> IO Int
pedeInt msg = do
  putStr msg >> hFlush stdout
  s <- getLine
  case reads s of
    [(n, r)] | all (== ' ') r && n >= 0 && n <= 255 -> return n
    _ -> putStrLn "Valor inválido (use inteiro de 0 a 255)." >> pedeInt msg

menu :: IO ()
menu = do
  putStrLn "\n=== Simulador - Trabalho 2 ==="
  putStrLn "1) Programa 1: Resp = A + B - 2"
  putStrLn "2) Programa 2: Resp = A * B"
  putStrLn "3) Programa 3: laço while (A < 5)"
  putStrLn "4) Carregar memória de arquivo texto"
  putStrLn "0) Sair"
  putStr "Opção: " >> hFlush stdout
  op <- getLine
  case op of
    "1" -> do a <- pedeInt "A = "; b <- pedeInt "B = "
              rodaMostra (programa1 a b) >> menu
    "2" -> do a <- pedeInt "A = "; b <- pedeInt "B = "
              rodaMostra (programa2 a b) >> menu
    "3" -> rodaMostra programa3 >> menu
    "4" -> do putStr "Arquivo: " >> hFlush stdout
              f <- getLine
              r <- lerArquivo f
              case r of
                Just m  -> rodaMostra m
                Nothing -> putStrLn "Não foi possível ler o arquivo (formato inválido)."
              menu
    "0" -> putStrLn "Até logo!"
    _   -> putStrLn "Opção inválida." >> menu
  where rodaMostra m = mostra m (simular m)

main :: IO ()
main = hSetEncoding stdout utf8 >> hSetEncoding stdin utf8 >> menu
