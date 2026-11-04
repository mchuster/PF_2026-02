# Trabalho 2 (2026/2) - Programação Funcional
# Mateus Huster e Lorenzo Kalil

Simulador de computador hipotético em Haskell.

- `Simulador.hs`  código-fonte (simulador, montador, os 3 programas de teste e a leitura de arquivo)
- `programa1.txt`, `programa2.txt`, `programa3.txt`  memórias de entrada (bônus: leitura de arquivo)

Como usar (no GHCi):
    ghci Simulador.hs
    tela (simular (programa1 3 4))   -- [(251,5),(252,0),(253,0),(254,0),(255,0)]
    simular (programa2 6 7)          -- memória final completa
    tela (simular programa3)         -- [(251,11),(252,0),(253,0),(254,0),(255,0)]

Bônus (lendo a memória de um arquivo texto, na mesma pasta do Simulador.hs):
    telaArquivo "programa1.txt"      -- [(251,5),(252,0),(253,0),(254,0),(255,0)]
    simularArquivo "programa2.txt"   -- memória final completa

## Assembler dos programas de teste
Prog 1 (Resp = A + B - 2; A=240, B=241, const 2=245):
0 LOD 240 | 2 ADD 241 | 4 SUB 245 | 6 STO 251 | 8 HCF

Prog 2 (Resp = A * B; const 0=245, 1=246; C=242 contador):
0 LOD 245 | 2 STO 251 | 4 LOD 241 | 6 STO 242 | 8 LOD 242 | 10 JMZ 26 | 12 LOD 251 | 14 ADD 240 | 16 STO 251 | 18 LOD 242 | 20 SUB 246 | 22 STO 242 | 24 JMP 8 | 26 HCF

Prog 3 (while A<5; const 0=245, 1=246, 5=247, 2=248):
0 LOD 245 | 2 STO 240 | 4 LOD 246 | 6 STO 251 | 8 LOD 247 | 10 SUB 240 | 12 JMZ 28 | 14 LOD 240 | 16 ADD 246 | 18 STO 240 | 20 LOD 251 | 22 ADD 248 | 24 STO 251 | 26 JMP 8 | 28 HCF

## Listas de entrada (memória inicial) dos programas de teste
Cada lista é o programa em assembler já montado (endereços 0 em diante) mais os dados (variáveis e constantes).

Programa 1 com A=3 e B=4 (`programa1 3 4`):
[(0,2),(1,240),(2,10),(3,241),(4,12),(5,245),(6,4),(7,251),(8,20),(9,14),(240,3),(241,4),(245,2)]

Programa 2 com A=6 e B=7 (`programa2 6 7`):
[(0,2),(1,245),(2,4),(3,251),(4,2),(5,241),(6,4),(7,242),(8,2),(9,242),(10,8),(11,26),(12,2),(13,251),(14,10),(15,240),(16,4),(17,251),(18,2),(19,242),(20,12),(21,246),(22,4),(23,242),(24,6),(25,8),(26,20),(27,14),(240,6),(241,7),(245,0),(246,1)]

Programa 3 (`programa3`):
[(0,2),(1,245),(2,4),(3,240),(4,2),(5,246),(6,4),(7,251),(8,2),(9,247),(10,12),(11,240),(12,8),(13,28),(14,2),(15,240),(16,10),(17,246),(18,4),(19,240),(20,2),(21,251),(22,10),(23,248),(24,4),(25,251),(26,6),(27,8),(28,20),(29,14),(245,0),(246,1),(247,5),(248,2)]
