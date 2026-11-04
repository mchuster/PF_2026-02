# Trabalho 2 (2026/2) - Programação Funcional
# Mateus Huster e Lorenzo Kalil

Simulador de computador hipotético em Haskell.

- `Simulador.hs`  código-fonte (simulador, montador, programas de teste, leitura de arquivo)
- `programa1.txt`, `programa2.txt`, `programa3.txt`  memórias de entrada (bônus: leitura de arquivo)

Compilar: `ghc Simulador.hs -o simulador`  |  Executar: `./simulador`
Ou: `runghc Simulador.hs`

O programa roda os 3 programas de teste e depois pede o nome de um arquivo (bonus). Enter = sair.

No GHCi: `simular (programa1 3 4)` devolve a memória final.

## Assembler dos programas de teste
Prog 1 (Resp = A + B - 2; A=240, B=241, const 2=245):
0 LOD 240 | 2 ADD 241 | 4 SUB 245 | 6 STO 251 | 8 HCF

Prog 2 (Resp = A * B; const 0=245, 1=246; C=242 contador):
0 LOD 245 | 2 STO 251 | 4 LOD 241 | 6 STO 242 | 8 LOD 242 | 10 JMZ 26 | 12 LOD 251 | 14 ADD 240 | 16 STO 251 | 18 LOD 242 | 20 SUB 246 | 22 STO 242 | 24 JMP 8 | 26 HCF

Prog 3 (while A<5; const 0=245, 1=246, 5=247, 2=248):
0 LOD 245 | 2 STO 240 | 4 LOD 246 | 6 STO 251 | 8 LOD 247 | 10 SUB 240 | 12 JMZ 28 | 14 LOD 240 | 16 ADD 246 | 18 STO 240 | 20 LOD 251 | 22 ADD 248 | 24 STO 251 | 26 JMP 8 | 28 HCF
