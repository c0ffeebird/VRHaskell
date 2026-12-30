# VRHaskell
 Uma tentativa de implementar Compilador(Interpretador) que processa código em uma **DSL**(Domain specific Language) baseada em **Haskell** e o traduz para uma **interpretação** em linguagem **Verilog**.O objetivo não é dar cobertura completa das funcionalidades e particularidas entre as duas linguagens.
 Inicialmente trabalhar com um conjunto de instruções reduzidas de Verilog, uma ALU, usando algumas funções nativas de Haskell e bibliotecas padrões.

## Step I - Entender o pipeline de um compilador
Temos a seguinte diagramação padrão:
![alt text](https://media.geeksforgeeks.org/wp-content/uploads/20250125122657693266/compiler-768.webp)

## Step II - Entender a sintaxe de Verilog e o comportamento básico de uma ALU
Em Verilog, você descreve hardware (fios, barramentos, portas lógicas e blocos combinacionais ou sequenciais), não uma execução linha a linha como em linguagens de software. Já a **ALU** (Arithmetic Logic Unit) é o circuito combinacional que recebe **dois operandos** (A e B) e um **seletor de operação** (op) para gerar um **resultado** (y) e, frequentemente, **flags de status** (como zero ou carry).

## Step III - Arquitetura Proposta do projeto
![alt text](https://i.ibb.co/PzQdT1CF/VRHaskell-Pipeline.png)

## Step IV - O que esse projeto não abrange
- Recursos gerais da linguagem Haskell.
- Estruturas de dados complexas e abstrações avançadas.
- Memórias, periféricos e sistemas de comunicação.
- Processadores completos e sistemas multiprocessados.
## Step V - Como testar o projeto
- Abre o terminal no diretório do projeto e digite: 

```text
runghc Main.hs
```
Isso irá executar o projeto avaliando uma função Adder e retornando no terminal o resultado:

```text
ALUResult {resultValue = UIntValue 8 44, resultFlags = Flags {zeroFlag = False, carryFlag = True, negativeFlag = False, overflowFlag = False}}
```
O arquivo `Main.hs` contém instruções comentadas, com suas respectivas definições de entradas, para realizar a execução da instrução.
Essas funções estão definidas dentro do diretório ***exemplos*** como arquivos textos `.vhs`.Suas definições seguem os padrões da linguagem Haskell.

Para alterar o arquivo a ser executado é necessário alterar o arquivo na linha  `sourceFile = "examples/nome_do_exemplo.vhs"` para qualquer um dos exemplos já presentes na pasta, ou criando novos arquivos no mesmo formato.Como também editar a linha `inputs = [("a", UIntValue 8 200), ("b", UIntValue 8 100)]` para corresponder aos valores de entradas desejadas.

- Para executar um script de testes, no diretório do projeto digite:

```text
 runghc /Tests/nome_do_script.hs
```
 - Para executar o projeto no modo *tracer*, em que a saída no terminal indica todas as fases que a instrução percorreu no pipeline do Compilador/Interpretador, é só executar o comando padrão `runghc Main.hs` porém com o argumento `--trace`.

Exemplo da saída no terminal após executar o projeto com argumento -`--trace`

```text
[LEXER] [Token {tokenType = Ident "add", tokenPos = SourcePos {sourceLine = 1, sourceColumn = 1}},Token {tokenType = DoubleColon, tokenPos = SourcePos {sourceLine = 1, sourceColumn = 5}},Token {tokenType = UIntType, tokenPos = SourcePos {sourceLine = 1, sourceColumn = 8}},Token {tokenType = IntLit 8, tokenPos = SourcePos {sourceLine = 1, sourceColumn = 13}},Token {tokenType = Arrow, tokenPos = SourcePos {sourceLine = 1, sourceColumn = 15}},Token {tokenType = UIntType, tokenPos = SourcePos {sourceLine = 1, sourceColumn = 18}},Token {tokenType = IntLit 8, tokenPos = SourcePos {sourceLine = 1, sourceColumn = 23}},Token {tokenType = Arrow, tokenPos = SourcePos {sourceLine = 1, sourceColumn = 25}},Token {tokenType = UIntType, tokenPos = SourcePos {sourceLine = 1, sourceColumn = 28}},Token {tokenType = IntLit 8, tokenPos = SourcePos {sourceLine = 1, sourceColumn = 33}},Token {tokenType = Ident "add", tokenPos = SourcePos {sourceLine = 2, sourceColumn = 1}},Token {tokenType = Ident "a", tokenPos = SourcePos {sourceLine = 2, sourceColumn = 5}},Token {tokenType = Ident "b", tokenPos = SourcePos {sourceLine = 2, sourceColumn = 7}},Token {tokenType = Equal, tokenPos = SourcePos {sourceLine = 2, sourceColumn = 9}},Token {tokenType = Ident "a", tokenPos = SourcePos {sourceLine = 2, sourceColumn = 11}},Token {tokenType = Plus, tokenPos = SourcePos {sourceLine = 2, sourceColumn = 13}},Token {tokenType = Ident "b", tokenPos = SourcePos {sourceLine = 2, sourceColumn = 15}}]
[PARSER] Program (Function "add" [Parameter "a",Parameter "b"] (FunctionType (UIntType 8) (FunctionType (UIntType 8) (UIntType 8))) (Add (Var "a") (Var "b")))
[TYPECHECKER] OK
[ELABORATOR/IR] ALUProgram {programName = "add", programInputs = [InputPort {inputName = "a", inputType = IRUInt 8},InputPort {inputName = "b", inputType = IRUInt 8}], programOutput = IRUInt 8, instructions = [BinaryInstruction 0 ADD (Input "a") (Input "b")], resultOperand = Temporary 0}
[INTERPRETER/ALU] ALUResult {resultValue = UIntValue 8 44, resultFlags = Flags {zeroFlag = False, carryFlag = True, negativeFlag = False, overflowFlag = False}}
```
