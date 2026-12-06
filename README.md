# mpyc — Compilador MiniPython

**Disciplina:** BCC328 — Construção de Compiladores I  
**Professor:** Rodrigo Ribeiro  
**Trabalho:** Análise Léxica, Sintática, Verificação de Tipos e Interpretação

## Sobre o projeto

O `mpyc` oferece seis componentes, acessíveis por uma CLI única:

| Componente | Descrição | Flag |
|---|---|---|
| Analisador léxico | Gera tokens, incluindo `INDENT`, `DEDENT` e `NEWLINE` | `--lex` |
| Parser descendente recursivo | Guiado por uma GLC não ambígua | `--parse-rd` |
| Parser PEG | Usa a biblioteca `typed-peg` (>= 0.6) | `--parse-peg` |
| Parser LALR | Gerado com o Happy | `--parse-lalr` |
| Verificador de tipos | Análise semântica estática sobre a AST | `--check`, `--check-rd`, `--check-peg`, `--check-lalr` |
| Interpretador | Executa a AST de programas bem tipados | `--run` |

Os três parsers devem produzir a **mesma AST**, impressa em árvore ASCII. A CLI não usa um parser como fallback de outro: cada opção executa exclusivamente o componente solicitado. O verificador de tipos e o interpretador são únicos e recebem a AST de qualquer um dos três parsers. Erros léxicos, sintáticos e semânticos seguem o formato `<arquivo>:<linha>:<coluna>: error: <mensagem>`; erros de execução seguem o formato `<arquivo>:<linha>:<coluna>: runtime error: <mensagem>`.

## Requisitos

- GHC e Cabal (ou Stack)
- Happy (gerador de parsers LALR)
- Alex
- Biblioteca `typed-peg` >= 0.6
- Bibliotecas `mtl` e `transformers` (verificador de tipos e interpretador)

## Compilação

```bash
cabal build
```

O código deve compilar sem erros.

## Uso

```bash
mpyc [OPÇÃO] <arquivo.mpy>
```

| Opção | Efeito |
|---|---|
| `--lex` | Imprime a lista de tokens |
| `--parse-rd` | Imprime a AST (descendente recursivo) — **padrão** |
| `--parse-peg` | Imprime a AST (PEG) |
| `--parse-lalr` | Imprime a AST (LALR) |
| `--check` | Executa a verificação de tipos e reporta erros semânticos (parser RD) |
| `--check-rd` | Parser RD seguido da verificação de tipos |
| `--check-peg` | Parser PEG seguido da verificação de tipos |
| `--check-lalr` | Parser LALR seguido da verificação de tipos |
| `--run` | Verifica os tipos e interpreta o programa |
| `--help` | Exibe a ajuda |

Nas opções `--check*`, um programa bem tipado não produz saída e termina com código 0. Se houver erros semânticos, todos são impressos em `stderr`, em ordem de posição no código-fonte, e a execução termina com código diferente de zero.

Na opção `--run`, o programa só é executado se não houver erros de tipo. A entrada de `input()` vem da entrada padrão e a saída de `print` vai para a saída padrão. Um erro de execução interrompe o programa, é impresso em `stderr` e a execução termina com código diferente de zero.

### Exemplos

```bash
cabal run mpyc -- --lex fib.mpy
cabal run mpyc -- --parse-rd mdc.mpy
cabal run mpyc -- --parse-peg busca.mpy
cabal run mpyc -- --parse-lalr pilha.mpy
cabal run mpyc -- --check exemplos/fib.mpy
cabal run mpyc -- --run exemplos/mdc.mpy
echo "Ana" | cabal run mpyc -- --run test/run/r11_primitivas.mpy
```

Saída de `--lex` (trecho):

```text
1:1 TkDef
1:5 TkIdent "fib"
1:8 TkLParen
...
0:0 TkEOF
```

Saída de `--parse-rd` para `x: int = 1 + 2`:

```text
Program
|
`- SAssign x
   |
   `- EBinOp Add
      |
      +- EInt 1
      |
      `- EInt 2
```

Saída de `--check` para um programa com erros:

```text
calc.mpy:4:18: error: operator '+' requires operands of the same type (int, float or str), got 'int' and 'float'
calc.mpy:8:15: error: undeclared variable: 'y'
```

Saída de `--run` para um acesso fora dos limites:

```text
2
rt01_indice.mpy:4:15: runtime error: index out of range: index 3, length 3
```

## Verificação de tipos

O verificador segue o padrão do Capítulo 16 da apostila (TExp, TLine, TWhile e TImp): cada regra formal de tipagem corresponde a uma equação de `tcExp` ou `tcStmt`, as premissas viram chamadas recursivas e os erros são lançados com `throwError`.

A mônada de verificação combina:

- `ReaderT`: ambientes globais imutáveis — classes (Δ), funções (Φ), tipo de retorno esperado (ρret) e se a verificação está dentro de um laço;
- `StateT`: contexto de variáveis (Γ) com escopos aninhados e erros acumulados;
- `ExceptT`: interrupção da verificação de um comando com erro.

Cada comando é verificado de forma isolada: quando ocorre um erro, ele é registrado e a verificação continua no comando seguinte. Uma expressão com erro recebe um tipo interno de erro, compatível com qualquer outro, o que evita erros em cascata.

O verificador checa as regras da seção 2.3 do enunciado:

1. todo identificador usado deve estar declarado;
2. os tipos dos operandos devem ser compatíveis com o operador (`int` e `float` não são intercambiáveis);
3. número e tipos dos argumentos em chamadas de função, método e construtor;
4. tipo do `return` compatível com o tipo de retorno declarado;
5. função não-`None` com `return` em todos os caminhos;
6. `break` e `continue` só dentro de `while` ou `for`;
7. nada de dois identificadores com o mesmo nome no mesmo escopo;
8. campo ou método acessado precisa existir na classe ou num ancestral;
9. subtipagem na herança simples (`D <: C`);
10. override com a mesma assinatura.

As funções `len`, `append`, `int`, `float` e `str` são tratadas como casos especiais. Funções e classes de nível superior são registradas antes da verificação dos corpos, o que permite recursão e referência mútua. Para os exemplos da seção 9.15, o verificador também aceita funções com variáveis de tipo nas anotações (como `def map(f: (a) -> b, xs: list[a]) -> list[b]`) e lambdas, cujo tipo dos parâmetros vem do contexto. Os parâmetros precisam de anotação de tipo; um retorno sem anotação é considerado `None`.

## Interpretador

O interpretador executa diretamente a AST, seguindo a semântica big-step dos capítulos 12 a 14 da apostila (TImp): cada regra semântica corresponde a uma equação, indicada em comentário, de:

- `evalExp :: Expr -> Interp Value`, que avalia uma expressão e devolve o seu valor;
- `execStmt :: Stmt -> Interp Flow`, que executa um comando e indica como o fluxo continua: `Normal`, `BreakFlow`, `ContinueFlow` ou `ReturnFlow v` (extensão do `Maybe Value` da TImp).

Como na apostila, `execBlock` executa uma sequência de comandos e propaga o `return` (regras BlkNil, BlkCons e BlkRet); `callFunc` e `withFreshEnv` criam o ambiente da função só com os parâmetros e restauram o ambiente de quem chamou; `if` e `while` seguem as regras (IfTrue)/(IfFalse) e (WhileTrue)/(WhileFalse); e os operadores (`.+.`, `.<.`, `vnot`, ...) verificam os operandos em `Value.hs`, como o módulo `Utils.Value`.

A mônada segue a mesma organização do verificador:

- `ReaderT`: tabela de funções, tabela de classes, nome do arquivo e funções de entrada e saída;
- `StateT`: ambiente de variáveis, uma lista de escopos em que cada variável aponta para uma `IORef`;
- `ExceptT`: erros de execução, sobre `IO`.

Valores em tempo de execução:

| Tipo MiniPython | Representação |
|---|---|
| `int` | `VInt Integer` (precisão arbitrária) |
| `float` | `VFloat Double` |
| `bool` | `VBool Bool` |
| `str` | `VStr String` |
| `None` | `VNone` |
| `list[T]` | `VList (IORef [Value])` — listas compartilhadas entre variáveis |
| objeto | `VObject classe (IORef (Map campo Value))` — campos mutáveis |
| função (`def`) | `VFunction nome parâmetros corpo` |
| lambda | `VClosure parâmetros corpo ambienteCapturado` |

O interpretador trata:

- `/` entre dois `int` como divisão real; `//` e `%` arredondando para baixo, como em Python;
- curto-circuito em `and` e `or`;
- declarações, atribuições simples, indexadas, de campo e aumentadas, com shadowing em blocos internos;
- `if`/`elif`/`else`, `while`, `for` sobre listas e sobre `range`, `break`, `continue` e `return`;
- funções recursivas, funções locais, funções como valores e lambdas que capturam o ambiente em que foram criadas;
- listas mutáveis compartilhadas, `append`, `len` e verificação de índices;
- criação de objetos com `__init__`, campos herdados, despacho dinâmico pela classe concreta do objeto e chamada qualificada `Pai.__init__(self, ...)`;
- funções primitivas `print`, `input`, `int`, `float`, `str`, `bool`, `len`, `range` e `append`;
- erros de execução com posição: índice fora dos limites, divisão por zero, conversões inválidas, `range` com passo zero e fim da entrada em `input()`.

Antes de executar as instruções de nível superior, todas as funções e classes do programa são registradas nas tabelas globais.

## Testes

Os programas de teste ficam em `test/valid/`, `test/run/` e `test/invalid/`. Cada programa inválido possui um arquivo `.err` com a saída esperada em `stderr`; cada programa de `test/run/` possui um arquivo `.out` com a saída esperada e, quando lê dados, um arquivo `.in` com a entrada.

```bash
cabal test
```

A suíte executa:

- **Válidos (23):** lexer, RD, PEG e LALR são executados; os três parsers precisam aceitar e produzir ASTs estruturalmente idênticas. Os mesmos programas também passam pelo verificador de tipos, que não pode reportar erros.
- **Inválidos léxicos (5) e sintáticos (10):** os três parsers precisam rejeitar e produzir erros idênticos ao arquivo `.err`.
- **Inválidos semânticos (17):** a AST de cada um dos três parsers passa pelo verificador, e a saída precisa coincidir exatamente com o `.err` (arquivo, linha, coluna, mensagem e ordem dos erros).
- **Casos unitários (5):** verificam as regras de `break`, `continue` e `return` fora de contexto diretamente sobre ASTs, já que os parsers rejeitam esses programas antes da verificação de tipos.
- **Execução (13):** a AST de cada um dos três parsers é verificada e interpretada, e a saída precisa ser igual ao `.out`.
- **Erros de execução (7):** programas bem tipados que falham durante a execução; a mensagem precisa ser igual ao `.err`.

Se algum componente falhar, aceitar uma entrada inválida ou produzir uma saída diferente, a suíte falha explicitamente.

## Estrutura do repositório

```text
mpyc-MiniPython_Compiler/
├── app/
│   └── Main.hs                  # CLI: --lex, --parse-*, --check*, --run
│
├── src/
│   ├── AST.hs                   # Conversão da AST para Data.Tree e impressão
│   ├── lexer_Alex/
│   │   ├── Lexer.hs             # Código gerado pelo Alex
│   │   ├── Lexer.x              # Especificação Alex: tokens e INDENT/DEDENT/NEWLINE
│   │   └── Token.hs             # Tipo Token e Position
│   ├── parsers/
│   │   ├── happy/               # Parser LALR gerado pelo Happy
│   │   ├── mega-parsec/
│   │   │   ├── RDParser.hs      # Parser descendente recursivo (Megaparsec)
│   │   │   └── RDSyntax.hs      # AST usada pelo parser descendente recursivo
│   │   └── peg/                 # Parser PEG (typed-peg)
│   ├── frontend/
│   │   └── TypeCheck/
│   │       ├── TypeEnv.hs       # Tipos, escopos, assinaturas de funções e formato dos erros
│   │       ├── ClassEnv.hs      # Classes, herança, campos, métodos e subtipagem
│   │       └── TypeCheck.hs     # Verificador de tipos: expressões, comandos, funções e classes
│   └── interpreter/
│       ├── Value.hs             # Valores, fluxo de controle e operadores (.+., .<., vnot, ...)
│       ├── Env.hs               # Mônada, ambientes, tabelas de funções e classes
│       ├── Builtins.hs          # Funções primitivas
│       └── Interpreter.hs       # evalExp, execStmt, execBlock, callFunc, objetos e ponto de entrada
│
├── test/
│   ├── Compare.hs               # Executa e compara lexer, parsers, verificador e interpretador
│   ├── valid/                   # Programas .mpy válidos
│   ├── run/                     # Programas executados e saídas esperadas (.out, .in)
│   └── invalid/                 # Programas inválidos e arquivos .err (lexical/, syntax/, semantic/, runtime/)
│
├── spec/
│   ├── minipython.md            # Especificação da linguagem MiniPython
│   ├── GLC_minipython.md        # GLC proposta (Markdown)
│   └── GLC_MiniPython.pdf       # GLC proposta (PDF)
│
├── docs/
│   ├── ai /                     # Registro de uso de IA generativa
│   └── report/                  # Relatório em LaTeX
│
├── minipython.cabal             # Configuração do projeto (Cabal)
├── CHANGELOG.md                 # Histórico de mudanças
├── LICENSE                      # Licença
└── README.md                    # Este arquivo
```

### Organização

- `app/` contém só o ponto de entrada. A lógica fica em `src/`.
- `src/` separa o que é comum (`AST`, `Token` e `RDSyntax`) do léxico (`lexer_Alex/`), dos três parsers (`parsers/`), da verificação de tipos (`frontend/TypeCheck/`) e do interpretador (`interpreter/`).
- Os três parsers geram a mesma AST, então a impressão, o tratamento de erros, o verificador de tipos e o interpretador são compartilhados.
- `test/` separa programas válidos, programas executados e programas inválidos. Os inválidos são divididos em `lexical/`, `syntax/`, `semantic/` e `runtime/`.
- `spec/` guarda as especificações de referência, e `docs/` guarda o relatório.

## Uso de IA generativa

Os prompts utilizados, as respostas obtidas e as modificações feitas estão registrados no relatório e em `docs/ai/`.

## Autores

* Ana Paula Tadim — Ciência da Computação (UFOP)
* Otávio Alves Gomes — Ciência da Computação (UFOP)
