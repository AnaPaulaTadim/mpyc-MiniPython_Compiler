# mpyc — Compilador MiniPython

**Disciplina:** BCC328 — Construção de Compiladores I  
**Professor:** Rodrigo Ribeiro  
**Trabalho:** Análise Léxica, Sintática e Verificação de Tipos

## Sobre o projeto

O `mpyc` oferece cinco componentes, acessíveis por uma CLI única:

| Componente | Descrição | Flag |
|---|---|---|
| Analisador léxico | Gera tokens, incluindo `INDENT`, `DEDENT` e `NEWLINE` | `--lex` |
| Parser descendente recursivo | Guiado por uma GLC não ambígua | `--parse-rd` |
| Parser PEG | Usa a biblioteca `typed-peg` (>= 0.6) | `--parse-peg` |
| Parser LALR | Gerado com o Happy | `--parse-lalr` |
| Verificador de tipos | Análise semântica estática sobre a AST | `--check`, `--check-rd`, `--check-peg`, `--check-lalr` |

Os três parsers devem produzir a **mesma AST**, impressa em árvore ASCII. A CLI não usa um parser como fallback de outro: cada opção executa exclusivamente o componente solicitado. O verificador de tipos é único e recebe a AST de qualquer um dos três parsers. Erros léxicos, sintáticos e semânticos seguem o formato `<arquivo>:<linha>:<coluna>: error: <mensagem>`.

## Requisitos

- GHC e Cabal (ou Stack)
- Happy (gerador de parsers LALR)
- Alex
- Biblioteca `typed-peg` >= 0.6
- Bibliotecas `mtl` e `transformers` (usadas pelo verificador de tipos)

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
| `--check` | Parser RD seguido da verificação de tipos |
| `--check-rd` | Parser RD seguido da verificação de tipos |
| `--check-peg` | Parser PEG seguido da verificação de tipos |
| `--check-lalr` | Parser LALR seguido da verificação de tipos |
| `--help` | Exibe a ajuda |

Nas opções `--check*`, um programa bem tipado não produz saída e termina com código 0. Se houver erros semânticos, todos são impressos em `stderr`, em ordem de posição no código-fonte, e a execução termina com código diferente de zero.

### Exemplos

```bash
cabal run mpyc -- --lex fib.mpy
cabal run mpyc -- --parse-rd mdc.mpy
cabal run mpyc -- --parse-peg busca.mpy
cabal run mpyc -- --parse-lalr pilha.mpy
cabal run mpyc -- --check calc.mpy
cabal run mpyc -- --check-lalr pilha.mpy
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

## Verificação de tipos

O verificador segue o padrão do Capítulo 16 da apostila (TExp, TLine, TWhile e TImp): cada regra formal de tipagem corresponde a uma equação de `tcExp` ou `tcStmt`, as premissas viram chamadas recursivas e os erros são lançados com `throwError`.

A mônada de verificação combina:

- `ReaderT`: ambientes globais imutáveis — classes (Δ), funções (Φ), tipo de retorno esperado (ρret) e se a verificação está dentro de um laço;
- `StateT`: contexto de variáveis (Γ) com escopos aninhados, substituição da inferência e erros acumulados;
- `ExceptT`: interrupção da verificação de um comando com erro.

Cada comando é verificado de forma isolada: quando ocorre um erro, ele é registrado e a verificação continua no comando seguinte. Uma expressão com erro recebe um tipo interno de erro, compatível com qualquer outro, o que evita erros em cascata.

O verificador trata:

- literais, variáveis, operadores aritméticos, relacionais, lógicos e unários (`int` e `float` não são intercambiáveis);
- declarações com e sem anotação, atribuições, atribuições aumentadas, `if`/`elif`/`else`, `while`, `for`, `break`, `continue` e `return`;
- escopo léxico de blocos, shadowing e proibição de declarações duplicadas no mesmo escopo;
- funções registradas antes da verificação dos corpos (recursão e referência mútua), escopo isolado, número e tipo dos argumentos e retorno obrigatório em todos os caminhos;
- lambdas, funções como valores, inferência de tipos e funções polimórficas com variáveis de tipo;
- classes, herança simples, subtipagem, campos e métodos herdados, override com a mesma assinatura, uso de `self` e `__init__` atribuindo todos os campos;
- funções primitivas `print`, `input`, `len`, `append`, `range`, `int`, `float`, `str` e `bool`.

## Testes

Os programas de teste ficam em `test/valid/` e `test/invalid/`. Cada programa inválido possui um arquivo `.err` com a saída esperada em `stderr`.

```bash
cabal test
```

A suíte executa:

- **Válidos (23):** lexer, RD, PEG e LALR são executados; os três parsers precisam aceitar e produzir ASTs estruturalmente idênticas. Os mesmos programas também passam pelo verificador de tipos, que não pode reportar erros.
- **Inválidos léxicos (5) e sintáticos (10):** os três parsers precisam rejeitar e produzir erros idênticos ao arquivo `.err`.
- **Inválidos semânticos (20):** a AST de cada um dos três parsers passa pelo verificador, e a saída precisa coincidir exatamente com o `.err` (arquivo, linha, coluna, mensagem e ordem dos erros).
- **Casos unitários (5):** verificam as regras de `break`, `continue` e `return` fora de contexto diretamente sobre ASTs, já que os parsers rejeitam esses programas antes da verificação de tipos.

Se algum componente falhar, aceitar uma entrada inválida ou produzir uma saída diferente, a suíte falha explicitamente.

## Estrutura do repositório

```text
mpyc-MiniPython_Compiler/
├── app/
│   └── Main.hs                  # CLI: --lex, --parse-*, --check*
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
│   │   │   └── RDSyntax.hs      # AST compartilhada pelos três parsers
│   │   └── peg/                 # Parser PEG (typed-peg)
│   └── frontend/
│       └── TypeCheck/
│           ├── TypeEnv.hs       # Tipos, escopos, assinaturas e formato dos erros
│           ├── ClassEnv.hs      # Classes, herança, campos, métodos e subtipagem
│           └── TypeCheck.hs     # Verificador de tipos (tcExp, tcStmt, funções e classes)
│
├── test/
│   ├── Compare.hs               # Executa e compara lexer, parsers e verificador de tipos
│   ├── valid/                   # Programas .mpy válidos
│   └── invalid/
│       ├── lexical/             # Erros léxicos e arquivos .err
│       ├── syntax/              # Erros sintáticos e arquivos .err
│       └── semantic/            # Erros semânticos e arquivos .err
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
- `src/` separa o que é comum (`AST`, `Token` e `RDSyntax`) do léxico (`lexer_Alex/`), dos três parsers (`parsers/`) e da análise semântica (`frontend/TypeCheck/`).
- Os três parsers geram a mesma AST, então a impressão, o tratamento de erros e o verificador de tipos são compartilhados.
- `test/` separa programas válidos de inválidos. Os inválidos são divididos em `lexical/`, `syntax/` e `semantic/`; cada `.mpy` tem um `.err` com a saída esperada em `stderr`.
- `spec/` guarda as especificações de referência, e `docs/` guarda o relatório.

## Uso de IA generativa

Os prompts utilizados, as respostas obtidas e as modificações feitas estão registrados no relatório e em `docs/ai/`.

## Autores

* Ana Paula Tadim — Ciência da Computação (UFOP)
* Otávio Alves Gomes — Ciência da Computação (UFOP)
