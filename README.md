# mpyc — Compilador MiniPython

**Disciplina:** BCC328 — Construção de Compiladores I  
**Professor:** Rodrigo Ribeiro  
**Trabalho:** Trabalho Prático 1 — Análise Léxica e Sintática

## Sobre o projeto

O `mpyc` oferece quatro componentes, acessíveis por uma CLI única:

| Componente | Descrição | Flag |
|---|---|---|
| Analisador léxico | Gera tokens, incluindo `INDENT`, `DEDENT` e `NEWLINE` | `--lex` |
| Parser descendente recursivo | Guiado por uma GLC não ambígua | `--parse-rd` |
| Parser PEG | Usa a biblioteca `typed-peg` (>= 0.6) | `--parse-peg` |
| Parser LALR | Gerado com o Happy | `--parse-lalr` |

Os três parsers devem produzir a **mesma AST**, impressa em árvore ASCII. A CLI não usa um parser como fallback de outro: cada opção executa exclusivamente o componente solicitado. Erros léxicos e sintáticos seguem o formato `<arquivo>:<linha>:<coluna>: error: <mensagem>`.

## Requisitos

- GHC e Cabal (ou Stack)
- Happy (gerador de parsers LALR)
- Alex
- Biblioteca `typed-peg` >= 0.6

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
| `--help` | Exibe a ajuda |

### Exemplos

```bash
cabal run mpyc -- --lex fib.mpy
cabal run mpyc -- --parse-rd mdc.mpy
cabal run mpyc -- --parse-peg busca.mpy
cabal run mpyc -- --parse-lalr pilha.mpy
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

## Testes

Os programas de teste ficam em `test/valid/` e `test/invalid/`. Cada programa inválido possui um arquivo `.err` com a saída esperada em `stderr`.

```bash
cabal test
```

A suíte executa 35 casos: 20 válidos, 5 inválidos léxicos e 10 inválidos sintáticos. Nos casos válidos, lexer, RD, PEG e LALR são executados; os três parsers precisam aceitar e produzir ASTs estruturalmente idênticas. Nos casos sintáticos inválidos, os três parsers precisam rejeitar e produzir erros idênticos ao arquivo `.err`. Se algum parser falhar, aceitar uma entrada inválida ou produzir uma saída diferente, a suíte falha explicitamente.

Os testes semânticos não fazem parte da suíte atual e não são executados pelo `cabal test`.

## Estrutura do repositório

```text
mpyc-MiniPython_Compiler/
├── app/
│   └── Main.hs                  # CLI: --lex, --parse-rd, --parse-peg, --parse-lalr
│
├── src/
│   ├── AST.hs                   # Conversão da AST para Data.Tree e impressão
│   ├── lexer_Alex/
│   │   ├── Lexer.hs             # Código gerado pelo Alex
│   │   ├── Lexer.x              # Especificação Alex: tokens e INDENT/DEDENT/NEWLINE
│   │   └── Token.hs             # Tipo Token e Position
│   └── parsers/
│       ├── happy/               # Parser LALR gerado pelo Happy
│       ├── mega-parsec/
│       │   ├── RDParser.hs      # Parser descendente recursivo (Megaparsec)
│       │   └── RDSyntax.hs      # AST usada pelo parser descendente recursivo
│       └── peg/                 # Parser PEG (typed-peg)
│
├── test/
│   ├── Compare.hs               # Executa e compara lexer, RD, PEG e LALR
│   ├── valid/                   # Programas .mpy válidos
│   └── invalid/                 # Programas inválidos e arquivos .err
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
- `src/` separa o que é comum (`AST`, `Token` e `RDSyntax`) do léxico (`lexer_Alex/`) e dos três parsers (`parsers/`).
- Os três parsers geram a mesma AST, então a impressão e o tratamento de erros são compartilhados.
- `test/` separa programas válidos de inválidos. Os inválidos são divididos em `lexical/` e `syntax/`; cada `.mpy` tem um `.err` com a saída esperada em `stderr`.
- `spec/` guarda as especificações de referência, e `docs/` guarda o relatório.

## Uso de IA generativa

Os prompts utilizados, as respostas obtidas e as modificações feitas estão registrados no relatório e em `docs/ai/`.

## Autores

* Ana Paula Tadim — Ciência da Computação (UFOP)
* Otávio Alves Gomes — Ciência da Computação (UFOP)
