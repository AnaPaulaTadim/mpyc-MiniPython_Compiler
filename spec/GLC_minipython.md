# Gramática Livre de Contexto — MiniPython

Especificação da GLC usada no Trabalho Prático 1 (BCC328 — Construção de Compiladores I).

## Convenções

- Símbolo inicial: `Programa`.
- Não terminais começam com maiúscula (`Expr`, `Comando`).
- Terminais são tokens do lexer, em minúsculas ou símbolos (`def`, `+`, `NEWLINE`).
- `λ` é a palavra vazia e `|` separa alternativas.

### Terminais

| Terminal | Token do lexer |
|---|---|
| `id` | `TkIdent` |
| `nint`, `nfloat`, `nstr` | `TkIntLit`, `TkFloatLit`, `TkStrLit` |
| `True`, `False` | `TkBoolLit` |
| `None`, `self` | `TkNoneKw`, `TkSelf` |
| `int` `float` `bool` `str` | `TkIntKw` `TkFloatKw` `TkBoolKw` `TkStrKw` |
| `list` | `TkIdent "list"` (não é palavra reservada) |
| `def class lambda pass` | `TkDef TkClass TkLambda TkPass` |
| `if elif else while for in` | `TkIf TkElif TkElse TkWhile TkFor TkIn` |
| `return break continue` | `TkReturn TkBreak TkContinue` |
| `and or not` | `TkAnd TkOr TkNot` |
| `+ - * / // % **` | `TkPlus TkMinus TkStar TkSlash TkDSlash TkPercent TkDStar` |
| `== != < <= > >=` | `TkEqEq TkNeq TkLt TkLe TkGt TkGe` |
| `=` | `TkAssign` |
| `+= -= *= /= //= %=` | `TkPlusEq TkMinusEq TkStarEq TkSlashEq TkDSlashEq TkPercentEq` |
| `( ) [ ] , : . ->` | `TkLParen TkRParen TkLBracket TkRBracket TkComma TkColon TkDot TkArrow` |
| `NEWLINE INDENT DEDENT EOF` | `TkNewline TkIndent TkDedent TkEOF` |

Observações:

- `int`, `float`, `str` e `bool` também são usados como funções de conversão (`int(input())`).
- `print`, `input`, `len`, `range` e `append` são identificadores comuns (`id`).
- `INDENT` e `DEDENT` fazem o papel das chaves `{ }`.

## Estrutura do programa e blocos

```
Programa    → Itens EOF
Itens       → Item Itens | λ
Item        → DefClasse | Comando
Bloco       → NEWLINE INDENT Cmds DEDENT
Cmds        → Comando | Comando Cmds
Comando     → CmdSimples NEWLINE
            | CmdComposto
            | DefFun
```

## Comandos simples

```
CmdSimples  → pass
            | break
            | continue
            | return
            | return Expr
            | id : Tipo = Expr
            | Alvo = Expr
            | Alvo OpAtr Expr
            | Expr

Alvo        → id
            | Posfixo [ Expr ]
            | Posfixo . id

OpAtr       → += | -= | *= | /= | //= | %=
```

## Comandos compostos

```
CmdComposto → if Expr : Bloco Elifs Else
            | while Expr : Bloco
            | for id in Expr : Bloco

Elifs       → elif Expr : Bloco Elifs | λ
Else        → else : Bloco | λ
```

## Funções

```
DefFun      → def id ( Params ) Retorno : Bloco
Params      → ListaParam | λ
ListaParam  → Param | ListaParam , Param
Param       → id | id : Tipo
Retorno     → -> Tipo | λ
```

## Classes

```
DefClasse   → class id Heranca : NEWLINE INDENT CorpoClasse DEDENT
Heranca     → ( id ) | λ
CorpoClasse → Campos Metodos
Campos      → Campo Campos | λ
Campo       → id : Tipo NEWLINE
Metodos     → Metodo Metodos | λ
Metodo      → def id ( self ParamsM ) Retorno : Bloco
ParamsM     → , ListaParam | λ
```

## Tipos

```
Tipo         → int | float | bool | str | None
             | id
             | list [ Tipo ]
             | ( ListaTipoOpt ) -> Tipo
ListaTipoOpt → ListaTipo | λ
ListaTipo    → Tipo | ListaTipo , Tipo
```

## Expressões

```
Expr      → lambda ParamsL : Expr
          | Cond
ParamsL   → ListaId | λ
ListaId   → id | ListaId , id

Cond      → Disj if Disj else Expr
          | Disj
Disj      → Disj or Conj | Conj
Conj      → Conj and Neg | Neg
Neg       → not Neg | Comp
Comp      → Soma OpRel Soma | Soma
OpRel     → == | != | < | <= | > | >=
Soma      → Soma + Termo | Soma - Termo | Termo
Termo     → Termo * Pot | Termo / Pot | Termo // Pot | Termo % Pot | Pot
Pot       → Unario ** Pot | Unario
Unario    → - Unario | Posfixo

Posfixo   → Posfixo ( Args )
          | Posfixo [ Expr ]
          | Posfixo . id
          | Conv ( Args )
          | Primario
Conv      → int | float | str | bool

Primario  → nint | nfloat | nstr | True | False | None
          | id | self
          | ( Expr )
          | [ Args ]

Args      → ListaExpr | λ
ListaExpr → Expr | ListaExpr , Expr
```

## Precedência e associatividade

Do que liga menos ao que liga mais:

| Nível | Não terminal | Operadores | Associatividade |
|---|---|---|---|
| 1 | `Expr` | `lambda` | — |
| 2 | `Cond` | `e1 if c else e2` | direita |
| 3 | `Disj` | `or` | esquerda |
| 4 | `Conj` | `and` | esquerda |
| 5 | `Neg` | `not` | prefixo |
| 6 | `Comp` | `== != < <= > >=` | não associativa |
| 7 | `Soma` | `+ -` | esquerda |
| 8 | `Termo` | `* / // %` | esquerda |
| 9 | `Pot` | `**` | direita |
| 10 | `Unario` | `-` (unário) | prefixo |
| 11 | `Posfixo` | `f(...)` `x[...]` `x.campo` | esquerda |
| 12 | `Primario` | literais, `id`, `self`, `( ... )`, `[ ... ]` | — |