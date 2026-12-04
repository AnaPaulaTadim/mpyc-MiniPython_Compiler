# Declaração de uso de IA

**Modelos usados:** Claude Sonnet 5.5 (Anthropic) e Gemini 3 Pro (Google).

Nem todo uso está listado, só os que ajudam a entender como o projeto foi feito. Os prompts abaixo são resumos reconstruídos a partir do histórico das conversas, não transcrições literais.

---

## 1. Formatação do relatório

**Modelo:** Gemini 3 Pro

> Reorganize o texto do relatório em LaTeX: padronize a formatação das palavras, monte as tabelas e sugira remoção ou erros textuais repetitivos ou desnecessários para preenchimento das 6 páginas.

**Ação:** devolveu o texto reformatado, com tabelas e cortes para preenchimento. Foi usado só na apresentação do relatório.

---

## 2. Indentação no lexer

**Modelo:** Claude Sonnet 5.5

> Como posso tratar a tabulação e verificar a indentação no lexer do Alex para gerar `INDENT`, `DEDENT` e `NEWLINE`, conforme a seção 4.5 da especificação?

**Ação:** sugeriu a abordagem do algoritmo da especificação: uma pilha com os níveis de indentação abertos, tabs contados até o próximo múltiplo de 8, `INDENT` quando o nível aumenta, um `DEDENT` para cada nível fechado e erro quando o nível não está na pilha. Também sugeriu ignorar linhas em branco, comentários e quebras de linha dentro de parênteses e colchetes.

---

## 3. Análise e verificação do parser descendente recursivo

**Modelo:** Claude Sonnet 5.5

> Analise e verifique se o código do parser com Megaparsec feito por nós está correto ou se falta algum recurso, conforme a especificação e o que foi visto na disciplina.

**Ação:** devolveu a análise do código: como a GLC virou funções, o tratamento da recursão à esquerda (`postfixP`), o papel do `makeExprParser` e do `try`. Também apontou recursos que o grupo tinha esquecido ou deixado incompletos: erros sem posição, `return` e `break` fora de contexto aceitos, e o tipo da anotação guardado como `String`.

---

## 4. Revisão da GLC

**Modelo:** Claude Sonnet 5.5

> Verifique se a GLC que escrevemos está correta e sugira produções que esquecemos ou que dariam erro.

**Ação:** a GLC foi feita por nós, antes do parser, usando sugestões da IA. Ela conferiu a gramática e sugeriu produções que tínhamos esquecido ou que causariam erro, e as sugestões aceitas entraram na versão final.

---

## 5. Parser LALR

**Modelo:** Claude Sonnet 5.5

> Escreva a gramática do Happy a partir da GLC, com `%left`, `%right` e `%nonassoc`, usando os tokens `INDENT` e `DEDENT` do lexer, e resolva os conflitos shift/reduce.

**Ação:** gerou a maior parte do `LALR.y`: precedências, produções que montam a mesma AST e a integração com o lexer do Alex (monad Alex, tokens pendentes de `INDENT`/`DEDENT`).

---

## 6. Testes de integração

**Modelo:** Claude Sonnet 5.5

> Crie um arquivo de testes que rode o lexer e os parsers nos exemplos, compare as saídas de erro com os `.err` e compare as ASTs de RD, PEG e LALR.

**Ação:** gerou o `test/Compare.hs` (executado com `cabal test`) e o script `test/compare_rd_peg.sh`.

---

## 7. Expressão regular para números em notação exponencial

**Modelo:** Claude Sonnet 5.5

> Preciso construir uma expressão regular para reconhecer números em notação exponencial na linguagem MiniPython. Considere que o número pode ter uma parte inteira ou decimal, seguida opcionalmente pelo caractere `e` ou `E`, com sinal positivo ou negativo e os dígitos do expoente. Como posso construir essa expressão regular e quais exemplos de números ela deve reconhecer ou rejeitar?

**Ação:** a IA auxiliou na construção e compreensão da expressão regular para reconhecer números em notação exponencial, considerando as diferentes possibilidades de escrita, como o uso de `e` ou `E`, sinais no expoente e parte decimal.

---

## 8. Construção do parser de expressões e definição de precedência

**Modelo:** Claude Sonnet 5.5

> Estamos implementando o parser da linguagem MiniPython com Megaparsec. Como podemos construir o parser de expressões utilizando `makeExprParser`, respeitando os níveis de precedência e a associatividade dos operadores definidos na gramática? Explique como organizar a tabela de operadores e como testar se expressões como `1 + 2 * 3` são interpretadas corretamente.

**Ação:** a IA auxiliou na organização da tabela de operadores do `makeExprParser`, explicando como definir os níveis de precedência e a associatividade. Também ajudou a testar expressões para verificar se operações de maior precedência eram avaliadas antes das demais.

---

## 9. Integração do lexer Alex com o parser Megaparsec

**Modelo:** Claude Sonnet 5.5

> Estamos tentando integrar o lexer desenvolvido com Alex ao parser feito com Megaparsec, mas estamos encontrando erros relacionados ao tipo `Token`, ao `Operator Parser` e às restrições de tipos exigidas pelo parser. Como devemos definir os tipos e imports para que o Megaparsec consiga trabalhar com a lista de tokens produzida pelo lexer? Explique também como tratar os erros de compilação relacionados a `Ord Token` e `VisualStream [Token]`.

**Ação:** a IA auxiliou na identificação e correção de incompatibilidades entre os tipos utilizados pelo lexer e pelo Megaparsec. Foram discutidos conflitos entre nomes de tipos, restrições de instâncias como `Ord` e `VisualStream`, além da integração correta da função `lexer` com o parser.
