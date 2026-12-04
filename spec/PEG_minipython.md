# PEG da MiniPython (typed-peg)

Entrada do PEG: os tokens do lexer, escritos como texto, cada token seguido de um espaço
(`if `, `: `, `NEWLINE `). Identificadores viram `ID ` (o identificador `list` vira `list `);
literais viram `INT `, `FLT `, `STR `, `TRUE `, `FALSE `; `INDENT `, `DEDENT ` e `NEWLINE `
vêm do lexer. `p:@` captura o deslocamento do próximo token (posição e valor ficam na tabela
`TokTable`). O fim do texto faz o papel do EOF (`!.`).

Decisões: recursão à esquerda da GLC vira repetição (`*`) com fold à esquerda nas ações;
`<`-não-associativo e `**` usam `?`; escolha ordenada resolve a ambiguidade; o espaço final de
cada terminal impede que `in ` case com `int `.

```
  %name   pegProgram
  %stream String
  %param  tbl :: TokTable
  %start  program

  program :: [StmtT]
    <- ss:item* !. { ss }

  item :: StmtT
    <- c:classDef
     / s:command

  command :: StmtT
    <- f:funcDef
     / c:compound
     / s:simple "NEWLINE "

  compound :: StmtT
    <- i:ifStmt
     / w:whileStmt
     / f:forStmt

  block :: [StmtT]
    <- "NEWLINE " "INDENT " cs:command+ "DEDENT "

  ifStmt :: StmtT
    <- p:@ "if " c:expr ": " b:block es:elifClause* e:elseClause? { mkIf tbl p c b es e }

  elifClause :: ElifT
    <- "elif " c:expr ": " b:block { mkElif c b }

  elseClause :: [StmtT]
    <- "else " ": " b:block

  whileStmt :: StmtT
    <- p:@ "while " c:expr ": " b:block { mkWhile tbl p c b }

  forStmt :: StmtT
    <- p:@ "for " v:ident "in " it:expr ": " b:block { mkFor tbl p v it b }

  simple :: StmtT
    <- a:annAssign
     / t:postfix p:@ o:augOp v:expr { mkAug tbl t p o v }
     / t:postfix p:@ "= " v:expr { mkAssign tbl t p v }
     / p:@ "pass " { mkPass tbl p }
     / p:@ "break " { mkBreak tbl p }
     / p:@ "continue " { mkContinue tbl p }
     / p:@ "return " e:expr? { mkReturn tbl p e }
     / e:expr { mkExprStmt e }

  annAssign :: StmtT
    <- p:@ n:ident ": " t:typ "= " v:expr { mkAnn tbl p n t v }

  augOp :: OpT
    <- "+= " { kAddAssign }
     / "-= " { kSubAssign }
     / "*= " { kMulAssign }
     / "/= " { kDivAssign }
     / "//= " { kFloorDivAssign }
     / "%= " { kModAssign }

  funcDef :: StmtT
    <- p:@ "def " n:ident "( " ps:params ") " r:retType? ": " b:block { mkFunc tbl p n ps r b }

  retType :: TypeT
    <- "-> " t:typ

  params :: [ParamT]
    <- m:paramList? { orEmpty m }

  paramList :: [ParamT]
    <- a:param bs:(", " b:param)* { mkCons a bs }

  param :: ParamT
    <- p:@ n:ident t:paramType? { mkParam tbl p n t }

  paramType :: TypeT
    <- ": " t:typ

  classDef :: StmtT
    <- p:@ "class " n:ident h:heranca? ": " "NEWLINE " "INDENT " ms:classBody "DEDENT " { mkClass tbl p n h ms }

  heranca :: NameT
    <- "( " n:ident ") "

  classBody :: [MemberT]
    <- fs:field+ ms:method* { mkAppend fs ms }
     / ms:method+
     / "pass " "NEWLINE " { noMembers }

  field :: MemberT
    <- p:@ n:ident ": " t:typ "NEWLINE " { mkField tbl p n t }

  method :: MemberT
    <- p:@ "def " n:ident "( " q:@ "self " r:selfRest? ") " t:retType? ": " b:block { mkMethod tbl p n q r t b }

  selfRest :: [ParamT]
    <- ", " ps:params

  typ :: TypeT
    <- "int " { tInt }
     / "float " { tFloat }
     / "bool " { tBool }
     / "str " { tStr }
     / "None " { tNone }
     / l:listType
     / f:fnType
     / n:namedType

  listType :: TypeT
    <- "list " "[ " t:typ "] " { mkListT t }

  fnType :: TypeT
    <- "( " ps:typeList ") " "-> " r:typ { mkFnT ps r }

  typeList :: [TypeT]
    <- m:typeNE? { orEmpty m }

  typeNE :: [TypeT]
    <- a:typ bs:(", " b:typ)* { mkCons a bs }

  namedType :: TypeT
    <- n:ident { mkNamedT n }

  expr :: ExprT
    <- l:lambda
     / c:cond

  lambda :: ExprT
    <- p:@ "lambda " ps:lamParams ": " b:expr { mkLambda tbl p ps b }

  lamParams :: [NameT]
    <- m:nameList? { orEmpty m }

  nameList :: [NameT]
    <- n:ident ns:(", " m2:ident)* { mkCons n ns }

  cond :: ExprT
    <- y:disj t:condTail? { mkCond tbl y t }

  condTail :: CondTailT
    <- p:@ "if " c:disj "else " n:expr { mkTail p c n }

  disj :: ExprT
    <- c:conj ts:disjTail* { mkChain tbl c ts }

  disjTail :: ChainItem
    <- p:@ o:orOp u:conj { mkItem p o u }

  conj :: ExprT
    <- n:neg ts:conjTail* { mkChain tbl n ts }

  conjTail :: ChainItem
    <- p:@ o:andOp u:neg { mkItem p o u }

  neg :: ExprT
    <- p:@ "not " e:neg { mkNot tbl p e }
     / c:comp

  comp :: ExprT
    <- a:soma r:compTail? { mkBinOpt tbl a r }

  compTail :: ChainItem
    <- p:@ o:relOp b:soma { mkItem p o b }

  soma :: ExprT
    <- t:termo ts:somaTail* { mkChain tbl t ts }

  somaTail :: ChainItem
    <- p:@ o:addOp u:termo { mkItem p o u }

  termo :: ExprT
    <- f:pot ts:termoTail* { mkChain tbl f ts }

  termoTail :: ChainItem
    <- p:@ o:mulOp u:pot { mkItem p o u }

  pot :: ExprT
    <- u:unario r:potTail? { mkBinOpt tbl u r }

  potTail :: ChainItem
    <- p:@ "** " e:pot { mkItem p kPow e }

  unario :: ExprT
    <- p:@ "- " e:unario { mkNeg tbl p e }
     / p:@ "+ " e:unario { mkPlus tbl p e }
     / x:postfix

  postfix :: ExprT
    <- a:primary ss:suffix* { mkPostfix a ss }

  suffix :: SuffixT
    <- "( " xs:args ") " { sufCall xs }
     / "[ " i:expr "] " { sufIndex i }
     / ". " n:ident { sufAttr n }

  primary :: ExprT
    <- p:@ k:convName "( " xs:args ") " { mkConv tbl p k xs }
     / "( " e:expr ") "
     / p:@ "[ " xs:args "] " { mkListE tbl p xs }
     / p:@ "FLT " { mkFloat tbl p }
     / p:@ "INT " { mkInt tbl p }
     / p:@ "TRUE " { mkTrue tbl p }
     / p:@ "FALSE " { mkFalse tbl p }
     / p:@ "STR " { mkString tbl p }
     / p:@ "None " { mkNone tbl p }
     / p:@ "self " { mkSelf tbl p }
     / n:ident { mkVar n }

  convName :: String
    <- "int " { nmInt }
     / "float " { nmFloat }
     / "str " { nmStr }
     / "bool " { nmBool }

  args :: [ExprT]
    <- m:argList? { orEmpty m }

  argList :: [ExprT]
    <- a:expr bs:(", " b:expr)* { mkCons a bs }

  orOp :: OpT
    <- "or " { kOr }

  andOp :: OpT
    <- "and " { kAnd }

  relOp :: OpT
    <- "== " { kEq }
     / "!= " { kNeq }
     / "<= " { kLe }
     / ">= " { kGe }
     / "< " { kLt }
     / "> " { kGt }

  addOp :: OpT
    <- "+ " { kAdd }
     / "- " { kSub }

  mulOp :: OpT
    <- "* " { kMul }
     / "/ " { kDiv }
     / "// " { kFloorDiv }
     / "% " { kMod }

  ident :: NameT
    <- p:@ ("ID " / "list ") { mkName tbl p }
```
