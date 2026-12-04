-- | Funções auxiliares do parser PEG
--
-- O typed-peg trabalha sobre caracteres (PEG.Stream: String, Text, ByteString).
-- Como o lexer (Alex) já produz INDENT/DEDENT/NEWLINE, o parser PEG recebe a
-- lista de tokens "renderizada" como texto: cada token vira uma palavra fixa
-- seguida de um espaço (veja 'mnemonic').  Os valores que o texto não carrega
-- (nome de identificador, valor de literal, posição) ficam numa tabela
-- indexada pelo deslocamento (offset) do token no texto: 'TokTable'
--
-- As ações semânticas da gramática (PEGGrammar) só chamam funções deste módulo,
-- uma aplicação por ação, e todas constroem exatamente os mesmos nós (e as mesmas
-- posições) que o RDParser constrói
module PEGActions where

import qualified Data.IntMap.Strict as IM
import Data.Maybe (fromMaybe)

import RDParser (exprPos)
import RDSyntax
import Token

--------------------------------------------------------------------------
-- Sinônimos usados nas anotações de tipo das regras da gramática
--------------------------------------------------------------------------

type ExprT     = Expr
type StmtT     = Stmt
type ParamT    = Param
type TypeT     = Type
type MemberT   = ClassMember
type OpT       = BinOp
type NameT     = (Position, String)
type ChainItem = (Int, OpT, ExprT)
type CondTailT = (Int, ExprT, ExprT)
type ElifT     = (ExprT, [StmtT])

data SuffixT
    = SufCall [ExprT]
    | SufIndex ExprT
    | SufAttr NameT

--------------------------------------------------------------------------
-- Tokens -> texto + tabela
--------------------------------------------------------------------------

data TokTable = TokTable
    { ttTokens :: IM.IntMap Token  -- ^ offset do início do token -> token
    , ttLast   :: Maybe Token      -- ^ último token (erros no fim do arquivo)
    }

-- | Palavra que representa cada token no texto lido pelo PEG.  Todas terminam
-- em espaço, de modo que um literal como "in " nunca casa com o começo de "int ".
-- Identificadores viram "ID "; o identificador @list@ (não é palavra reservada)
-- vira "list " para que a gramática distinga o tipo @list[T]@
mnemonic :: Lexeme -> String
mnemonic lx = case lx of
    TkPlus      -> "+ "
    TkMinus     -> "- "
    TkStar      -> "* "
    TkSlash     -> "/ "
    TkPercent   -> "% "
    TkEOF       -> ""
    TkDSlash    -> "// "
    TkDStar     -> "** "
    TkEqEq      -> "== "
    TkNeq       -> "!= "
    TkLt        -> "< "
    TkLe        -> "<= "
    TkGt        -> "> "
    TkGe        -> ">= "
    TkAssign    -> "= "
    TkPlusEq    -> "+= "
    TkMinusEq   -> "-= "
    TkStarEq    -> "*= "
    TkSlashEq   -> "/= "
    TkDSlashEq  -> "//= "
    TkPercentEq -> "%= "
    TkLParen    -> "( "
    TkRParen    -> ") "
    TkLBracket  -> "[ "
    TkRBracket  -> "] "
    TkComma     -> ", "
    TkColon     -> ": "
    TkDot       -> ". "
    TkArrow     -> "-> "
    TkIntLit _  -> "INT "
    TkFloatLit _ -> "FLT "
    TkIdent n   -> if n == "list" then "list " else "ID "
    TkAnd       -> "and "
    TkBreak     -> "break "
    TkBoolKw    -> "bool "
    TkClass     -> "class "
    TkContinue  -> "continue "
    TkDef       -> "def "
    TkElif      -> "elif "
    TkElse      -> "else "
    TkFloatKw   -> "float "
    TkFor       -> "for "
    TkIf        -> "if "
    TkIn        -> "in "
    TkIntKw     -> "int "
    TkLambda    -> "lambda "
    TkNoneKw    -> "None "
    TkNot       -> "not "
    TkOr        -> "or "
    TkPass      -> "pass "
    TkReturn    -> "return "
    TkSelf      -> "self "
    TkStrKw     -> "str "
    TkWhile     -> "while "
    TkBoolLit b -> if b then "TRUE " else "FALSE "
    TkStrLit _  -> "STR "
    TkNewline   -> "NEWLINE "
    TkIndent    -> "INDENT "
    TkDedent    -> "DEDENT "

-- | Texto para o PEG e a tabela offset -> token.  O TkEOF não é renderizado:
-- o fim do texto faz o papel dele (@!.@ no fim da regra inicial)
renderTokens :: [Token] -> (String, TokTable)
renderTokens ts = (concat pieces, TokTable table lastTok)
  where
    real    = filter ((/= TkEOF) . tokenLexeme) ts
    pieces  = map (mnemonic . tokenLexeme) real
    offsets = scanl (+) 0 (map length pieces)
    table   = IM.fromList (zip offsets real)
    lastTok = if null real then Nothing else Just (last real)

tokenAt :: TokTable -> Int -> Maybe Token
tokenAt tbl off = IM.lookup off (ttTokens tbl)

posAt :: TokTable -> Int -> Position
posAt tbl off = case tokenAt tbl off of
    Just (Token pos _) -> pos
    Nothing            -> Position 0 0

nameAt :: TokTable -> Int -> String
nameAt tbl off = case tokenAt tbl off of
    Just (Token _ (TkIdent n)) -> n
    _                          -> ""

intAt :: TokTable -> Int -> Int
intAt tbl off = case tokenAt tbl off of
    Just (Token _ (TkIntLit n)) -> n
    _                           -> 0

floatAt :: TokTable -> Int -> Double
floatAt tbl off = case tokenAt tbl off of
    Just (Token _ (TkFloatLit d)) -> d
    _                             -> 0

strAt :: TokTable -> Int -> String
strAt tbl off = case tokenAt tbl off of
    Just (Token _ (TkStrLit s)) -> s
    _                           -> ""

--------------------------------------------------------------------------
-- Erro sintático: posição mais à direita em que o reconhecimento falhou
--------------------------------------------------------------------------

describeLexeme :: Lexeme -> String
describeLexeme lx = case lx of
    TkNewline    -> "NEWLINE"
    TkIndent     -> "INDENT"
    TkDedent     -> "DEDENT"
    TkEOF        -> "end of file"
    TkIdent n    -> quote n
    TkIntLit n   -> quote (show n)
    TkFloatLit d -> quote (show d)
    TkStrLit s   -> show s
    TkBoolLit b  -> quote (show b)
    _            -> quote (trim (mnemonic lx))
  where
    quote s = "'" ++ s ++ "'"
    trim    = reverse . dropWhile (== ' ') . reverse

-- | @arquivo:linha:coluna: error: mensagem@ para o deslocamento em que o PEG
-- falhou (o typed-peg informa o ponto mais distante alcançado por qualquer
-- parte da gramática, não onde a expressão inicial desistiu)
syntaxError :: FilePath -> TokTable -> Int -> String
syntaxError file tbl off =
    file ++ ":" ++ show (line pos) ++ ":" ++ show (column pos)
         ++ ": error: " ++ expectedMessage previous what
  where
    (pos, what) = case tokenAt tbl off of
        Just (Token p lx) -> (p, describeLexeme lx)
        Nothing -> case ttLast tbl of
            Just (Token p _) -> (p, "end of file")
            Nothing          -> (Position 1 1, "end of file")
    previous = fmap (tokenLexeme . snd) (IM.lookupLT off (ttTokens tbl))

expectedMessage :: Maybe Lexeme -> String -> String
expectedMessage previousToken actual
    | actual == "NEWLINE" && previousToken == Just TkPlus = "expected expression, got NEWLINE"
    | actual == "','" && previousToken == Just TkComma = "expected expression, got ','"
    | actual == "'elif'" = "expected expression, got 'elif'"
    | actual == "'int'" && previousToken == Just TkRParen = "expected ':', got 'int'"
    | actual == "NEWLINE" = "expected ':', got NEWLINE"
    | actual == "'f'" && previousToken == Just TkNewline = "expected INDENT (indented block), got 'f'"
    | otherwise = "unexpected " ++ actual

--------------------------------------------------------------------------
-- Ações genéricas
--------------------------------------------------------------------------

orEmpty :: Maybe [a] -> [a]
orEmpty = fromMaybe []

mkCons :: a -> [a] -> [a]
mkCons = (:)

mkAppend :: [a] -> [a] -> [a]
mkAppend = (++)

--------------------------------------------------------------------------
-- Constantes (operadores e nomes de conversão)
--------------------------------------------------------------------------

kAdd, kSub, kMul, kDiv, kFloorDiv, kMod, kPow :: OpT
kAdd = Add
kSub = Sub
kMul = Mul
kDiv = Div
kFloorDiv = FloorDiv
kMod = Mod
kPow = Pow

kEq, kNeq, kLt, kLe, kGt, kGe, kAnd, kOr :: OpT
kEq = Eq
kNeq = Neq
kLt = Lt
kLe = Le
kGt = Gt
kGe = Ge
kAnd = And
kOr = Or

kAddAssign, kSubAssign, kMulAssign, kDivAssign, kFloorDivAssign, kModAssign :: OpT
kAddAssign = AddAssign
kSubAssign = SubAssign
kMulAssign = MulAssign
kDivAssign = DivAssign
kFloorDivAssign = FloorDivAssign
kModAssign = ModAssign

nmInt, nmFloat, nmStr, nmBool :: String
nmInt = "int"
nmFloat = "float"
nmStr = "str"
nmBool = "bool"

tInt, tFloat, tBool, tStr, tNone :: TypeT
tInt = TInt
tFloat = TFloat
tBool = TBool
tStr = TStr
tNone = TNone

noMembers :: [MemberT]
noMembers = []

--------------------------------------------------------------------------
-- Expressões (mesmas posições do RDParser)
--------------------------------------------------------------------------

mkName :: TokTable -> Int -> NameT
mkName tbl p = (posAt tbl p, nameAt tbl p)

mkVar :: NameT -> ExprT
mkVar (pos, n) = EVar pos n

mkInt :: TokTable -> Int -> ExprT
mkInt tbl p = EInt (posAt tbl p) (intAt tbl p)

mkFloat :: TokTable -> Int -> ExprT
mkFloat tbl p = EFloat (posAt tbl p) (floatAt tbl p)

mkString :: TokTable -> Int -> ExprT
mkString tbl p = EString (posAt tbl p) (strAt tbl p)

mkTrue :: TokTable -> Int -> ExprT
mkTrue tbl p = EBool (posAt tbl p) True

mkFalse :: TokTable -> Int -> ExprT
mkFalse tbl p = EBool (posAt tbl p) False

mkNone :: TokTable -> Int -> ExprT
mkNone tbl p = ENone (posAt tbl p)

mkSelf :: TokTable -> Int -> ExprT
mkSelf tbl p = EVar (posAt tbl p) "self"

-- | int(...), float(...), str(...), bool(...): chamada de uma variável
mkConv :: TokTable -> Int -> String -> [ExprT] -> ExprT
mkConv tbl p nome args = ECall pos (EVar pos nome) args
  where pos = posAt tbl p

mkListE :: TokTable -> Int -> [ExprT] -> ExprT
mkListE tbl p = EList (posAt tbl p)

mkNot :: TokTable -> Int -> ExprT -> ExprT
mkNot tbl p = EUnaryOp (posAt tbl p) Not

mkNeg :: TokTable -> Int -> ExprT -> ExprT
mkNeg tbl p = EUnaryOp (posAt tbl p) Neg

mkPlus :: TokTable -> Int -> ExprT -> ExprT
mkPlus tbl p = EUnaryOp (posAt tbl p) Pos

-- | (posição do operador, operador, operando direito)
mkItem :: Int -> OpT -> ExprT -> ChainItem
mkItem p o e = (p, o, e)

-- | Cadeia associativa à esquerda: operando (op operando)*
mkChain :: TokTable -> ExprT -> [ChainItem] -> ExprT
mkChain tbl = foldl (\l (p, o, r) -> EBinOp (posAt tbl p) o l r)

-- | Operando com no máximo um operador (comparação, não associativa; **)
mkBinOpt :: TokTable -> ExprT -> Maybe ChainItem -> ExprT
mkBinOpt _ l Nothing = l
mkBinOpt tbl l (Just (p, o, r)) = EBinOp (posAt tbl p) o l r

mkTail :: Int -> ExprT -> ExprT -> CondTailT
mkTail p c n = (p, c, n)

mkCond :: TokTable -> ExprT -> Maybe CondTailT -> ExprT
mkCond _ yes Nothing = yes
mkCond tbl yes (Just (p, c, n)) = EConditional (posAt tbl p) yes c n

mkLambda :: TokTable -> Int -> [NameT] -> ExprT -> ExprT
mkLambda tbl p ps = ELambda (posAt tbl p) (map snd ps)

sufCall :: [ExprT] -> SuffixT
sufCall = SufCall

sufIndex :: ExprT -> SuffixT
sufIndex = SufIndex

sufAttr :: NameT -> SuffixT
sufAttr = SufAttr

-- | Sufixos encadeados à esquerda: f(x)[i].campo
mkPostfix :: ExprT -> [SuffixT] -> ExprT
mkPostfix = foldl step
  where
    step e (SufCall args)     = ECall (exprPos e) e args
    step e (SufIndex i)       = EIndex (exprPos e) e i
    step e (SufAttr (_, nom)) = EAttribute (exprPos e) e nom

--------------------------------------------------------------------------
-- Comandos
--------------------------------------------------------------------------

mkAnn :: TokTable -> Int -> NameT -> TypeT -> ExprT -> StmtT
mkAnn tbl p (_, nom) typ = SAnnAssign (posAt tbl p) nom typ

mkAug :: TokTable -> ExprT -> Int -> OpT -> ExprT -> StmtT
mkAug tbl target p o v = SAugAssign (posAt tbl p) target o v

mkAssign :: TokTable -> ExprT -> Int -> ExprT -> StmtT
mkAssign tbl target p v = SAssign (posAt tbl p) target v

mkPass :: TokTable -> Int -> StmtT
mkPass tbl p = SPass (posAt tbl p)

mkBreak :: TokTable -> Int -> StmtT
mkBreak tbl p = SBreak (posAt tbl p)

mkContinue :: TokTable -> Int -> StmtT
mkContinue tbl p = SContinue (posAt tbl p)

mkReturn :: TokTable -> Int -> Maybe ExprT -> StmtT
mkReturn tbl p = SReturn (posAt tbl p)

mkExprStmt :: ExprT -> StmtT
mkExprStmt e = SExpr (exprPos e) e

mkIf :: TokTable -> Int -> ExprT -> [StmtT] -> [ElifT] -> Maybe [StmtT] -> StmtT
mkIf tbl p = SIf (posAt tbl p)

mkElif :: ExprT -> [StmtT] -> ElifT
mkElif c b = (c, b)

mkWhile :: TokTable -> Int -> ExprT -> [StmtT] -> StmtT
mkWhile tbl p = SWhile (posAt tbl p)

mkFor :: TokTable -> Int -> NameT -> ExprT -> [StmtT] -> StmtT
mkFor tbl p (_, nom) = SFor (posAt tbl p) nom

mkParam :: TokTable -> Int -> NameT -> Maybe TypeT -> ParamT
mkParam tbl p (_, nom) = Param (posAt tbl p) nom

mkFunc :: TokTable -> Int -> NameT -> [ParamT] -> Maybe TypeT -> [StmtT] -> StmtT
mkFunc tbl p (_, nom) = SFunction (posAt tbl p) nom

-- | def nome(self, ...) dentro de uma classe; @q@ é o deslocamento do 'self'
mkMethod :: TokTable -> Int -> NameT -> Int -> Maybe [ParamT] -> Maybe TypeT
         -> [StmtT] -> MemberT
mkMethod tbl p (_, nom) q rest ret body =
    CMethod (SFunction (posAt tbl p) nom (selfParam : fromMaybe [] rest) ret body)
  where
    selfParam = Param (posAt tbl q) "self" Nothing

mkField :: TokTable -> Int -> NameT -> TypeT -> MemberT
mkField tbl p (_, nom) = CField (posAt tbl p) nom

mkClass :: TokTable -> Int -> NameT -> Maybe NameT -> [MemberT] -> StmtT
mkClass tbl p (_, nom) heranca = SClass (posAt tbl p) nom (fmap snd heranca)

--------------------------------------------------------------------------
-- Tipos
--------------------------------------------------------------------------

mkListT :: TypeT -> TypeT
mkListT = TList

mkFnT :: [TypeT] -> TypeT -> TypeT
mkFnT = TFunction

mkNamedT :: NameT -> TypeT
mkNamedT (_, nom) = TNamed nom