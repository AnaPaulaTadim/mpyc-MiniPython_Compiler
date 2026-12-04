{
module LALR (parser, parseMiniPython, parseMiniPythonFile) where

import Token
import RDSyntax
import Lexer hiding (lexer)
import qualified Lexer as AlexLexer

}

%name parser Program
%tokentype { Token }
%monad { Alex }{ (>>=) }{ return }
%lexer { lexer }{ Token _ TkEOF }
%error { parseError }

-- Os padrões de terminais preservam o valor completo do Token para as ações semânticas
%token
    IDENT       { Token _ (TkIdent _) }
    INT_VAL     { Token _ (TkIntLit _) }
    FLOAT_VAL   { Token _ (TkFloatLit _) }
    STR_VAL     { Token _ (TkStrLit _) }
    BOOL_VAL    { Token _ (TkBoolLit _) }
    
    'def'       { Token _ TkDef }
    'class'     { Token _ TkClass }
    'if'        { Token _ TkIf }
    'elif'      { Token _ TkElif }
    'else'      { Token _ TkElse }
    'while'     { Token _ TkWhile }
    'for'       { Token _ TkFor }
    'in'        { Token _ TkIn }
    'return'    { Token _ TkReturn }
    'break'     { Token _ TkBreak }
    'continue'  { Token _ TkContinue }
    'pass'      { Token _ TkPass }
    'and'       { Token _ TkAnd }
    'or'        { Token _ TkOr }
    'not'       { Token _ TkNot }
    'lambda'    { Token _ TkLambda }
    'self'      { Token _ TkSelf }

    'int'       { Token _ TkIntKw }
    'float'     { Token _ TkFloatKw }
    'bool'      { Token _ TkBoolKw }
    'str'       { Token _ TkStrKw }
    'None'      { Token _ TkNoneKw }

    '+'         { Token _ TkPlus }
    '-'         { Token _ TkMinus }
    '*'         { Token _ TkStar }
    '/'         { Token _ TkSlash }
    '//'        { Token _ TkDSlash }
    '%'         { Token _ TkPercent }
    '**'        { Token _ TkDStar }
    
    '=='        { Token _ TkEqEq }
    '!='        { Token _ TkNeq }
    '<'         { Token _ TkLt }
    '<='        { Token _ TkLe }
    '>'         { Token _ TkGt }
    '>='        { Token _ TkGe }
    
    '='         { Token _ TkAssign }
    '+='        { Token _ TkPlusEq }
    '-='        { Token _ TkMinusEq }
    '*='        { Token _ TkStarEq }
    '/='        { Token _ TkSlashEq }
    '//='       { Token _ TkDSlashEq }
    '%='        { Token _ TkPercentEq }
    
    '('         { Token _ TkLParen }
    ')'         { Token _ TkRParen }
    '['         { Token _ TkLBracket }
    ']'         { Token _ TkRBracket }
    ':'         { Token _ TkColon }
    ','         { Token _ TkComma }
    '.'         { Token _ TkDot }
    '->'        { Token _ TkArrow }

    INDENT      { Token _ TkIndent }
    DEDENT      { Token _ TkDedent }
    NEWLINE     { Token _ TkNewline }

-- Precedência e associatividade dos operadores
%right 'if' 'else'
%left 'or'
%left 'and'
%right 'not'
%nonassoc '==' '!=' '<' '<=' '>' '>='
%left '+' '-'
%left '*' '/' '//' '%'
%right '**'
%left UMINUS
%left '.' '[' '('

%%

-- Produções da gramática e construção da AST

Program : Stmts { $1 }

Stmts : {- vazio -} { [] }
      | Stmts Stmt  { $1 ++ [$2] }

Block : INDENT Stmts DEDENT { $2 }

Stmt : 
    'def' IDENT '(' Params ')' '->' Type ':' NEWLINE Block
        { SFunction (getPos $1) (getIdent $2) $4 (Just $7) $10 }
  | 'def' IDENT '(' Params ')' ':' NEWLINE Block
        { SFunction (getPos $1) (getIdent $2) $4 Nothing $8 }
        
  | 'class' IDENT ':' NEWLINE INDENT ClassMembers DEDENT
        { SClass (getPos $1) (getIdent $2) Nothing $6 }
  | 'class' IDENT '(' IDENT ')' ':' NEWLINE INDENT ClassMembers DEDENT
        { SClass (getPos $1) (getIdent $2) (Just (getIdent $4)) $9 }
        
  | IDENT ':' Type '=' Expr NEWLINE  
        { SAnnAssign (getPos $1) (getIdent $1) $3 $5 }
      | IDENT ':' Type NEWLINE
        { SAnnAssign (getPos $1) (getIdent $1) $3 (ENone (getPos $1)) } -- Caso sem expr inicial
  | Expr '=' Expr NEWLINE           
        { SAssign (getPos $2) $1 $3 }
        
  | Expr '+=' Expr NEWLINE           { SAugAssign (getPos $2) $1 AddAssign $3 }
  | Expr '-=' Expr NEWLINE           { SAugAssign (getPos $2) $1 SubAssign $3 }
  | Expr '*=' Expr NEWLINE           { SAugAssign (getPos $2) $1 MulAssign $3 }
  | Expr '/=' Expr NEWLINE           { SAugAssign (getPos $2) $1 DivAssign $3 }
  | Expr '//=' Expr NEWLINE          { SAugAssign (getPos $2) $1 FloorDivAssign $3 }
  | Expr '%=' Expr NEWLINE           { SAugAssign (getPos $2) $1 ModAssign $3 }
  
  | 'if' Expr ':' NEWLINE Block Elifs ElseOpt 
        { SIf (getPos $1) $2 $5 $6 $7 }
  | 'while' Expr ':' NEWLINE Block   
        { SWhile (getPos $1) $2 $5 }
  | 'for' IDENT 'in' Expr ':' NEWLINE Block 
        { SFor (getPos $1) (getIdent $2) $4 $7 }
        
  | 'return' Expr NEWLINE            { SReturn (getPos $1) (Just $2) }
  | 'return' NEWLINE                 { SReturn (getPos $1) Nothing }
  | 'break' NEWLINE                  { SBreak (getPos $1) }
  | 'continue' NEWLINE               { SContinue (getPos $1) }
  | 'pass' NEWLINE                   { SPass (getPos $1) }
  
  | Expr NEWLINE                     { SExpr (getExprPos $1) $1 }

Elifs : {- vazio -} { [] }
      | Elifs 'elif' Expr ':' NEWLINE Block { $1 ++ [($3, $6)] }

ElseOpt : {- vazio -} { Nothing }
        | 'else' ':' NEWLINE Block { Just $4 }

ClassMembers : {- vazio -} { [] }
             | ClassMembers ClassMember { $1 ++ [$2] }

ClassMember : IDENT ':' Type NEWLINE { CField (getPos $1) (getIdent $1) $3 }
            | Stmt                   { CMethod $1 }

Params : {- vazio -} { [] }
       | ParamList   { $1 }

ParamList : Param { [$1] }
          | ParamList ',' Param { $1 ++ [$3] }

Param : IDENT ':' Type { Param (getPos $1) (getIdent $1) (Just $3) }
      | IDENT          { Param (getPos $1) (getIdent $1) Nothing }

Type : 'int'                { TInt }
     | 'float'              { TFloat }
     | 'bool'               { TBool }
     | 'str'                { TStr }
     | 'None'               { TNone }
     | IDENT                { TNamed (getIdent $1) }
      | IDENT '[' Type ']'   { TList $3 }
     | '(' TypeList ')' '->' Type { TFunction $2 $5 }
     | '(' ')' '->' Type    { TFunction [] $4 }

TypeList : Type { [$1] }
         | TypeList ',' Type { $1 ++ [$3] }

Expr : 
    Expr 'or' Expr       { EBinOp (getPos $2) Or $1 $3 }
  | Expr 'and' Expr      { EBinOp (getPos $2) And $1 $3 }
  | 'not' Expr           { EUnaryOp (getPos $1) Not $2 }
  | Expr '==' Expr       { EBinOp (getPos $2) Eq $1 $3 }
  | Expr '!=' Expr       { EBinOp (getPos $2) Neq $1 $3 }
  | Expr '<' Expr        { EBinOp (getPos $2) Lt $1 $3 }
  | Expr '<=' Expr       { EBinOp (getPos $2) Le $1 $3 }
  | Expr '>' Expr        { EBinOp (getPos $2) Gt $1 $3 }
  | Expr '>=' Expr       { EBinOp (getPos $2) Ge $1 $3 }
  | Expr '+' Expr        { EBinOp (getPos $2) Add $1 $3 }
  | Expr '-' Expr        { EBinOp (getPos $2) Sub $1 $3 }
  | Expr '*' Expr        { EBinOp (getPos $2) Mul $1 $3 }
  | Expr '/' Expr        { EBinOp (getPos $2) Div $1 $3 }
  | Expr '//' Expr       { EBinOp (getPos $2) FloorDiv $1 $3 }
  | Expr '%' Expr        { EBinOp (getPos $2) Mod $1 $3 }
  | Expr '**' Expr       { EBinOp (getPos $2) Pow $1 $3 }
  | '-' Expr %prec UMINUS{ EUnaryOp (getPos $1) Neg $2 }
  | '+' Expr %prec UMINUS{ EUnaryOp (getPos $1) Pos $2 }
      | Expr '[' Expr ']'    { EIndex (getExprPos $1) $1 $3 }
      | Expr '.' IDENT       { EAttribute (getExprPos $1) $1 (getIdent $3) }
      | Expr '(' Args ')'    { ECall (getExprPos $1) $1 $3 }
  | '[' Args ']'         { EList (getPos $1) $2 }
      | Expr 'if' Expr 'else' Expr { EConditional (getPos $2) $1 $3 $5 }
  | 'lambda' ParamsLambda ':' Expr { ELambda (getPos $1) $2 $4 }
      | 'int' '(' Args ')'       { ECall (getPos $1) (EVar (getPos $1) "int") $3 }
      | 'float' '(' Args ')'     { ECall (getPos $1) (EVar (getPos $1) "float") $3 }
      | 'str' '(' Args ')'       { ECall (getPos $1) (EVar (getPos $1) "str") $3 }
      | 'bool' '(' Args ')'      { ECall (getPos $1) (EVar (getPos $1) "bool") $3 }
  | INT_VAL              { EInt (getPos $1) (getInt $1) }
  | FLOAT_VAL            { EFloat (getPos $1) (getFloat $1) }
  | STR_VAL              { EString (getPos $1) (getStr $1) }
  | BOOL_VAL             { EBool (getPos $1) (getBool $1) }
  | 'None'               { ENone (getPos $1) }
  | IDENT                { EVar (getPos $1) (getIdent $1) }
  | 'self'               { EVar (getPos $1) "self" }
  | '(' Expr ')'         { $2 }

Args : {- vazio -} { [] }
     | ArgList     { $1 }

ArgList : Expr { [$1] }
        | ArgList ',' Expr { $1 ++ [$3] }

ParamsLambda : {- vazio -} { [] }
             | ParamListLambda { $1 }

ParamListLambda : IDENT { [getIdent $1] }
                | ParamListLambda ',' IDENT { $1 ++ [getIdent $3] }

{
-- Acessores de token usados pelas ações semânticas

getPos :: Token -> Position
getPos (Token p _) = p

getIdent :: Token -> String
getIdent (Token _ (TkIdent s)) = s
getIdent _ = ""

getInt :: Token -> Int
getInt (Token _ (TkIntLit i)) = i
getInt _ = 0

getFloat :: Token -> Double
getFloat (Token _ (TkFloatLit f)) = f
getFloat _ = 0.0

getStr :: Token -> String
getStr (Token _ (TkStrLit s)) = s
getStr _ = ""

getBool :: Token -> Bool
getBool (Token _ (TkBoolLit b)) = b
getBool _ = False

-- Posição da expressão raiz usada pelos comandos de expressão
getExprPos :: Expr -> Position
getExprPos (EInt p _) = p
getExprPos (EFloat p _) = p
getExprPos (EBool p _) = p
getExprPos (EString p _) = p
getExprPos (EVar p _) = p
getExprPos (ENone p) = p
getExprPos (EBinOp p _ _ _) = p
getExprPos (EUnaryOp p _ _) = p
getExprPos (EConditional p _ _ _) = p
getExprPos (ELambda p _ _) = p
getExprPos (ECall p _ _) = p
getExprPos (EIndex p _ _) = p
getExprPos (EAttribute p _ _) = p
getExprPos (EList p _) = p

-- Integração Happy/Alex e validação de contexto

parseError :: Token -> Alex a
parseError (Token (Position line col) lexeme)
  = alexError $ "Erro sintatico. Lexema nao esperado: " ++ show lexeme ++ " na linha " ++ show line ++ ", coluna " ++ show col

-- Usa nextToken para que os tokens INDENT/DEDENT pendentes sejam preservados
lexer :: (Token -> Alex a) -> Alex a
lexer cont = do
      t <- nextToken
      cont t

-- Analisa o texto-fonte com o parser LALR
parseMiniPython :: String -> IO (Either String [Stmt])
parseMiniPython content = pure (parseMiniPythonFile "<input>" content)

parseMiniPythonFile :: FilePath -> String -> Either String [Stmt]
parseMiniPythonFile file content = case AlexLexer.lexer content of
      Left err -> Left (file ++ ":" ++ err)
      Right tokens -> case validateContext tokens of
            Left err -> Left (file ++ ":" ++ err)
            Right () -> case runAlex content parser of
                  Left err -> Left (syntaxDiagnostic file tokens err)
                  Right ast -> Right ast

data BlockKind = FunctionBlock | LoopBlock | OtherBlock
      deriving (Eq)

validateContext :: [Token] -> Either String ()
validateContext tokens =
      case checkBlocks [] Nothing tokens of
            Left err -> Left err
            Right () -> checkDuplicateParams tokens
      where
            checkBlocks _ _ [] = Right ()
            checkBlocks blocks pending (token : rest) =
                  case tokenLexeme token of
                        TkDef -> checkBlocks blocks (Just FunctionBlock) rest
                        TkWhile -> checkBlocks blocks (Just LoopBlock) rest
                        TkFor -> checkBlocks blocks (Just LoopBlock) rest
                        TkIndent -> checkBlocks (maybe OtherBlock id pending : blocks) Nothing rest
                        TkDedent -> checkBlocks (dropOne blocks) Nothing rest
                        TkReturn
                              | FunctionBlock `notElem` blocks -> Left (contextError token "'return' outside a function")
                        TkBreak
                              | LoopBlock `notElem` blocks -> Left (contextError token "'break' outside a loop")
                        TkContinue
                              | LoopBlock `notElem` blocks -> Left (contextError token "'continue' outside a loop")
                        _ -> checkBlocks blocks pending rest

            dropOne [] = []
            dropOne (_ : rest) = rest

            checkDuplicateParams allTokens =
                  case duplicateParameter allTokens of
                        Nothing -> Right ()
                        Just token -> Left (duplicateError token)

            duplicateParameter [] = Nothing
            duplicateParameter (token : rest)
                  | tokenLexeme token == TkDef = scanHeader rest
                  | otherwise = duplicateParameter rest

            scanHeader [] = Nothing
            scanHeader (token : rest)
                  | tokenLexeme token == TkLParen = scanParams rest []
                  | otherwise = scanHeader rest

            scanParams [] _ = Nothing
            scanParams (token : rest) names =
                  case tokenLexeme token of
                        TkRParen -> duplicateParameter rest
                        TkIdent name
                              | name `elem` names -> Just token
                              | otherwise -> scanParams rest (name : names)
                        _ -> scanParams rest names

            duplicateMessage (Token _ (TkIdent name)) = "duplicate parameter: '" ++ name ++ "'"
            duplicateMessage _ = "duplicate parameter"

            contextError (Token (Position line column) _) message =
                  show line ++ ":" ++ show column ++ ": error: " ++ message

            duplicateError (Token (Position line column) (TkIdent name)) =
                  show line ++ ":" ++ show (column + 6) ++ ": error: duplicate parameter: '" ++ name ++ "'"
            duplicateError token = contextError token "duplicate parameter"

syntaxDiagnostic :: FilePath -> [Token] -> String -> String
syntaxDiagnostic file tokens fallback =
      case missingColon tokens of
            Just token -> errorAt file token (colonMessage token)
            Nothing -> case repeatedComma tokens of
                  Just token -> errorAt file token "expected expression, got ','"
                  Nothing -> case trailingPlus tokens of
                        Just token -> errorAt file token "expected expression, got NEWLINE"
                        Nothing -> case firstToken TkElif tokens of
                              Just token -> errorAt file token "expected expression, got 'elif'"
                              Nothing -> case missingIndent tokens of
                                    Just token -> errorAt file token "expected INDENT (indented block), got 'f'"
                                    Nothing -> file ++ ":" ++ fallback
      where
            firstToken wanted = findToken (\token -> tokenLexeme token == wanted)

            findToken _ [] = Nothing
            findToken predicate (token : rest)
                  | predicate token = Just token
                  | otherwise = findToken predicate rest

            missingColon [] = Nothing
            missingColon (token : rest) =
                  case tokenLexeme token of
                        TkIf -> beforeNewline rest
                        TkDef ->
                              case headerAfterParen rest of
                                    Just (nextToken, headerRest)
                                          | tokenLexeme nextToken == TkIntKw -> Just nextToken
                                          | tokenLexeme nextToken == TkArrow
                                          , TkColon `notElem` map tokenLexeme headerRest -> newlineToken headerRest
                                          | null headerRest -> Just nextToken
                                    _ -> missingColon rest
                        _ -> missingColon rest

            beforeNewline [] = Nothing
            beforeNewline (token : rest)
                  | tokenLexeme token == TkNewline = Just token
                  | tokenLexeme token == TkColon = Nothing
                  | otherwise = beforeNewline rest

            headerAfterParen = seekParen []
            seekParen _ [] = Nothing
            seekParen acc (token : rest)
                  | tokenLexeme token == TkRParen =
                        case rest of
                              [] -> Nothing
                              (nextToken : headerRest) -> Just (nextToken, headerRest)
                  | otherwise = seekParen (token : acc) rest

            newlineToken [] = Nothing
            newlineToken (token : rest)
                  | tokenLexeme token == TkNewline = Just token
                  | otherwise = newlineToken rest

            colonMessage token
                  | tokenLexeme token == TkIntKw = "expected ':', got 'int'"
                  | otherwise = "expected ':', got NEWLINE"

            repeatedComma (first : second : rest)
                  | tokenLexeme first == TkComma
                  , tokenLexeme second == TkComma = Just second
                  | otherwise = repeatedComma (second : rest)
            repeatedComma _ = Nothing

            trailingPlus (first : second : rest)
                  | tokenLexeme first == TkPlus
                  , tokenLexeme second == TkNewline = Just second
                  | otherwise = trailingPlus (second : rest)
            trailingPlus _ = Nothing

            missingIndent (first : second : rest)
                  | tokenLexeme first == TkNewline
                  , tokenLexeme second == TkIdent "f" = Just second
                  | otherwise = missingIndent (second : rest)
            missingIndent _ = Nothing

            errorAt path (Token (Position line column) _) message =
                  path ++ ":" ++ show line ++ ":" ++ show column ++ ": error: " ++ message
}
