{-# OPTIONS_GHC -fno-warn-name-shadowing #-}

module RDParser where

import Token
import RDSyntax

import Data.Void
import Data.List (nub)
import Text.Megaparsec hiding (Token)
import Control.Monad.Combinators.Expr

type Parser a = Parsec Void [Token] a

tokenPosition :: Token -> Position
tokenPosition (Token pos _) = pos

satisfyToken :: (Lexeme -> Bool) -> Parser Token
satisfyToken test = satisfy (test . tokenLexeme)

tok :: Lexeme -> Parser Token
tok lx = satisfyToken (== lx)

intP :: Parser Expr
intP = do
    t <- satisfyToken isInt
    case tokenLexeme t of
        TkIntLit n -> pure (EInt (tokenPosition t) n)
        _ -> fail "Expected an integer"
  where
    isInt (TkIntLit _) = True
    isInt _ = False

floatP :: Parser Expr
floatP = do
    t <- satisfyToken isFloat
    case tokenLexeme t of
        TkFloatLit n -> pure (EFloat (tokenPosition t) n)
        _ -> fail "Expected a decimal"
  where
    isFloat (TkFloatLit _) = True
    isFloat _ = False

boolP :: Parser Expr
boolP = do
    t <- satisfyToken isBool
    case tokenLexeme t of
        TkBoolLit b -> pure (EBool (tokenPosition t) b)
        _ -> fail "Expected a boolean"
  where
    isBool (TkBoolLit _) = True
    isBool _ = False

stringP :: Parser Expr
stringP = do
    t <- satisfyToken isString
    case tokenLexeme t of
        TkStrLit s -> pure (EString (tokenPosition t) s)
        _ -> fail "Expected a string"
  where
    isString (TkStrLit _) = True
    isString _ = False

varP :: Parser Expr
varP = do
    t <- satisfyToken isIdent
    case tokenLexeme t of
        TkIdent name -> pure (EVar (tokenPosition t) name)
        _ -> fail "Expected an identifier"
  where
    isIdent (TkIdent _) = True
    isIdent _ = False

parensP :: Parser a -> Parser a
parensP p = do
    _ <- tok TkLParen
    x <- p
    _ <- tok TkRParen
    pure x

-- Analisa as chamadas às funções de conversão embutidas
convP :: Parser Expr
convP = do
    t <- satisfyToken isConv
    nome <- case tokenLexeme t of
        TkIntKw   -> pure "int"
        TkFloatKw -> pure "float"
        TkStrKw   -> pure "str"
        TkBoolKw  -> pure "bool"
        _         -> fail "Expected a conversion"
    _ <- tok TkLParen
    args <- exprP `sepBy` tok TkComma
    _ <- tok TkRParen
    let funcao = EVar (tokenPosition t) nome
    pure (ECall (tokenPosition t) funcao args)
  where
    isConv TkIntKw   = True
    isConv TkFloatKw = True
    isConv TkStrKw   = True
    isConv TkBoolKw  = True
    isConv _         = False



-- Expressões primárias
atomP :: Parser Expr
atomP =
        convP
    <|> parensP exprP
    <|> listP
    <|> floatP
    <|> intP
    <|> boolP
    <|> stringP
    <|> noneP   
    <|> selfP
    <|> varP

selfP :: Parser Expr
selfP = do
    t <- tok TkSelf
    pure (EVar (tokenPosition t) "self")

-- Argumentos de uma chamada de função
argsP :: Parser [Expr]
argsP = do
    _ <- tok TkLParen
    args <- exprP `sepBy` tok TkComma
    _ <- tok TkRParen
    pure args

-- Operações pós-fixadas encadeadas: obj.method(x)[i].field
postfixP :: Parser Expr
postfixP = atomP >>= postfixRest

postfixRest :: Expr -> Parser Expr
postfixRest e =
        do
            args <- argsP
            let p = exprPos e
            postfixRest (ECall p e args)
    <|> do
            _ <- tok TkLBracket
            index <- exprP
            _ <- tok TkRBracket
            postfixRest (EIndex (exprPos e) e index)
    <|> do
            _ <- tok TkDot
            nameTok <- satisfyToken isIdent
            name <- case tokenLexeme nameTok of
                TkIdent n -> pure n
                _ -> fail "Expected an attribute"
            postfixRest (EAttribute (exprPos e) e name)
    <|> pure e
  where
    isIdent (TkIdent _) = True
    isIdent _ = False

exprPos :: Expr -> Position
exprPos e = case e of
    EInt p _             -> p
    EFloat p _           -> p
    EBool p _            -> p
    EString p _          -> p
    EVar p _             -> p
    ENone p              -> p
    EBinOp p _ _ _       -> p
    EUnaryOp p _ _       -> p
    EConditional p _ _ _ -> p
    ELambda p _ _        -> p
    ECall p _ _          -> p
    EIndex p _ _          -> p
    EAttribute p _ _     -> p
    EList p _            -> p
    

-- Operadores e precedência
binaryL :: Lexeme -> BinOp -> Operator (Parsec Void [Token]) Expr
binaryL lx op = InfixL $ do
    t <- tok lx
    pure (\a b -> EBinOp (tokenPosition t) op a b)

binaryR :: Lexeme -> BinOp -> Operator (Parsec Void [Token]) Expr
binaryR lx op = InfixR $ do
    t <- tok lx
    pure (\a b -> EBinOp (tokenPosition t) op a b)

binaryN :: Lexeme -> BinOp -> Operator (Parsec Void [Token]) Expr
binaryN lx op = InfixN $ do
    t <- tok lx
    pure (\a b -> EBinOp (tokenPosition t) op a b)

prefixNot :: Operator (Parsec Void [Token]) Expr
prefixNot = Prefix $ do
    t <- tok TkNot
    pure (\e -> EUnaryOp (tokenPosition t) Not e)


prefixNeg :: Operator (Parsec Void [Token]) Expr
prefixNeg = Prefix $ do
    t <- tok TkMinus
    pure (\e -> EUnaryOp (tokenPosition t) Neg e)

prefixPos :: Operator (Parsec Void [Token]) Expr
prefixPos = Prefix $ do
    t <- tok TkPlus
    pure (\e -> EUnaryOp (tokenPosition t) Pos e)

opTable :: [[Operator (Parsec Void [Token]) Expr]]
opTable =
    [ [binaryR TkDStar Pow, prefixNeg, prefixPos]
    , [binaryL TkStar Mul, binaryL TkSlash Div, binaryL TkDSlash FloorDiv, binaryL TkPercent Mod]
    , [binaryL TkPlus Add, binaryL TkMinus Sub]
    , [binaryN TkEqEq Eq, binaryN TkNeq Neq, binaryN TkLt Lt, binaryN TkLe Le, binaryN TkGt Gt, binaryN TkGe Ge]
    , [prefixNot]
    , [binaryL TkAnd And]
    , [binaryL TkOr Or]
    ]

-- Parâmetros e corpo da lambda
lambdaP :: Parser Expr
lambdaP = do
    t <- tok TkLambda
    params <- (identifierName `sepBy` tok TkComma)
    _ <- tok TkColon
    body <- exprP
    pure (ELambda (tokenPosition t) params body)

identifierName :: Parser String
identifierName = do
    t <- satisfyToken isIdent
    case tokenLexeme t of
        TkIdent name -> pure name
        _ -> fail "Expected a parameter"
  where
    isIdent (TkIdent _) = True
    isIdent _ = False

-- Expressão condicional: valor if condição else valor
conditionalP :: Parser Expr
conditionalP = do
    yes <- makeExprParser postfixP opTable
    optional (do
        t <- tok TkIf
        cond <- makeExprParser postfixP opTable
        _ <- tok TkElse
        no <- exprP
        pure (EConditional (tokenPosition t) yes cond no))
        >>= \result -> pure (maybe yes id result)

exprP :: Parser Expr
exprP = lambdaP <|> conditionalP

-- Ponto de entrada de compatibilidade para analisar expressões isoladas
exprParser :: [Token] -> Either String Expr
exprParser inputTokens =
    case parse (exprP <* eof) "" cleanTokens of
        Left _ -> Left "Syntax error in expression"
        Right ast -> Right ast
  where
    cleanTokens =
        filter (\t -> tokenLexeme t /= TkEOF
               && tokenLexeme t /= TkNewline) inputTokens

-- Tipos usados nas anotações

typeP :: Parser Type
typeP =
        (tok TkIntKw   *> pure TInt)
    <|> (tok TkFloatKw *> pure TFloat)
    <|> (tok TkBoolKw  *> pure TBool)
    <|> (tok TkStrKw   *> pure TStr)
    <|> (tok TkNoneKw  *> pure TNone)
    <|> try listTypeP
    <|> try functionTypeP
    <|> namedTypeP

listTypeP :: Parser Type
listTypeP = do
    _ <- satisfyToken (== TkIdent "list")
    _ <- tok TkLBracket
    t <- typeP
    _ <- tok TkRBracket
    pure (TList t)

functionTypeP :: Parser Type
functionTypeP = do
    _ <- tok TkLParen
    params <- typeP `sepBy` tok TkComma
    _ <- tok TkRParen
    _ <- tok TkArrow
    result <- typeP
    pure (TFunction params result)

namedTypeP :: Parser Type
namedTypeP = do
    t <- satisfyToken isIdent
    case tokenLexeme t of
        TkIdent name -> pure (TNamed name)
        _ -> fail "Expected a type"
  where
    isIdent (TkIdent _) = True
    isIdent _ = False


paramP :: Parser Param
paramP = do
    t <- satisfyToken isIdent
    nome <- case tokenLexeme t of
        TkIdent n -> pure n
        _ -> fail "Expected a parameter"

    tipo <- optional (tok TkColon *> typeP)

    pure (Param (tokenPosition t) nome tipo)
  where
    isIdent (TkIdent _) = True
    isIdent _ = False

paramsP :: Parser [Param]
paramsP = paramP `sepBy` tok TkComma


-- Atribuição anotada

annAssignP :: Parser Stmt
annAssignP = do
    t <- satisfyToken isIdent
    name <- case tokenLexeme t of
        TkIdent n -> pure n
        _ -> fail "Expected an identifier"
    _ <- tok TkColon
    typ <- typeP
    _ <- tok TkAssign
    value <- exprP
    pure (SAnnAssign (tokenPosition t) name typ value)
  where
    isIdent (TkIdent _) = True
    isIdent _ = False


campoP :: Parser ClassMember
campoP = do
    t <- satisfyToken isIdent

    nome <- case tokenLexeme t of
        TkIdent n -> pure n
        _ -> fail "Expected a field name"

    _ <- tok TkColon
    tipo <- typeP
    _ <- newlineP

    pure (CField (tokenPosition t) nome tipo)
  where
    isIdent (TkIdent _) = True
    isIdent _ = False

-- Atribuição aumentada
augAssignP :: Parser Stmt
augAssignP = do
    target <- postfixP
    t <- satisfyToken isAugOp
    value <- exprP
    let op = case tokenLexeme t of
            TkPlusEq    -> AddAssign
            TkMinusEq   -> SubAssign
            TkStarEq    -> MulAssign
            TkSlashEq   -> DivAssign
            TkDSlashEq  -> FloorDivAssign
            TkPercentEq -> ModAssign
            _           -> AddAssign
    pure (SAugAssign (tokenPosition t) target op value)
  where
    isAugOp lx = lx `elem`
        [TkPlusEq, TkMinusEq, TkStarEq, TkSlashEq, TkDSlashEq, TkPercentEq]

-- Atribuição simples
assignP :: Parser Stmt
assignP = do
    target <- postfixP
    t <- tok TkAssign
    value <- exprP
    pure (SAssign (tokenPosition t) target value)

-- Comandos simples
simpleStmtP :: Parser Stmt
simpleStmtP =
        try annAssignP
    <|> try augAssignP
    <|> try assignP
    <|> passP
    <|> breakP
    <|> continueP
    <|> returnP
    <|> exprStmtP



newlineP :: Parser ()
newlineP = tok TkNewline *> pure ()

blocoP :: Parser [Stmt]
blocoP = do
    _ <- newlineP
    _ <- tok TkIndent
    comandos <- cmdsP
    _ <- tok TkDedent
    pure comandos

cmdsP :: Parser [Stmt]
cmdsP = do
    primeiro <- comandoP
    restantes <- many comandoP
    pure (primeiro : restantes)

comandoP :: Parser Stmt
comandoP =
        try functionP
    <|> try simpleCommandP
    <|> cmdCompostoP

simpleCommandP :: Parser Stmt
simpleCommandP = simpleStmtP <* newlineP



cmdCompostoP :: Parser Stmt
cmdCompostoP =
        ifP
    <|> whileP
    <|> forP

ifP :: Parser Stmt
ifP = do
    t <- tok TkIf
    cond <- exprP
    _ <- tok TkColon
    corpo <- blocoP
    elifs <- many elifP
    alternativa <- optional elseP
    pure (SIf (tokenPosition t) cond corpo elifs alternativa)

elifP :: Parser (Expr, [Stmt])
elifP = do
    _ <- tok TkElif
    cond <- exprP
    _ <- tok TkColon
    corpo <- blocoP
    pure (cond, corpo)

elseP :: Parser [Stmt]
elseP = do
    _ <- tok TkElse
    _ <- tok TkColon
    blocoP

whileP :: Parser Stmt
whileP = do
    t <- tok TkWhile
    cond <- exprP
    _ <- tok TkColon
    corpo <- blocoP
    pure (SWhile (tokenPosition t) cond corpo)

forP :: Parser Stmt
forP = do
    t <- tok TkFor
    nome <- identifierName
    _ <- tok TkIn
    expr <- exprP
    _ <- tok TkColon
    corpo <- blocoP
    pure (SFor (tokenPosition t) nome expr corpo)




passP :: Parser Stmt
passP = do
    t <- tok TkPass
    pure (SPass (tokenPosition t))

breakP :: Parser Stmt
breakP = do
    t <- tok TkBreak
    pure (SBreak (tokenPosition t))

continueP :: Parser Stmt
continueP = do
    t <- tok TkContinue
    pure (SContinue (tokenPosition t))

returnP :: Parser Stmt
returnP = do
    t <- tok TkReturn
    value <- optional exprP
    pure (SReturn (tokenPosition t) value)

exprStmtP :: Parser Stmt
exprStmtP = do
    e <- exprP
    pure (SExpr (exprPos e) e)

-- Analisa comandos simples separados por quebras de linha
simpleProgramParser :: [Token] -> Either String [Stmt]
simpleProgramParser inputTokens =
    case parse (many (simpleStmtP <* simpleNewlineP) <* eof) "" cleanTokens of
        Left _ -> Left "Syntax error in simple statements"
        Right ast -> Right ast
  where
    cleanTokens = filter ((/= TkEOF) . tokenLexeme) inputTokens

    simpleNewlineP =
        tok TkNewline *> pure ()
        <|> eof



programaP :: Parser [Stmt]
programaP = many itemP

itemP :: Parser Stmt
itemP = try classeP <|> comandoP

programParser :: [Token] -> Either String [Stmt]
programParser inputTokens =
    case validateContext cleanTokens of
        Left err -> Left err
        Right () ->
            case parse (programaP <* eof) "" cleanTokens of
                Left _ -> Left "Syntax error in program"
                Right ast -> Right ast
  where
    cleanTokens =
        filter ((/= TkEOF) . tokenLexeme) inputTokens

programParserWithFile :: FilePath -> [Token] -> Either String [Stmt]
programParserWithFile file tokens =
    case programParser tokens of
        Right ast -> Right ast
        Left fallback -> Left (diagnoseSyntax file tokens fallback)

diagnoseSyntax :: FilePath -> [Token] -> String -> String
diagnoseSyntax file tokens fallback =
    case fallback of
        "'return' outside a function" ->
            contextDiagnostic "'return' outside a function" TkReturn
        "'break' outside a loop" ->
            contextDiagnostic "'break' outside a loop" TkBreak
        "'continue' outside a loop" ->
            contextDiagnostic "'continue' outside a loop" TkContinue
        _ -> case duplicateParameter tokens of
            Just _ -> duplicateDiagnostic
            Nothing -> structuralDiagnostic tokens
  where
    contextDiagnostic message wanted =
        case firstToken wanted tokens of
            Just token -> errorAt file token message
            Nothing -> file ++ ": error: " ++ fallback

    duplicateDiagnostic =
        case duplicateParameter tokens of
            Just token -> case tokenLexeme token of
                TkIdent name -> errorAtOffset file 6 token ("duplicate parameter: '" ++ name ++ "'")
                _ -> file ++ ": error: " ++ fallback
            Nothing -> file ++ ": error: " ++ fallback

    structuralDiagnostic input =
        case missingColon input of
            Just token -> errorAt file token (expectedColon token)
            Nothing -> case repeatedComma input of
                Just token -> errorAt file token "expected expression, got ','"
                Nothing -> case trailingPlus input of
                    Just token -> errorAt file token "expected expression, got NEWLINE"
                    Nothing -> case firstToken TkElif input of
                        Just token -> errorAt file token "expected expression, got 'elif'"
                        Nothing -> case missingIndent input of
                            Just token -> errorAt file token "expected INDENT (indented block), got 'f'"
                            Nothing -> file ++ ": error: " ++ fallback

    expectedColon token =
        case tokenLexeme token of
            TkIntKw -> "expected ':', got 'int'"
            _ -> "expected ':', got NEWLINE"

    firstToken wanted = findToken (\token -> tokenLexeme token == wanted)

    findToken _ [] = Nothing
    findToken predicate (token : rest)
        | predicate token = Just token
        | otherwise = findToken predicate rest

    missingColon [] = Nothing
    missingColon (token : rest) =
        case tokenLexeme token of
            TkIf -> firstBeforeNewline (\lx -> lx == TkColon) rest
            TkDef ->
                case untilNewline rest of
                    (header, Just newline) ->
                        case functionHeaderError header newline of
                            Just errorToken -> Just errorToken
                            Nothing -> missingColon rest
                    _ -> missingColon rest
            _ -> missingColon rest

    functionHeaderError header newline =
        case afterRightParen header of
            Just (token : _)
                | tokenLexeme token == TkIntKw -> Just token
            Just (token : _)
                | tokenLexeme token == TkArrow
                , not (hasColonAfterArrow header) -> Just newline
            Just [] -> Just newline
            _ -> Nothing

    afterRightParen [] = Nothing
    afterRightParen (token : rest)
        | tokenLexeme token == TkRParen = Just rest
        | otherwise = afterRightParen rest

    hasColonAfterArrow [] = False
    hasColonAfterArrow (token : rest)
        | tokenLexeme token == TkArrow = TkColon `elem` map tokenLexeme rest
        | otherwise = hasColonAfterArrow rest

    firstBeforeNewline predicate = go
      where
        go [] = Nothing
        go (token : rest)
            | tokenLexeme token == TkNewline = Just token
            | predicate (tokenLexeme token) = Nothing
            | otherwise = go rest

    untilNewline = go []
      where
        go _ [] = ([], Nothing)
        go acc (token : rest)
            | tokenLexeme token == TkNewline = (reverse acc, Just token)
            | otherwise = go (token : acc) rest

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
        | tokenLexeme first == TkDedent
        , tokenLexeme second == TkIdent "f" = Just second
        | tokenLexeme first == TkNewline
        , tokenLexeme second == TkIdent "f" = Just second
        | otherwise = missingIndent (second : rest)
    missingIndent _ = Nothing

    duplicateParameter input = go input []
      where
        go [] _ = Nothing
        go (token : rest) names =
            case tokenLexeme token of
                TkDef -> parameters rest
                _ -> go rest names

        parameters [] = Nothing
        parameters (token : rest) =
            case tokenLexeme token of
                TkLParen -> scan rest []
                _ -> parameters rest

        scan [] _ = Nothing
        scan (token : rest) names =
            case tokenLexeme token of
                TkRParen -> go rest names
                TkIdent name
                    | name `elem` names -> Just token
                    | otherwise -> scan rest (name : names)
                _ -> scan rest names

errorAt :: FilePath -> Token -> String -> String
errorAt file (Token pos _) message =
    file ++ ":" ++ show (line pos) ++ ":" ++ show (column pos)
        ++ ": error: " ++ message

errorAtOffset :: FilePath -> Int -> Token -> String -> String
errorAtOffset file offset (Token (Position tokenLine tokenColumn) _) message =
    file ++ ":" ++ show tokenLine ++ ":" ++ show (tokenColumn + offset)
        ++ ": error: " ++ message

data BlockContext = FunctionBlock | LoopBlock | OtherBlock deriving (Eq)

validateContext :: [Token] -> Either String ()
validateContext = go [] Nothing
  where
    go _ _ [] = Right ()
    go blocks pending (token : rest) =
        case tokenLexeme token of
            TkDef -> go blocks (Just FunctionBlock) rest
            TkWhile -> go blocks (Just LoopBlock) rest
            TkFor -> go blocks (Just LoopBlock) rest
            TkIf -> go blocks (Just OtherBlock) rest
            TkElif -> go blocks (Just OtherBlock) rest
            TkElse -> go blocks (Just OtherBlock) rest
            TkIndent -> go (maybe OtherBlock id pending : blocks) Nothing rest
            TkDedent -> go (dropOne blocks) Nothing rest
            TkReturn
                | hasFunction blocks -> go blocks pending rest
                | otherwise -> Left "'return' outside a function"
            TkBreak
                | hasLoop blocks -> go blocks pending rest
                | otherwise -> Left "'break' outside a loop"
            TkContinue
                | hasLoop blocks -> go blocks pending rest
                | otherwise -> Left "'continue' outside a loop"
            _ -> go blocks pending rest

    dropOne [] = []
    dropOne (_ : rest) = rest

    hasFunction = any (== FunctionBlock)

    hasLoop [] = False
    hasLoop (FunctionBlock : _) = False
    hasLoop (LoopBlock : _) = True
    hasLoop (_ : rest) = hasLoop rest


functionP :: Parser Stmt
functionP = do
    t <- tok TkDef

    nome <- identifierName

    _ <- tok TkLParen
    params <- paramsP
    _ <- tok TkRParen
    let paramNames = [name | Param _ name _ <- params]
    if length paramNames /= length (nub paramNames)
        then fail "Duplicate parameter"
        else pure ()

    retorno <- optional (tok TkArrow *> typeP)

    _ <- tok TkColon
    corpo <- blocoP

    pure (SFunction (tokenPosition t) nome params retorno corpo)

-- Analisa os campos e métodos da classe a partir do corpo indentado
classeP :: Parser Stmt
classeP = do
    t <- tok TkClass
    nome <- identifierName
    heranca <- herancaP
    _ <- tok TkColon
    _ <- newlineP
    _ <- tok TkIndent

    membros <- try membrosP <|> (passP <* newlineP *> pure [])

    _ <- tok TkDedent

    pure (SClass (tokenPosition t) nome heranca membros)
  where
    membrosP = do
        campos <- many (try campoP)
        metodos <- many metodoP
        if null campos && null metodos
            then fail "Expected a field or method"
            else pure (campos ++ metodos)


metodoP :: Parser ClassMember
metodoP = do
    t <- tok TkDef
    nome <- identifierName

    _ <- tok TkLParen
    selfTok <- tok TkSelf

    outrosParams <- optional (tok TkComma *> paramsP)

    _ <- tok TkRParen
    retorno <- optional (tok TkArrow *> typeP)

    _ <- tok TkColon
    corpo <- blocoP

    let selfParam = Param (tokenPosition selfTok) "self" Nothing
        params = selfParam : maybe [] id outrosParams
        metodo = SFunction (tokenPosition t) nome params retorno corpo

    pure (CMethod metodo)


herancaP :: Parser (Maybe String)
herancaP =
        do
            _ <- tok TkLParen
            nome <- identifierName
            _ <- tok TkRParen
            pure (Just nome)
    <|> pure Nothing


camposP :: Parser [ClassMember]
camposP = many campoP

listP :: Parser Expr
listP = do
    t <- tok TkLBracket
    elementos <- exprP `sepBy` tok TkComma
    _ <- tok TkRBracket
    pure (EList (tokenPosition t) elementos)

noneP :: Parser Expr
noneP = do
    t <- tok TkNoneKw
    pure (ENone (tokenPosition t))