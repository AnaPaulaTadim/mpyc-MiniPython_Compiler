-- Especificação do Alex para os tokens da MiniPython e o tratamento de indentação
{
module Lexer where --nome do modulo

import Token hiding (line, column)
import System.IO (hPutStrLn, stderr)
}

%wrapper "monadUserState"

-- Regras de token e de indentação

$white = [\ \t\n\r]
$digit = [0-9]
@number = $digit+

-- Literais numéricos, incluindo a notação com expoente
@frac = \. $digit+
@exponent = [eE] [\+\-]? $digit+

@float = $digit+ (@frac @exponent? | @exponent)

-- Identificadores
$letter = [a-zA-Z_]
@ident = $letter [a-zA-Z0-9_]*

-- Strings entre aspas e diagnóstico de strings não terminadas
@doubleString = \"([^\"\\]|\\.)*\"
@singleString = \'([^\'\\]|\\.)*\'
@unterminatedDouble = \"([^\"\\\\]|\\\\.)*
@unterminatedSingle = \'([^\'\\\\]|\\\\.)*

tokens :-
    <0> [\ \t]+ { indentationToken }
    <0> \n      { newlineToken }
    <0> "#" .* ;
    <0> "+"     {simpleToken TkPlus}
    <0> "-"     {simpleToken TkMinus}
    <0> "//"    {simpleToken TkDSlash}
    <0> "**"    {simpleToken TkDStar}
    <0> "*"     {simpleToken TkStar}
    <0> "/"     {simpleToken TkSlash}
    <0> "%"     {simpleToken TkPercent}
    <0> "=="    {simpleToken TkEqEq}
    <0> "!="    {simpleToken TkNeq}
    <0> "<="    {simpleToken TkLe}
    <0> ">="    {simpleToken TkGe}
    <0> "<"     {simpleToken TkLt}
    <0> ">"     {simpleToken TkGt}
    <0> "="     {simpleToken TkAssign}
    <0> "//="   {simpleToken TkDSlashEq}
    <0> "+="    {simpleToken TkPlusEq}
    <0> "-="    {simpleToken TkMinusEq}
    <0> "*="    {simpleToken TkStarEq}
    <0> "/="    {simpleToken TkSlashEq}
    <0> "%="    {simpleToken TkPercentEq} 
    <0> "("     {simpleToken TkLParen}
    <0> ")"     {simpleToken TkRParen}
    <0> "["     {simpleToken TkLBracket}
    <0> "]"     {simpleToken TkRBracket}
    <0> ","     {simpleToken TkComma}
    <0> ":"     {simpleToken TkColon}
    <0> "."     {simpleToken TkDot}
    <0> "->"    {simpleToken TkArrow}

    <0> @float  {floatToken}
        <0> $digit+ \. {malformedFloatToken}

    -- Literais numéricos na forma com expoente
    <0> $digit+ @exponent {floatToken}
    <0> @number {intToken}

    -- As palavras reservadas vêm antes da regra de identificadores
    <0> "and"      {simpleToken TkAnd}
    <0> "break"    {simpleToken TkBreak}
    <0> "bool"     {simpleToken TkBoolKw}
    <0> "class"    {simpleToken TkClass}
    <0> "continue" {simpleToken TkContinue}
    <0> "def"      {simpleToken TkDef}
    <0> "elif"     {simpleToken TkElif}
    <0> "else"     {simpleToken TkElse}
    <0> "float"    {simpleToken TkFloatKw}
    <0> "for"      {simpleToken TkFor}
    <0> "if"       {simpleToken TkIf}
    <0> "in"       {simpleToken TkIn}
    <0> "int"      {simpleToken TkIntKw}
    <0> "lambda"   {simpleToken TkLambda}
    <0> "None"     {simpleToken TkNoneKw}
    <0> "not"      {simpleToken TkNot}
    <0> "or"       {simpleToken TkOr}
    <0> "pass"     {simpleToken TkPass}
    <0> "return"   {simpleToken TkReturn}
    <0> "self"     {simpleToken TkSelf}
    <0> "str"      {simpleToken TkStrKw}
    <0> "while"    {simpleToken TkWhile}

    -- Literais booleanos
    <0> "True"     {simpleToken (TkBoolLit True)}
    <0> "False"    {simpleToken (TkBoolLit False)}
    <0> @ident     {identToken}

    -- Strings entre aspas
    <0> @doubleString {stringToken}
    <0> @singleString {stringToken}
        <0> @unterminatedDouble {unterminatedStringToken}
        <0> @unterminatedSingle {unterminatedStringToken}

    -- Qualquer caractere sem correspondência é um erro léxico
    <0> .          {invalidCharToken}

-- Estado do lexer e ações dos tokens
{
-- A pilha guarda os níveis de indentação atualmente abertos
data AlexUserState 
    = AlexUserState
        { indentStack   :: [Int]
        , lineHasToken  :: Bool
        , indentCount   :: Int     -- contador de indentacao
        , pendingTokens :: [Token] -- tokens pendentes (ex.: ao sair de 8 -> 0)
        , parenLevel    :: Int     -- nivel de aninhamento de ( ) e [ ]
        , lastNewline   :: Position -- posicao do ultimo TkNewline emitido (os TkDedent usam ela)
    }

alexInitUserState :: AlexUserState
alexInitUserState 
    = AlexUserState
        { indentStack   = [0]
        , lineHasToken  = False
        , indentCount   = 0
        , pendingTokens = []
        , parenLevel    = 0
        , lastNewline   = Position 0 0
    }

indentTokens :: Position -> Position -> Int -> [Int] -> Either String ([Int], [Token])
indentTokens _ _ _ [] = Right ([0], [])
indentTokens pos@(Position _ _) nlPos current stack@(top:_)
    | current > top = Right (current : stack, [Token pos TkIndent])
    | current < top =
        let newStack = dropWhile (> current) stack
        in case newStack of
            (t:_) | t == current ->
                Right ( newStack
                      , replicate (length stack - length newStack) (Token nlPos TkDedent)
                      )
            _ -> Left (errorAt nlPos
                ("nível de indentação inválido: " ++ show current
                 ++ " não está na pilha de indentação"))
    | otherwise = Right (stack, [])

-- Anexa os tokens INDENT/DEDENT gerados antes do primeiro token de uma linha
emit :: Position -> Lexeme -> Alex Token
emit pos lx = do
    state <- alexGetUserState
    if lineHasToken state
        then pure (Token pos lx)
        else case indentTokens pos (lastNewline state) (indentCount state) (indentStack state) of
            Left err -> alexError err
            Right (newStack, extra) -> do
                let tok = Token pos lx
                    (first, rest) = case extra of
                        []     -> (tok, []) 
                        (t:ts) -> (t, ts ++ [tok])
                alexSetUserState state
                    { indentStack   = newStack
                    , lineHasToken  = True
                    , pendingTokens = rest
                    }
                pure first

-- Os tokens pendentes são emitidos antes de pedir outro token ao Alex
getPendingToken :: Alex (Maybe Token)
getPendingToken = do
    state <- alexGetUserState
    case pendingTokens state of
        [] -> pure Nothing
        (pendingToken:rest) -> do
            alexSetUserState state { pendingTokens = rest }
            pure (Just pendingToken)

nextToken :: Alex Token
nextToken = do
    pending <- getPendingToken
    case pending of
        Just t  -> pure t
        Nothing -> alexMonadScan

-- Conta a indentação no início de uma linha física
indentationToken :: AlexAction Token
indentationToken (_, _, _, str) len = do
    state <- alexGetUserState
    if lineHasToken state
        then nextToken
        else do
            let count n '\t' = ((n `div` 8) + 1) * 8
                count n _    = n + 1 
                newCount = foldl count (indentCount state) (take len str)
            alexSetUserState state { indentCount = newCount }
            nextToken --pula para  o proximo token, com o contador atualizado e come

-- Ignora quebras de linha dentro de delimitadores e, caso contrário, reinicia o estado da linha
newlineToken :: AlexAction Token
newlineToken (st, _, _, _) _ = do
    state <- alexGetUserState
    if parenLevel state > 0
        then nextToken
        else do
            let nl = position st
            alexSetUserState state
                { lineHasToken = False
                , indentCount  = 0
                , lastNewline  = if lineHasToken state then nl else lastNewline state
                }
            if lineHasToken state
                then pure $ Token nl TkNewline
                else nextToken


-- Emite um token e atualiza o aninhamento de delimitadores
simpleToken :: Lexeme -> AlexAction Token
simpleToken lx (st, _, _, _) _ = do
    tok <- emit (position st) lx
    trackParens lx
    pure tok

-- Mantém o contador de delimitadores não negativo
trackParens :: Lexeme -> Alex ()
trackParens lx
    | lx == TkLParen || lx == TkLBracket = bump 1
    | lx == TkRParen || lx == TkRBracket = bump (-1)
    | otherwise = pure ()
    where
        bump d = do
            state <- alexGetUserState
            alexSetUserState state { parenLevel = max 0 (parenLevel state + d) }

intToken :: AlexAction Token
intToken (st, _, _, str) len =
    emit (position st) (TkIntLit (read (take len str)))

floatToken :: AlexAction Token
floatToken (st, _, _, str) len =
    emit (position st) (TkFloatLit (read (take len str)))

identToken :: AlexAction Token
identToken (st, _, _, str) len =
    emit (position st) (TkIdent (take len str))

stringToken :: AlexAction Token
stringToken (st, _, _, str) len =
    emit (position st) (TkStrLit (readString (take len str)))

readString :: String -> String
readString ('\'':xs) = read ('"' : init xs ++ "\"")
readString xs = read xs

position :: AlexPosn -> Position --Posição no formato ALex: AlexPn offset line column
position (AlexPn _ currentLine currentColumn) = Position currentLine currentColumn

errorAt :: Position -> String -> String
errorAt (Position l c) msg = show l ++ ":" ++ show c ++ ": error: " ++ msg

invalidCharToken :: AlexAction Token
invalidCharToken (st, _, _, str) _ =
    case str of
        (c:_) -> alexError (errorAt (position st) ("caractere inválido: '" ++ [c] ++ "'"))
        []    -> alexError (errorAt (position st) "caractere inválido")

malformedFloatToken :: AlexAction Token
malformedFloatToken (st, _, _, str) len =
    alexError (errorAt (position st) ("literal float mal formado: '" ++ take len str ++ "'"))

unterminatedStringToken :: AlexAction Token
unterminatedStringToken (st, _, _, _) _ =
    alexError (errorAt (position st) "string não terminada")

-- Emite os tokens pendentes de fim de linha e de dedent antes do EOF
alexEOF :: Alex Token
alexEOF = do
    (pn, _, _, _) <- alexGetInput
    state <- alexGetUserState
    let p = position pn
        nlPos = if lineHasToken state then p else lastNewline state
        newline = [Token p TkNewline | lineHasToken state]
        dedents = replicate (length (indentStack state) - 1) (Token nlPos TkDedent)
        eof = Token (Position 0 0) TkEOF   -- enunciado: TkEOF sempre em 0:0
        (first, rest) = case newline ++ dedents of
            []     -> (eof, [])
            (t:ts) -> (t, ts ++ [eof])
    alexSetUserState state
        { indentStack   = [0]
        , lineHasToken  = False
        , indentCount   = 0
        , pendingTokens = rest
        }
    pure first

-- Executa o lexer até o TkEOF
lexer :: String -> Either String [Token]
lexer s = runAlex s go
    where
        go = do
            output <- nextToken

            if tokenLexeme output == TkEOF then
                pure [output]
            else
                (output :) <$> go

showToken :: Token -> String
showToken (Token (Position l c) lx) = show l ++ ":" ++ show c ++ " " ++ show lx

-- arquivo:linha:coluna: error: mensagem
lexerFile :: FilePath -> String -> Either String [Token]
lexerFile file src = either (\e -> Left (file ++ ":" ++ e)) Right (lexer src)


lexFile :: FilePath -> IO ()
lexFile path = do
    src <- readFile path
    case lexerFile path src of
        Left err -> hPutStrLn stderr err
        Right ts -> mapM_ (putStrLn . showToken) ts

}
