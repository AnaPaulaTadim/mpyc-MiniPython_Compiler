-- Tokens produzidos pelo lexer do Alex

module Token where 

data Position 
    = Position {
        line :: Int
      , column :: Int
    } deriving(Show, Eq, Ord)

data Token = Token Position Lexeme deriving (Show, Eq, Ord)

data Lexeme
    = TkPlus --adição
    | TkMinus --subtração
    | TkStar --multiplicação
    | TkSlash --divisão
    | TkPercent --resto da divisão(%)
    | TkEOF --fim do arquivo
    | TkDSlash --divisão inteira(//)
    | TkDStar --potência(**)
    | TkEqEq --igualdade(==)
    | TkNeq --diferença(!=)
    | TkLt --menor que
    | TkLe --menor ou igual
    | TkGt --maior que
    | TkGe --maior ou igual
    | TkAssign --atribuição (=)
    | TkPlusEq --adição e atribuição (+=)
    | TkMinusEq --subtração e atribuição (-=)
    | TkStarEq --multiplicação e atribuição (*=)
    | TkSlashEq --divisão e atribuição (/=)
    | TkDSlashEq --divisão inteira e atribuição (//=)
    | TkPercentEq --resto da divisão e atribuição (%=)
    | TkLParen --parêntese esquerdo
    | TkRParen --parêntese direito
    | TkLBracket --colchete esquerdo
    | TkRBracket --colchete direito
    | TkComma --vírgula
    | TkColon --dois pontos
    | TkDot --ponto
    | TkArrow --seta
    | TkIntLit Int
    | TkFloatLit Double
    | TkIdent String
    | TkAnd -- operador lógico and
    | TkBreak --palavra reservada break
    | TkBoolKw --palavra reservada bool
    | TkClass --palavra reservada class
    | TkContinue --palavra reservada continue
    | TkDef --palavra reservada def
    | TkElif --palavra reservada elif
    | TkElse --palavra reservada else
    | TkFloatKw --palavra reservada float
    | TkFor --palavra reservada for
    | TkIf --palavra reservada if
    | TkIn --palavra reservada in
    | TkIntKw --palavra reservada int
    | TkLambda --palavra reservada lambda
    | TkNoneKw --palavra reservada none
    | TkNot --palavra reservada not
    | TkOr --palavra reservada or
    | TkPass --palavra reservada pass
    | TkReturn --palavra reservada return
    | TkSelf --palavra reservada self
    | TkStrKw --palavra reservada str
    | TkWhile --palavra reservada while
    | TkBoolLit Bool
    | TkStrLit String
    | TkNewline
    | TkIndent
    | TkDedent
    deriving (Show, Eq, Ord)


tokenLexeme :: Token -> Lexeme
tokenLexeme (Token _ lx) =  lx