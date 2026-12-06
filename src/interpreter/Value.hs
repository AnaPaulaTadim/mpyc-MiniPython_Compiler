-- Valores do interpretador e operadores sobre eles
module Value
    ( Value (..)
    , Scopes
    , Flow (..)
    , showValue
    , showFloat
    , typeName
      -- Operadores
    , (.+.), (.-.), (.*.), (./.), (.//.), (.%.), (.**.)
    , (.==.), (.!=.), (.<.), (.<=.), (.>.), (.>=.)
    , vnot, vneg, vpos
    ) where

import Data.IORef (IORef)
import Data.Map (Map)
import Numeric (showFFloat)

import RDSyntax (Expr, Stmt)

-- Ambiente: lista de escopos, o primeiro é o mais interno
-- Usamos IORef para poder alterar as variáveis
type Scopes = [Map String (IORef Value)]

-- Valores da linguagem
data Value
    = VInt Integer                              -- int
    | VFloat Double                             -- float
    | VBool Bool                                -- bool
    | VStr String                               -- str
    | VNone                                     -- None
    | VList (IORef [Value])                     -- lista
    | VObject String (IORef (Map String Value)) -- objeto (nome da classe e campos)
    | VFunction String [String] [Stmt]          -- função criada com def
    | VClosure [String] Expr Scopes             -- lambda com o ambiente capturado

-- O que acontece depois de executar um comando
data Flow
    = Normal
    | BreakFlow
    | ContinueFlow
    | ReturnFlow Value

-- Converte um valor para string (usado no str)
showValue :: Value -> String
showValue v = case v of
    VInt n -> show n
    VFloat d -> showFloat d
    VBool True -> "True"
    VBool False -> "False"
    VStr s -> s
    VNone -> "None"
    VList _ -> "<list>"
    VObject c _ -> "<" ++ c ++ " object>"
    VFunction name _ _ -> "<function " ++ name ++ ">"
    VClosure _ _ _ -> "<lambda>"

-- Mostra o float igual ao Python (ex: 2.0)
showFloat :: Double -> String
showFloat d
    | isNaN d = "nan"
    | isInfinite d = if d > 0 then "inf" else "-inf"
    | abs d >= 1e16 || (d /= 0 && abs d < 1e-4) = show d
    | otherwise = showFFloat Nothing d ""

-- Nome do tipo, usado nas mensagens de erro
typeName :: Value -> String
typeName v = case v of
    VInt _ -> "int"
    VFloat _ -> "float"
    VBool _ -> "bool"
    VStr _ -> "str"
    VNone -> "None"
    VList _ -> "list"
    VObject c _ -> c
    VFunction _ _ _ -> "function"
    VClosure _ _ _ -> "function"

badOperands :: String -> Value -> Value -> String
badOperands op v1 v2 =
    "unsupported operand types for '" ++ op ++ "': '" ++ typeName v1 ++ "' and '" ++ typeName v2 ++ "'"

-- Aritméticos

(.+.) :: Value -> Value -> Either String Value
VInt a .+. VInt b = Right (VInt (a + b))
VFloat a .+. VFloat b = Right (VFloat (a + b))
VStr a .+. VStr b = Right (VStr (a ++ b))           -- concatenação
v1 .+. v2 = Left (badOperands "+" v1 v2)

(.-.) :: Value -> Value -> Either String Value
VInt a .-. VInt b = Right (VInt (a - b))
VFloat a .-. VFloat b = Right (VFloat (a - b))
v1 .-. v2 = Left (badOperands "-" v1 v2)

(.*.) :: Value -> Value -> Either String Value
VInt a .*. VInt b = Right (VInt (a * b))
VFloat a .*. VFloat b = Right (VFloat (a * b))
v1 .*. v2 = Left (badOperands "*" v1 v2)

-- Divisão de int por int dá float
(./.) :: Value -> Value -> Either String Value
VInt _ ./. VInt 0 = Left "division by zero"
VInt a ./. VInt b = Right (VFloat (fromInteger a / fromInteger b))
VFloat _ ./. VFloat 0 = Left "division by zero"
VFloat a ./. VFloat b = Right (VFloat (a / b))
v1 ./. v2 = Left (badOperands "/" v1 v2)

-- div e mod arredondam para baixo, igual ao Python
(.//.) :: Value -> Value -> Either String Value
VInt _ .//. VInt 0 = Left "division by zero"
VInt a .//. VInt b = Right (VInt (a `div` b))
v1 .//. v2 = Left (badOperands "//" v1 v2)

(.%.) :: Value -> Value -> Either String Value
VInt _ .%. VInt 0 = Left "division by zero"
VInt a .%. VInt b = Right (VInt (a `mod` b))
v1 .%. v2 = Left (badOperands "%" v1 v2)

(.**.) :: Value -> Value -> Either String Value
VInt a .**. VInt b
    | b < 0 = Left "negative exponent in int ** int"
    | otherwise = Right (VInt (a ^ b))
VFloat a .**. VFloat b = Right (VFloat (a ** b))
v1 .**. v2 = Left (badOperands "**" v1 v2)

-- Comparações

(.==.) :: Value -> Value -> Either String Value
VInt a .==. VInt b = Right (VBool (a == b))
VFloat a .==. VFloat b = Right (VBool (a == b))
VStr a .==. VStr b = Right (VBool (a == b))
VBool a .==. VBool b = Right (VBool (a == b))
VNone .==. VNone = Right (VBool True)
v1 .==. v2 = Left (badOperands "==" v1 v2)

(.!=.) :: Value -> Value -> Either String Value
v1 .!=. v2 = case v1 .==. v2 of
    Right (VBool b) -> Right (VBool (not b))
    _ -> Left (badOperands "!=" v1 v2)

-- Só compara valores do mesmo tipo
compareValues :: String -> Value -> Value -> Either String Ordering
compareValues _ (VInt a) (VInt b) = Right (compare a b)
compareValues _ (VFloat a) (VFloat b) = Right (compare a b)
compareValues _ (VStr a) (VStr b) = Right (compare a b)
compareValues op v1 v2 = Left (badOperands op v1 v2)

(.<.) :: Value -> Value -> Either String Value
v1 .<. v2 = do
    o <- compareValues "<" v1 v2
    Right (VBool (o == LT))

(.<=.) :: Value -> Value -> Either String Value
v1 .<=. v2 = do
    o <- compareValues "<=" v1 v2
    Right (VBool (o /= GT))

(.>.) :: Value -> Value -> Either String Value
v1 .>. v2 = do
    o <- compareValues ">" v1 v2
    Right (VBool (o == GT))

(.>=.) :: Value -> Value -> Either String Value
v1 .>=. v2 = do
    o <- compareValues ">=" v1 v2
    Right (VBool (o /= LT))

-- Unários

vnot :: Value -> Either String Value
vnot (VBool b) = Right (VBool (not b))
vnot v = Left ("operator 'not' expects 'bool', got '" ++ typeName v ++ "'")

vneg :: Value -> Either String Value
vneg (VInt n) = Right (VInt (negate n))
vneg (VFloat d) = Right (VFloat (negate d))
vneg v = Left ("unary '-' expects 'int' or 'float', got '" ++ typeName v ++ "'")

vpos :: Value -> Either String Value
vpos (VInt n) = Right (VInt n)
vpos (VFloat d) = Right (VFloat d)
vpos v = Left ("unary '+' expects 'int' or 'float', got '" ++ typeName v ++ "'")
