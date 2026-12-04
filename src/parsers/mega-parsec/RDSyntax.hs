module RDSyntax where

import Token

data BinOp
    = Add | Sub
    | Mul | Div | FloorDiv | Mod | Pow
    | Eq | Neq | Lt | Le | Gt | Ge
    | And | Or
    | AddAssign | SubAssign | MulAssign
    | DivAssign | FloorDivAssign | ModAssign
    deriving (Show, Eq)

data UnaryOp = Not | Neg | Pos
    deriving (Show, Eq)

data Expr
    = EInt Position Int
    | EFloat Position Double
    | EBool Position Bool
    | EString Position String --"ola"
    | EVar Position String
    | ENone Position
    | EBinOp Position BinOp Expr Expr --x, +x, not x
    | EUnaryOp Position UnaryOp Expr
    | EConditional Position Expr Expr Expr --a if cond else b
    | ELambda Position [String] Expr --lambda x: x + 1
    | ECall Position Expr [Expr] --f(x, 2)
    | EIndex Position Expr Expr --lista[i]
    | EAttribute Position Expr String --obj.nome
    | EList Position [Expr]
    deriving (Show, Eq)


data Stmt
    = SAssign Position Expr Expr
    | SAnnAssign Position String Type Expr
    | SAugAssign Position Expr BinOp Expr
    | SExpr Position Expr
    | SPass Position
    | SBreak Position
    | SContinue Position
    | SReturn Position (Maybe Expr)

    -- Comandos compostos
    | SIf Position Expr [Stmt] [(Expr, [Stmt])] (Maybe [Stmt])
    | SWhile Position Expr [Stmt]
    | SFor Position String Expr [Stmt]

    -- Funções
    | SFunction Position String [Param] (Maybe Type) [Stmt]

    -- Classes
    | SClass Position String (Maybe String) [ClassMember]

    deriving (Show, Eq)

data Param
    = Param Position String (Maybe Type)
    deriving (Show, Eq)

data Type
    = TInt
    | TFloat
    | TBool
    | TStr
    | TNone
    | TNamed String
    | TList Type
    | TFunction [Type] Type
    deriving (Show, Eq)

data ClassMember
    = CField Position String Type
    | CMethod Stmt
    deriving (Show, Eq)