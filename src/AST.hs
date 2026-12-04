-- Conversão da AST da MiniPython para Data.Tree, para uma saída ASCII estável
-- Os rótulos são montados explicitamente em vez de depender da saída do Show derivado
module AST
    ( Program
    , toTree
    , stmtToTree
    , exprToTree
    , typeToTree
    , printProgram
    ) where

import Data.List (intercalate)
import Data.Tree (Tree (..), drawTree)

import RDSyntax

type Program = [Stmt]

leaf :: String -> Tree String
leaf label = Node label []

block :: String -> [Stmt] -> Tree String
block name stmts = Node name (map stmtToTree stmts)

printProgram :: Program -> IO ()
printProgram = putStrLn . drawTree . toTree

-- Programa

toTree :: Program -> Tree String
toTree stmts = Node "Program" (map stmtToTree stmts)

-- Comandos

stmtToTree :: Stmt -> Tree String
stmtToTree stmt = case stmt of
    -- Atribuições com anotação usam o mesmo formato de árvore das atribuições de variável
    SAnnAssign _ name _ value ->
        Node ("SAssign " ++ name) [exprToTree value]

    SAssign _ (EVar _ name) value ->
        Node ("SAssign " ++ name) [exprToTree value]

    SAssign _ target value ->
        Node "SAssign" [exprToTree target, exprToTree value]

    SAugAssign _ (EVar _ name) op value ->
        Node ("SAugAssign " ++ name ++ " " ++ binOpName op) [exprToTree value]

    SAugAssign _ target op value ->
        Node ("SAugAssign " ++ binOpName op) [exprToTree target, exprToTree value]

    SExpr _ e      -> Node "SExpr" [exprToTree e]
    SPass _        -> leaf "SPass"
    SBreak _       -> leaf "SBreak"
    SContinue _    -> leaf "SContinue"

    SReturn _ Nothing  -> leaf "SReturn"
    SReturn _ (Just e) -> Node "SReturn" [exprToTree e]

    SIf _ cond thenBody elifs elseBody ->
        Node "SIf" $
            [ exprToTree cond
            , block "Then" thenBody
            ]
            ++ [ Node "Elif" [exprToTree c, block "Then" b] | (c, b) <- elifs ]
            ++ [ block "Else" b | Just b <- [elseBody] ]

    SWhile _ cond body ->
        Node "SWhile" [exprToTree cond, block "Body" body]

    SFor _ var iter body ->
        Node ("SFor " ++ var) [exprToTree iter, block "Body" body]

    SFunction _ name params ret body ->
        Node ("SFunction " ++ name) (functionChildren params ret body)

    SClass _ name super members ->
        Node (classLabel name super) (map memberToTree members)

-- Filhos compartilhados pelos nós de função e de método
functionChildren :: [Param] -> Maybe Type -> [Stmt] -> [Tree String]
functionChildren params ret body =
    [ Node "Params" (map paramToTree params) ]
    ++ [ Node "Return" [typeToTree t] | Just t <- [ret] ]
    ++ [ block "Body" body ]

paramToTree :: Param -> Tree String
paramToTree (Param _ name ty) =
    Node ("Param " ++ name) [ typeToTree t | Just t <- [ty] ]

classLabel :: String -> Maybe String -> String
classLabel name Nothing      = "SClass " ++ name
classLabel name (Just super) = "SClass " ++ name ++ "(" ++ super ++ ")"

memberToTree :: ClassMember -> Tree String
memberToTree (CField _ name ty) = Node ("CField " ++ name) [typeToTree ty]
memberToTree (CMethod (SFunction _ name params ret body)) =
    Node ("CMethod " ++ name) (functionChildren params ret body)
memberToTree (CMethod other) = Node "CMethod" [stmtToTree other]

-- Tipos

typeToTree :: Type -> Tree String
typeToTree ty = case ty of
    TInt           -> leaf "TInt"
    TFloat         -> leaf "TFloat"
    TBool          -> leaf "TBool"
    TStr           -> leaf "TStr"
    TNone          -> leaf "TNone"
    TNamed name    -> leaf ("TNamed " ++ name)
    TList elemTy   -> Node "TList" [typeToTree elemTy]
    TFunction ps r -> Node "TFunction"
                          [ Node "Params" (map typeToTree ps)
                          , Node "Return" [typeToTree r]
                          ]

-- Expressões

exprToTree :: Expr -> Tree String
exprToTree expr = case expr of
    EInt _ n    -> leaf ("EInt " ++ show n)
    EFloat _ d  -> leaf ("EFloat " ++ show d)
    EBool _ b   -> leaf ("EBool " ++ boolName b)
    EString _ s -> leaf ("EString " ++ show s)
    EVar _ name -> leaf ("EVar " ++ name)
    ENone _     -> leaf "ENone"

    EBinOp _ op l r ->
        Node ("EBinOp " ++ binOpName op) [exprToTree l, exprToTree r]

    EUnaryOp _ op e ->
        Node ("EUnaryOp " ++ unaryOpName op) [exprToTree e]

    EConditional _ yes cond no ->
        Node "EConditional" (map exprToTree [yes, cond, no])

    ELambda _ params body ->
        Node (unwords' ("ELambda" : [intercalate ", " params | not (null params)]))
             [exprToTree body]

    ECall _ f args ->
        Node "ECall" (exprToTree f : map exprToTree args)

    EIndex _ e i ->
        Node "EIndex" [exprToTree e, exprToTree i]

    EAttribute _ e name ->
        Node ("EAttribute " ++ name) [exprToTree e]

    EList _ es ->
        Node "EList" (map exprToTree es)
  where
    unwords' = intercalate " "

-- Rótulos explícitos usados pela representação em árvore

boolName :: Bool -> String
boolName True  = "True"
boolName False = "False"

binOpName :: BinOp -> String
binOpName op = case op of
    Add            -> "Add"
    Sub            -> "Sub"
    Mul            -> "Mul"
    Div            -> "Div"
    FloorDiv       -> "FloorDiv"
    Mod            -> "Mod"
    Pow            -> "Pow"
    Eq             -> "Eq"
    Neq            -> "Neq"
    Lt             -> "Lt"
    Le             -> "Le"
    Gt             -> "Gt"
    Ge             -> "Ge"
    And            -> "And"
    Or             -> "Or"
    AddAssign      -> "AddAssign"
    SubAssign      -> "SubAssign"
    MulAssign      -> "MulAssign"
    DivAssign      -> "DivAssign"
    FloorDivAssign -> "FloorDivAssign"
    ModAssign      -> "ModAssign"

unaryOpName :: UnaryOp -> String
unaryOpName op = case op of
    Not -> "Not"
    Neg -> "Neg"
    Pos -> "Pos"