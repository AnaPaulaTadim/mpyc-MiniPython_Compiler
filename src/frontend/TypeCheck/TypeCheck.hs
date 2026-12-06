-- Verificador de tipos da MiniPython
module TypeCheck
    ( typeCheck
    , typeCheckErrors
    , TcError (..)
    ) where

import Control.Monad (foldM, forM_, unless)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.Reader (ReaderT, asks, local, runReaderT)
import Control.Monad.State (StateT, get, gets, modify, put, runStateT)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import Data.Functor.Identity (Identity, runIdentity)
import Data.List (intercalate, nub, sortOn)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (isJust)

import ClassEnv
import RDSyntax
import Token (Position (..))
import TypeEnv

-- ReaderT guarda o que não muda (classes, funções, tipo de retorno),
-- StateT guarda as variáveis e os erros, ExceptT para quando dá erro

data TcEnv = TcEnv
    { classEnv   :: ClassEnv                 -- classes do programa
    , funcEnv    :: Map String FunSig        -- funções do programa
    , returnType :: Maybe Ty                 -- tipo de retorno da função atual (Nothing = fora de função)
    , inLoop     :: Bool                     -- dentro de while ou for
    }

data TcState = TcState
    { varCtx   :: VarCtx                     -- variáveis
    , tcErrors :: [TcError]                  -- erros encontrados até agora
    }

type TcM a = ReaderT TcEnv (StateT TcState (ExceptT TcError Identity)) a

runTcM :: TcM a -> Either TcError (a, TcState)
runTcM m = runIdentity (runExceptT (runStateT (runReaderT m env) st))
  where
    env = TcEnv Map.empty Map.empty Nothing False
    st = TcState [Map.empty] []

-- Ponto de entrada: devolve as mensagens já formatadas
typeCheck :: FilePath -> [Stmt] -> Either [String] ()
typeCheck file prog = case typeCheckErrors prog of
    [] -> Right ()
    errs -> Left (map (formatError file) errs)

-- Lista de erros em ordem de linha e coluna
typeCheckErrors :: [Stmt] -> [TcError]
typeCheckErrors prog = case runTcM (tcProgram prog) of
    Left err -> [err]
    Right (_, st) -> sortOn posKey (nub (reverse (tcErrors st)))
  where
    posKey err = (line (errorPosition err), column (errorPosition err))

-- Primeiro guarda todas as classes e funções (assim uma função pode chamar
-- outra que vem depois) e depois verifica o programa
tcProgram :: [Stmt] -> TcM ()
tcProgram prog = do
    classes <- buildClassEnv prog                 -- classes
    local (\env -> env { classEnv = classes }) $ do
        checkClasses
        funcs <- buildFuncEnv prog                -- funções
        local (\env -> env { funcEnv = funcs }) $
            mapM_ tcTopLevel prog

tcTopLevel :: Stmt -> TcM ()
tcTopLevel (SFunction pos name params _ body) = recover () (tcFuncDecl pos name params body)
tcTopLevel (SClass _ name _ members) = recover () (tcClassDecl name members)
tcTopLevel s = tcStmtSafe s

-- Erros

typeError :: Position -> String -> TcM a
typeError pos msg = throwError (TcError pos msg)

-- Guarda o erro e continua
reportError :: Position -> String -> TcM ()
reportError pos msg = modify (\st -> st { tcErrors = TcError pos msg : tcErrors st })

-- Se der erro, guarda o erro e continua (para mostrar todos os erros no final)
recover :: a -> TcM a -> TcM a
recover def m = m `catchError` \err -> do
    modify (\st -> st { tcErrors = err : tcErrors st })
    pure def

mismatchMsg :: String -> Ty -> Ty -> String
mismatchMsg what expected actual =
    "type mismatch in " ++ what ++ ": expected " ++ quote expected ++ ", got " ++ quote actual

argMsg :: Int -> String -> String -> Ty -> String
argMsg i desc expected actual =
    "argument " ++ show i ++ " of " ++ desc ++ " has wrong type: expected " ++ expected
        ++ ", got " ++ quote actual

quote :: Ty -> String
quote t = "'" ++ showTy t ++ "'"

plural :: Int -> String -> String
plural n word = show n ++ " " ++ word ++ (if n == 1 then "" else "s")

-- Contexto de variáveis

-- Executa com um escopo novo e depois volta o contexto de antes
withLocalCtx :: TcM a -> TcM a
withLocalCtx m = do
    st <- get
    let saved = varCtx st
    put st { varCtx = Map.empty : saved }      -- novo escopo
    r <- m
    modify (\st' -> st' { varCtx = saved })    -- volta o contexto
    pure r

-- Adiciona a variável no escopo atual (não pode repetir o nome no mesmo escopo)
addNewVar :: Position -> String -> Ty -> TcM ()
addNewVar pos v t = do
    ctx <- gets varCtx
    if isJust (lookupCurrentScope v ctx)
        then reportError pos ("duplicate declaration of '" ++ v ++ "' in the same scope")
        else modify (\st -> st { varCtx = declareCtx v t (varCtx st) })

-- Procura a variável; se não achar, pode ser o nome de uma função
lookupVar :: Position -> String -> TcM Ty
lookupVar pos v = do
    ctx <- gets varCtx
    case lookupCtx v ctx of
        Just t -> pure t
        Nothing -> do
            funcs <- asks funcEnv
            case Map.lookup v funcs of
                Just sig -> pure (TyFun (sigParams sig) (sigReturn sig))
                Nothing -> typeError pos ("undeclared variable: '" ++ v ++ "'")

-- Anotações de tipo

-- Converte a anotação da AST para Ty
annotationType :: Position -> Type -> TcM Ty
annotationType _ TInt = pure TyInt
annotationType _ TFloat = pure TyFloat
annotationType _ TBool = pure TyBool
annotationType _ TStr = pure TyStr
annotationType _ TNone = pure TyNone
annotationType pos (TList t) = do
    t' <- annotationType pos t
    pure (TyList t')
annotationType pos (TFunction ps r) = do
    ps' <- mapM (annotationType pos) ps
    r' <- annotationType pos r
    pure (TyFun ps' r')
annotationType pos (TNamed n) = do
    cenv <- asks classEnv
    if classExists cenv n
        then pure (TyClass n)
        else if isTypeVarName n
            then pure (TyVar n)
            else typeError pos ("undefined type '" ++ n ++ "'")

-- Tipo de um parâmetro (a anotação é obrigatória)
paramType :: Param -> TcM Ty
paramType (Param pos v Nothing) = typeError pos ("parameter '" ++ v ++ "' needs a type annotation")
paramType (Param pos _ (Just t)) = annotationType pos t

-- Tipo de retorno; se não tiver anotação, é None
returnAnnotation :: Position -> Maybe Type -> TcM Ty
returnAnnotation _ Nothing = pure TyNone
returnAnnotation pos (Just t) = annotationType pos t

-- Compatibilidade de tipos

-- O valor de tipo t1 pode ser usado onde se espera t2?
-- Pode se forem iguais ou se t1 for subclasse de t2
compatible :: Ty -> Ty -> TcM Bool
compatible TyError _ = pure True
compatible _ TyError = pure True
compatible (TyClass d) (TyClass c) = do
    cenv <- asks classEnv
    pure (isSubclass cenv d c)
compatible (TyList a) (TyList b) = pure (a == b || a == TyError || b == TyError)
compatible t1 t2 = pure (t1 == t2)

-- Expressões

tcExp :: Expr -> TcM Ty
tcExp (EInt _ _) = pure TyInt
tcExp (EFloat _ _) = pure TyFloat
tcExp (EBool _ _) = pure TyBool
tcExp (EString _ _) = pure TyStr
tcExp (ENone _) = pure TyNone
tcExp (EVar pos v) = lookupVar pos v
tcExp (EBinOp pos op e1 e2) = do
    ty1 <- tcExp e1
    ty2 <- tcExp e2
    tcBinOp pos (opSymbol op) op ty1 ty2
tcExp (EUnaryOp pos Not e) = do
    ty <- tcExp e
    unless (ty == TyBool || ty == TyError) $
        typeError pos ("operator 'not' requires an operand of type 'bool', got " ++ quote ty)
    pure TyBool
tcExp (EUnaryOp pos op e) = do
    ty <- tcExp e
    let sym = if op == Neg then "-" else "+"
    unless (ty `elem` [TyInt, TyFloat, TyError]) $
        typeError pos ("unary operator '" ++ sym ++ "' requires an operand of type 'int' or 'float', got " ++ quote ty)
    pure ty
tcExp (EConditional _ e1 cond e2) = do                         -- e1 if cond else e2
    _ <- tcExp cond
    ty1 <- tcExp e1
    _ <- tcExp e2
    pure ty1
tcExp (ELambda pos params body) = tcLambda pos params body Nothing
tcExp (ECall pos callee args) = tcCall pos callee args
tcExp (EIndex pos xs i) = do
    txs <- tcExp xs
    ti <- tcExp i
    unless (ti == TyInt || ti == TyError) $
        typeError (exprPosition i) ("index must have type 'int', got " ++ quote ti)
    case txs of
        TyList t -> pure t
        TyStr -> pure TyStr
        TyError -> pure TyError
        _ -> typeError pos ("type " ++ quote txs ++ " is not indexable")
tcExp (EAttribute pos e f) = do
    t <- tcExp e
    cenv <- asks classEnv
    case t of
        TyClass c -> case lookupField cenv c f of             -- procura o campo
            Just ft -> pure ft
            Nothing -> typeError pos ("class '" ++ c ++ "' has no field '" ++ f ++ "'")
        TyError -> pure TyError
        _ -> typeError pos ("attribute access on non-object type " ++ quote t)
tcExp (EList pos es) = tcList pos es Nothing

-- Verifica a expressão sabendo o tipo esperado. Só faz diferença para
-- lambdas (tipo dos parâmetros) e para a lista vazia []
tcExpWith :: Ty -> Expr -> TcM Ty
tcExpWith expected (ELambda pos params body) = tcLambda pos params body (Just expected)
tcExpWith expected (EList pos es) = tcList pos es (Just expected)
tcExpWith _ e = tcExp e

-- Lambda: os tipos dos parâmetros vêm do tipo esperado
tcLambda :: Position -> [String] -> Expr -> Maybe Ty -> TcM Ty
tcLambda pos params body expected = case expected of
    Just (TyFun ps r)
        | length ps /= length params ->
            typeError pos ("lambda has " ++ plural (length params) "parameter"
                ++ ", but a function with " ++ plural (length ps) "parameter" ++ " was expected")
        | otherwise -> do
            tb <- lambdaBody params ps (tcExpWith r body)
            pure (TyFun ps tb)
    _ -> typeError pos "cannot infer the parameter types of the lambda"

-- A lambda enxerga o contexto atual mais os seus parâmetros
lambdaBody :: [String] -> [Ty] -> TcM Ty -> TcM Ty
lambdaBody params ps check = withLocalCtx $ do
    forM_ (zip params ps) $ \(v, t) ->
        modify (\st -> st { varCtx = declareCtx v t (varCtx st) })
    check

-- Lista: todos os elementos do mesmo tipo
tcList :: Position -> [Expr] -> Maybe Ty -> TcM Ty
tcList _ es (Just (TyList t)) = do
    forM_ es $ \e -> do
        te <- tcExpWith t e
        ok <- compatible te t
        unless ok $
            typeError (exprPosition e) ("list element has wrong type: expected " ++ quote t ++ ", got " ++ quote te)
    pure (TyList t)
tcList _ [] _ = pure (TyList TyError)          -- [] sem tipo esperado
tcList _ (e : rest) _ = do
    t <- tcExp e
    forM_ rest $ \x -> do
        tx <- tcExp x
        ok <- compatible tx t
        unless ok $
            typeError (exprPosition x) ("list elements must have the same type: expected " ++ quote t ++ ", got " ++ quote tx)
    pure (TyList t)

-- Operadores

opSymbol :: BinOp -> String
opSymbol op = case op of
    Add -> "+"
    Sub -> "-"
    Mul -> "*"
    Div -> "/"
    FloorDiv -> "//"
    Mod -> "%"
    Pow -> "**"
    Eq -> "=="
    Neq -> "!="
    Lt -> "<"
    Le -> "<="
    Gt -> ">"
    Ge -> ">="
    And -> "and"
    Or -> "or"
    AddAssign -> "+="
    SubAssign -> "-="
    MulAssign -> "*="
    DivAssign -> "/="
    FloorDivAssign -> "//="
    ModAssign -> "%="

-- Operador usado em cada atribuição aumentada (+= usa +, ...)
augBase :: BinOp -> BinOp
augBase AddAssign = Add
augBase SubAssign = Sub
augBase MulAssign = Mul
augBase DivAssign = Div
augBase FloorDivAssign = FloorDiv
augBase ModAssign = Mod
augBase op = op

tcBinOp :: Position -> String -> BinOp -> Ty -> Ty -> TcM Ty
tcBinOp pos sym op ty1 ty2
    | ty1 == TyError || ty2 == TyError = pure (result ty1)
    -- and, or: os dois bool
    | op == And || op == Or = do
        unless (ty1 == TyBool && ty2 == TyBool) $
            typeError pos ("operator '" ++ sym ++ "' requires operands of type 'bool', got " ++ got)
        pure TyBool
    -- // e %: só int
    | op == FloorDiv || op == Mod = do
        unless (ty1 == TyInt && ty2 == TyInt) $
            typeError pos ("operator '" ++ sym ++ "' requires operands of type 'int', got " ++ got)
        pure TyInt
    -- + aceita int, float e str (concatenação)
    | op == Add = do
        unless (ty1 == ty2 && ty1 `elem` [TyInt, TyFloat, TyStr]) $
            typeError pos ("operator '" ++ sym ++ "' requires operands of the same type (int, float or str), got " ++ got)
        pure ty1
    -- comparações: int, float ou str; o resultado é bool
    | op `elem` [Eq, Neq, Lt, Le, Gt, Ge] = do
        unless (ty1 == ty2 && ty1 `elem` [TyInt, TyFloat, TyStr]) $
            typeError pos ("operator '" ++ sym ++ "' requires operands of the same type (int, float or str), got " ++ got)
        pure TyBool
    -- -, *, / e **: int ou float (int / int dá float)
    | otherwise = do
        unless (ty1 == ty2 && ty1 `elem` [TyInt, TyFloat]) $
            typeError pos ("operator '" ++ sym ++ "' requires operands of the same type (int or float), got " ++ got)
        pure (result ty1)
  where
    got = quote ty1 ++ " and " ++ quote ty2
    result t
        | op `elem` [Eq, Neq, Lt, Le, Gt, Ge, And, Or] = TyBool
        | op == Div = TyFloat
        | otherwise = t

-- Chamadas

builtinNames :: [String]
builtinNames = ["print", "input", "int", "float", "str", "bool", "len", "range", "append"]

tcCall :: Position -> Expr -> [Expr] -> TcM Ty
tcCall pos callee args = case callee of
    EVar vpos name -> do
        ctx <- gets varCtx
        funcs <- asks funcEnv
        cenv <- asks classEnv
        case lookupCtx name ctx of
            Just t -> callValue pos ("function '" ++ name ++ "'") t args   -- variável que guarda função
            Nothing -> case Map.lookup name funcs of
                Just sig -> callFunction pos name sig args                -- função do programa
                Nothing
                    | name `elem` builtinNames -> tcBuiltin pos name args
                    | classExists cenv name -> tcConstructor pos name args
                    | otherwise -> typeError vpos ("undeclared function: '" ++ name ++ "'")
    -- Pai.metodo(self, ...)
    EAttribute _ obj@(EVar _ cname) m -> do
        ctx <- gets varCtx
        cenv <- asks classEnv
        if lookupCtx cname ctx == Nothing && classExists cenv cname
            then tcQualifiedCall pos cname m args
            else tcMethodCall pos obj m args
    -- obj.metodo(...)
    EAttribute _ obj m -> tcMethodCall pos obj m args
    -- outra expressão que dá uma função, ex: f(1)(2)
    _ -> do
        t <- tcExp callee
        callValue pos "function" t args

-- Chamada de função. Se tiver variável de tipo (a, b...), descobre o valor
-- delas pelos argumentos
callFunction :: Position -> String -> FunSig -> [Expr] -> TcM Ty
callFunction pos name sig args
    | null (typeVars (TyFun (sigParams sig) (sigReturn sig))) = do
        checkArgs pos desc (sigParams sig) args
        pure (sigReturn sig)
    | otherwise = do
        s <- checkPolyArgs pos desc (sigParams sig) args
        pure (substTy s (sigReturn sig))
  where
    desc = "function '" ++ name ++ "'"

-- Chama um valor que tem tipo de função
callValue :: Position -> String -> Ty -> [Expr] -> TcM Ty
callValue pos desc t args = case t of
    TyFun ps r -> do
        checkArgs pos desc ps args
        pure r
    TyError -> pure TyError
    _ -> typeError pos (desc ++ " is not a function (type " ++ quote t ++ ")")

-- Confere a quantidade e o tipo dos argumentos (lambdas por último)
checkArgs :: Position -> String -> [Ty] -> [Expr] -> TcM ()
checkArgs pos desc paramTys args = do
    checkArity pos desc paramTys args
    let numbered = zip3 [1 ..] paramTys args
    mapM_ checkArg ([a | a@(_, _, e) <- numbered, not (isLambda e)]
                 ++ [a | a@(_, _, e) <- numbered, isLambda e])
  where
    checkArg (i, pty, arg) = do
        t <- tcExpWith pty arg
        ok <- compatible t pty
        unless ok $ typeError (exprPosition arg) (argMsg i desc (quote pty) t)

checkArity :: Position -> String -> [Ty] -> [Expr] -> TcM ()
checkArity pos desc paramTys args =
    unless (length args == length paramTys) $
        typeError pos (desc ++ " expects " ++ plural (length paramTys) "argument" ++ ", got " ++ show (length args))

isLambda :: Expr -> Bool
isLambda (ELambda {}) = True
isLambda _ = False

-- Argumentos de uma função polimórfica. Vai montando o mapa com o valor de
-- cada variável de tipo (ex: a = int). Primeiro os argumentos normais,
-- depois as lambdas, que precisam saber o tipo dos parâmetros.
checkPolyArgs :: Position -> String -> [Ty] -> [Expr] -> TcM (Map String Ty)
checkPolyArgs pos desc paramTys args = do
    checkArity pos desc paramTys args
    let numbered = zip3 [1 ..] paramTys args
    s1 <- foldM checkArg Map.empty [a | a@(_, _, e) <- numbered, not (isLambda e)]
    foldM checkLambdaArg s1 [a | a@(_, _, e) <- numbered, isLambda e]
  where
    checkArg s (i, pty, arg) = do
        t <- tcExpWith (substTy s pty) arg
        case matchTy s pty t of
            Just s' -> pure s'
            Nothing -> typeError (exprPosition arg) (argMsg i desc (quote (substTy s pty)) t)

    checkLambdaArg s (i, TyFun ps r, arg@(ELambda lpos params body))
        | length ps /= length params =
            typeError lpos ("lambda has " ++ plural (length params) "parameter"
                ++ ", but a function with " ++ plural (length ps) "parameter" ++ " was expected")
        | otherwise = do
            let ps' = map (substTy s) ps              -- tipo dos parâmetros já descoberto
            tb <- lambdaBody params ps' (tcExp body)
            case matchTy s r tb of
                Just s' -> pure s'
                Nothing -> typeError (exprPosition arg) (argMsg i desc (quote (substTy s (TyFun ps r))) (TyFun ps' tb))
    checkLambdaArg s a = checkArg s a

-- Funções primitivas (casos especiais)
tcBuiltin :: Position -> String -> [Expr] -> TcM Ty
tcBuiltin pos "print" args = do                -- print(str) -> None
    checkArgs pos "function 'print'" [TyStr] args
    pure TyNone
tcBuiltin pos "input" args = do                -- input() -> str
    checkArgs pos "function 'input'" [] args
    pure TyStr
tcBuiltin pos "int" args = conversion pos "int" [TyStr, TyFloat] TyInt args
tcBuiltin pos "float" args = conversion pos "float" [TyStr, TyInt] TyFloat args
tcBuiltin pos "str" args = conversion pos "str" [TyInt, TyFloat, TyBool] TyStr args
tcBuiltin pos "bool" args = conversion pos "bool" [TyInt] TyBool args
tcBuiltin pos "len" args = do                  -- len(list[T] ou str) -> int
    arg <- oneArg pos "len" args
    t <- tcExp arg
    case t of
        TyList _ -> pure TyInt
        TyStr -> pure TyInt
        TyError -> pure TyInt
        _ -> typeError (exprPosition arg) (argMsg 1 "function 'len'" "'list[T]' or 'str'" t)
tcBuiltin pos "range" args = do                -- range(int[, int[, int]]) -> list[int]
    unless (length args >= 1 && length args <= 3) $
        typeError pos ("function 'range' expects 1 to 3 arguments, got " ++ show (length args))
    checkArgs pos "function 'range'" (map (const TyInt) args) args
    pure (TyList TyInt)
tcBuiltin pos "append" [xs, e] = do            -- append(list[T], T) -> None
    t <- tcExp xs
    case t of
        TyList el -> appendElement "function 'append'" 2 el e
        TyError -> pure TyNone
        _ -> typeError (exprPosition xs) (argMsg 1 "function 'append'" "'list[T]'" t)
tcBuiltin pos "append" args =
    typeError pos ("function 'append' expects 2 arguments, got " ++ show (length args))
tcBuiltin pos name _ = typeError pos ("undeclared function: '" ++ name ++ "'")

-- Primitiva com um argumento só
oneArg :: Position -> String -> [Expr] -> TcM Expr
oneArg _ _ [a] = pure a
oneArg pos name args = typeError pos ("function '" ++ name ++ "' expects 1 argument, got " ++ show (length args))

-- int, float, str e bool: o argumento precisa ser de um dos tipos aceitos
conversion :: Position -> String -> [Ty] -> Ty -> [Expr] -> TcM Ty
conversion pos name accepted result args = do
    arg <- oneArg pos name args
    t <- tcExp arg
    unless (t `elem` (TyError : accepted)) $
        typeError (exprPosition arg) (argMsg 1 ("function '" ++ name ++ "'") (orList (map quote accepted)) t)
    pure result
  where
    orList [x] = x
    orList xs = intercalate ", " (init xs) ++ " or " ++ last xs

-- O elemento do append precisa ter o tipo dos elementos da lista
appendElement :: String -> Int -> Ty -> Expr -> TcM Ty
appendElement desc i el e = do
    t <- tcExpWith el e
    ok <- compatible t el
    unless ok $ typeError (exprPosition e) (argMsg i desc (quote el) t)
    pure TyNone

-- C(args) usa os parâmetros do __init__ (dela ou herdado)
tcConstructor :: Position -> String -> [Expr] -> TcM Ty
tcConstructor pos c args = do
    cenv <- asks classEnv
    let ps = maybe [] methodParams (lookupMethod cenv c "__init__")
    checkArgs pos ("constructor of class '" ++ c ++ "'") ps args
    pure (TyClass c)

-- obj.m(args): o método tem que existir na classe ou numa classe pai
tcMethodCall :: Position -> Expr -> String -> [Expr] -> TcM Ty
tcMethodCall pos obj m args = do
    t <- tcExp obj
    cenv <- asks classEnv
    case t of
        TyClass c -> case lookupMethod cenv c m of
            Just mi -> do
                checkArgs pos ("method '" ++ m ++ "'") (methodParams mi) args
                pure (methodReturn mi)
            Nothing -> typeError pos ("class '" ++ c ++ "' has no method '" ++ m ++ "'")
        -- xs.append(e) é o mesmo que append(xs, e)
        TyList el | m == "append" -> case args of
            [e] -> appendElement "method 'append'" 1 el e
            _ -> typeError pos ("method 'append' expects 1 argument, got " ++ show (length args))
        TyError -> pure TyError
        _ -> typeError pos ("type " ++ quote t ++ " has no method '" ++ m ++ "'")

-- Pai.m(self, args): self entra como primeiro argumento
tcQualifiedCall :: Position -> String -> String -> [Expr] -> TcM Ty
tcQualifiedCall pos c m args = do
    cenv <- asks classEnv
    case lookupMethod cenv c m of
        Nothing -> typeError pos ("class '" ++ c ++ "' has no method '" ++ m ++ "'")
        Just mi -> do
            checkArgs pos ("method '" ++ c ++ "." ++ m ++ "'") (TyClass c : methodParams mi) args
            pure (methodReturn mi)

-- Comandos

-- Verifica o comando; se der erro, guarda e segue para o próximo
tcStmtSafe :: Stmt -> TcM ()
tcStmtSafe s = recover () (tcStmt s)

-- Bloco com escopo próprio
tcBlock :: [Stmt] -> TcM ()
tcBlock ss = withLocalCtx (mapM_ tcStmtSafe ss)

tcStmt :: Stmt -> TcM ()
tcStmt (SAnnAssign pos v ann e) = do                           -- x: T = e
    t <- recover TyError (annotationType pos ann)
    recover () $ do
        t' <- tcExpWith t e
        ok <- compatible t' t
        unless ok $ typeError pos (mismatchMsg ("declaration of '" ++ v ++ "'") t t')
    addNewVar pos v t
tcStmt (SAssign _ (EVar tpos v) e) = do
    ctx <- gets varCtx
    case lookupCtx v ctx of
        Just t -> do                                           -- x = e
            t' <- tcExpWith t e
            ok <- compatible t' t
            unless ok $ typeError tpos (mismatchMsg ("assignment to '" ++ v ++ "'") t t')
        Nothing -> do                                          -- declaração sem anotação: o tipo vem de e
            t' <- recover TyError (tcExp e)
            addNewVar tpos v t'
tcStmt (SAssign _ (EIndex _ xs i) e) = do                      -- xs[i] = e
    txs <- tcExp xs
    ti <- tcExp i
    unless (ti == TyInt || ti == TyError) $
        typeError (exprPosition i) ("index must have type 'int', got " ++ quote ti)
    case txs of
        TyList t -> do
            t' <- tcExpWith t e
            ok <- compatible t' t
            unless ok $ typeError (exprPosition xs) (mismatchMsg "assignment to list element" t t')
        TyError -> pure ()
        _ -> typeError (exprPosition xs) ("type " ++ quote txs ++ " is not indexable")
tcStmt (SAssign _ (EAttribute _ obj f) e) = do                 -- obj.f = e
    t <- tcExp obj
    cenv <- asks classEnv
    case t of
        TyClass c -> case lookupField cenv c f of              -- procura o campo
            Nothing -> typeError (exprPosition obj) ("class '" ++ c ++ "' has no field '" ++ f ++ "'")
            Just ft -> do
                t' <- tcExpWith ft e
                ok <- compatible t' ft
                unless ok $ typeError (exprPosition obj) (mismatchMsg ("assignment to field '" ++ f ++ "'") ft t')
        TyError -> pure ()
        _ -> typeError (exprPosition obj) ("attribute access on non-object type " ++ quote t)
tcStmt (SAssign _ target _) = typeError (exprPosition target) "invalid assignment target"
tcStmt (SAugAssign pos target op e) = do                       -- x += e, x -= e, ...
    t <- tcExp target
    t' <- tcExp e
    _ <- tcBinOp pos (opSymbol op) (augBase op) t t'
    pure ()
tcStmt (SExpr _ e) = do
    _ <- tcExp e
    pure ()
tcStmt (SPass _) = pure ()
tcStmt (SBreak pos) = do                                       -- break só dentro de laço
    loop <- asks inLoop
    unless loop $ typeError pos "'break' outside a loop"
tcStmt (SContinue pos) = do                                    -- continue só dentro de laço
    loop <- asks inLoop
    unless loop $ typeError pos "'continue' outside a loop"
tcStmt (SReturn pos Nothing) = do                              -- return sem valor
    mrt <- asks returnType
    case mrt of
        Nothing -> typeError pos "'return' outside a function"
        Just TyNone -> pure ()
        Just TyError -> pure ()
        Just t -> typeError pos ("'return' with no value in function returning " ++ quote t)
tcStmt (SReturn pos (Just e)) = do                             -- return com valor
    mrt <- asks returnType
    case mrt of
        Nothing -> typeError pos "'return' outside a function"
        Just t -> do
            t' <- tcExpWith t e
            ok <- compatible t' t
            unless ok $ typeError pos ("return type mismatch: expected " ++ quote t ++ ", got " ++ quote t')
tcStmt (SIf _ cond b1 elifs mb2) = do
    _ <- recover TyError (tcExp cond)
    tcBlock b1
    forM_ elifs $ \(c, b) -> do
        _ <- recover TyError (tcExp c)
        tcBlock b
    case mb2 of
        Just b2 -> tcBlock b2
        Nothing -> pure ()
tcStmt (SWhile _ cond body) = do
    _ <- recover TyError (tcExp cond)
    local (\env -> env { inLoop = True }) (tcBlock body)
tcStmt (SFor pos v e body) = do
    t <- recover TyError (tcExp e)
    let elemTy = case t of
            TyList el -> el
            _ -> TyError
    withLocalCtx $ do                          -- a variável do for fica num escopo novo
        addNewVar pos v elemTy
        local (\env -> env { inLoop = True }) (tcBlock body)
tcStmt (SFunction pos name params mret body) = do              -- função local (dentro de outra)
    ps <- mapM (recover TyError . paramType) params
    rt <- recover TyError (returnAnnotation pos mret)
    let fty = TyFun ps rt
    addNewVar pos name fty
    checkFunctionBody pos ("function '" ++ name ++ "'") (zip params ps) rt body [(name, fty)]
tcStmt (SClass _ _ _ _) = pure ()

-- Funções

-- Guarda a assinatura de todas as funções do programa
buildFuncEnv :: [Stmt] -> TcM (Map String FunSig)
buildFuncEnv prog = foldM addSig Map.empty prog
  where
    addSig funcs (SFunction pos name params mret _) = do
        cenv <- asks classEnv
        if Map.member name funcs || classExists cenv name
            then do
                reportError pos ("duplicate declaration of '" ++ name ++ "' in the same scope")
                pure funcs
            else do
                ps <- mapM (recover TyError . paramType) params
                rt <- recover TyError (returnAnnotation pos mret)
                pure (Map.insert name (FunSig ps rt pos) funcs)
    addSig funcs _ = pure funcs

-- Verifica uma função do programa
tcFuncDecl :: Position -> String -> [Param] -> [Stmt] -> TcM ()
tcFuncDecl pos name params body = do
    funcs <- asks funcEnv
    case Map.lookup name funcs of
        Just sig | sigPos sig == pos ->
            checkFunctionBody pos ("function '" ++ name ++ "'") (zip params (sigParams sig)) (sigReturn sig) body []
        _ -> pure ()                               -- def repetido (o erro já foi dado)

-- Verifica o corpo da função só com os parâmetros no contexto
checkFunctionBody :: Position -> String -> [(Param, Ty)] -> Ty -> [Stmt] -> [(String, Ty)] -> TcM ()
checkFunctionBody pos what binds rt body extra = do
    saved <- gets varCtx
    let initCtx = Map.fromList (extra ++ [(v, t) | (Param _ v _, t) <- binds])
    modify (\st -> st { varCtx = [initCtx] })
    local (\env -> env { returnType = Just rt, inLoop = False }) $
        mapM_ tcStmtSafe body
    modify (\st -> st { varCtx = saved })
    -- se não for None, precisa de return em todos os caminhos
    unless (rt == TyNone || rt == TyError || alwaysReturns body) $
        reportError pos (what ++ " must return a value of type " ++ quote rt ++ " on all paths")

-- Todos os caminhos terminam em return?
-- (laços não contam, porque podem não executar nenhuma vez)
alwaysReturns :: [Stmt] -> Bool
alwaysReturns [] = False
alwaysReturns (SReturn _ _ : _) = True
alwaysReturns (SIf _ _ b1 elifs (Just b2) : rest) =
    (alwaysReturns b1 && all (alwaysReturns . snd) elifs && alwaysReturns b2) || alwaysReturns rest
alwaysReturns (_ : rest) = alwaysReturns rest

-- Classes

-- Guarda a classe pai, os campos e os métodos de cada classe
buildClassEnv :: [Stmt] -> TcM ClassEnv
buildClassEnv prog = do
    let decls = [(pos, name, parent, members) | SClass pos name parent members <- prog]
    -- primeiro só os nomes, para as anotações poderem usar qualquer classe
        names = Map.fromList [(name, ClassInfo parent Map.empty [] Map.empty pos) | (pos, name, parent, _) <- decls]
    infos <- local (\env -> env { classEnv = names }) (mapM buildClassInfo decls)
    pure (Map.fromList infos)

buildClassInfo :: (Position, String, Maybe String, [ClassMember]) -> TcM (String, ClassInfo)
buildClassInfo (pos, name, parent, members) = do
    fieldList <- mapM fieldType [(fp, f, t) | CField fp f t <- members]
    methodList <- mapM methodSig [s | CMethod s <- members]
    pure (name, ClassInfo parent (Map.fromList fieldList) (map fst fieldList) (Map.fromList (concat methodList)) pos)
  where
    fieldType (fp, f, ann) = do
        t <- recover TyError (annotationType fp ann)
        pure (f, t)
    methodSig (SFunction mpos m params mret _) = do
        ps <- mapM (recover TyError . paramType) (drop 1 params)    -- tira o self
        rt <- recover TyError (returnAnnotation mpos mret)
        pure [(m, MethodInfo ps rt mpos name)]
    methodSig _ = pure []

-- A classe pai precisa existir e o override precisa manter a assinatura
checkClasses :: TcM ()
checkClasses = do
    cenv <- asks classEnv
    forM_ (Map.toList cenv) $ \(name, info) ->
        case parentClass info of
            Nothing -> pure ()
            Just p
                | not (classExists cenv p) ->
                    reportError (classPos info) ("undefined parent class '" ++ p ++ "' of class '" ++ name ++ "'")
                | otherwise -> checkOverrides name info

-- Método sobrescrito tem que ter os mesmos tipos (menos o __init__)
checkOverrides :: String -> ClassInfo -> TcM ()
checkOverrides name info = do
    cenv <- asks classEnv
    forM_ (Map.toList (methods info)) $ \(m, mi) ->
        case overriddenMethod cenv name m of
            Just parentMi | m /= "__init__" && methodType mi /= methodType parentMi ->
                reportError (methodPos mi)
                    ("method '" ++ m ++ "' of class '" ++ name ++ "' overrides '" ++ methodOwner parentMi
                        ++ "." ++ m ++ "' with a different signature: expected " ++ quote (methodType parentMi)
                        ++ ", got " ++ quote (methodType mi))
            _ -> pure ()

-- Verifica os métodos da classe (self tem o tipo da classe)
tcClassDecl :: String -> [ClassMember] -> TcM ()
tcClassDecl name members = do
    cenv <- asks classEnv
    case Map.lookup name cenv of
        Just info -> forM_ [s | CMethod s <- members] (tcMethod name info)
        Nothing -> pure ()

tcMethod :: String -> ClassInfo -> Stmt -> TcM ()
tcMethod cname info (SFunction mpos m params _ body) =
    case Map.lookup m (methods info) of
        Just mi -> checkFunctionBody mpos ("method '" ++ m ++ "'") (zip (drop 1 params) (methodParams mi))
                       (methodReturn mi) body [("self", TyClass cname)]
        Nothing -> pure ()
tcMethod _ _ _ = pure ()
