module TypeCheck
    ( typeCheck
    , typeCheckErrors
    , TcError (..)
    ) where

import Control.Monad (foldM, forM_, unless, void, when)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.Reader (ReaderT, asks, local, runReaderT)
import Control.Monad.State (StateT, gets, modify, runStateT)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import Data.Functor.Identity (Identity, runIdentity)
import Data.List (intercalate, nub, partition, sortOn)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import qualified Data.Set as Set

import ClassEnv
import RDSyntax
import Token (Position (..))
import TypeEnv

-- ---------------------------------------------------------------------------
-- Mônada de verificação
-- ---------------------------------------------------------------------------

data TcEnv = TcEnv
    { classEnv     :: ClassEnv               -- Delta
    , funcEnv      :: Map String FunSig      -- Phi
    , returnType   :: Maybe Ty               -- rho_ret (Nothing: fora de função)
    , currentClass :: Maybe String           -- classe do método corrente
    , inLoop       :: Bool                   -- dentro de while/for
    }

data TcState = TcState
    { varCtx      :: VarCtx                  -- Gamma
    , subst       :: Map Int Ty              -- substituição da inferência
    , nextMeta    :: Int
    , tcErrors    :: [TcError]               -- erros acumulados
    , declaredTop :: Set String              -- funções/classes já declaradas
    , generalized :: Set String              -- funções já verificadas (generalizáveis)
    }

type TcM a = ReaderT TcEnv (StateT TcState (ExceptT TcError Identity)) a

initialEnv :: TcEnv
initialEnv = TcEnv
    { classEnv = Map.empty
    , funcEnv = Map.empty
    , returnType = Nothing
    , currentClass = Nothing
    , inLoop = False
    }

initialState :: TcState
initialState = TcState
    { varCtx = emptyCtx
    , subst = Map.empty
    , nextMeta = 0
    , tcErrors = []
    , declaredTop = Set.empty
    , generalized = Set.empty
    }

runTcM :: TcM a -> Either TcError (a, TcState)
runTcM m = runIdentity (runExceptT (runStateT (runReaderT m initialEnv) initialState))

-- ---------------------------------------------------------------------------
-- Ponto de entrada
-- ---------------------------------------------------------------------------

-- Devolve as mensagens formatadas (<arquivo>:<linha>:<coluna>: error: ...)
typeCheck :: FilePath -> [Stmt] -> Either [String] ()
typeCheck file prog = case typeCheckErrors prog of
    [] -> Right ()
    errs -> Left (map (formatError file) errs)

-- Erros em ordem de posição 
typeCheckErrors :: [Stmt] -> [TcError]
typeCheckErrors prog = case runTcM (tcProgram prog) of
    Left err -> [err]
    Right (_, st) -> sortOn errKey (nub (reverse (tcErrors st)))
  where
    errKey err = let pos = errorPosition err in (line pos, column pos)

tcProgram :: [Stmt] -> TcM ()
tcProgram prog = do
    delta <- buildClassEnv prog                     -- constrói Delta
    local (\env -> env { classEnv = delta }) $ do
        validateClasses
        phi <- buildFuncEnv prog                    -- constrói Phi
        local (\env -> env { funcEnv = phi }) $
            mapM_ tcTopLevel prog

-- Funções e classes já estão em Φ e Δ (permitindo recursão e referência
-- mútua entre corpos); as instruções de nível superior são verificadas na
-- ordem em que aparecem.
tcTopLevel :: Stmt -> TcM ()
tcTopLevel s = case s of
    SFunction pos name params _ body -> do
        markDeclared name
        recover () (tcFuncDecl pos name params body)
    SClass pos name _ members -> do
        markDeclared name
        recover () (tcClassDecl pos name members)
    _ -> tcStmtSafe s

markDeclared :: String -> TcM ()
markDeclared name = modify (\st -> st { declaredTop = Set.insert name (declaredTop st) })

-- ---------------------------------------------------------------------------
-- Erros
-- ---------------------------------------------------------------------------

typeError :: Position -> String -> TcM a
typeError pos msg = throwError (TcError pos msg)

-- Registra um erro sem interromper a verificação
reportError :: Position -> String -> TcM ()
reportError pos msg = modify (\st -> st { tcErrors = TcError pos msg : tcErrors st })

-- Executa m; se m lançar um erro, registra-o e devolve o valor padrão
recover :: a -> TcM a -> TcM a
recover def m = m `catchError` \err -> do
    modify (\st -> st { tcErrors = err : tcErrors st })
    pure def

mismatchMsg :: String -> String -> String -> String
mismatchMsg what expected actual =
    "type mismatch in " ++ what ++ ": expected '" ++ expected ++ "', got '" ++ actual ++ "'"

plural :: Int -> String -> String
plural n word = show n ++ " " ++ word ++ (if n == 1 then "" else "s")

-- 'a', 'b' or 'c'
quoteOr :: [String] -> String
quoteOr names = case reverse (map (\n -> "'" ++ n ++ "'") names) of
    [] -> ""
    [x] -> x
    (x : rest) -> intercalate ", " (reverse rest) ++ " or " ++ x

-- ---------------------------------------------------------------------------
-- Contexto de variáveis (Γ)
-- ---------------------------------------------------------------------------

-- TWhile: salva o contexto, verifica e restaura o contexto original
withLocalCtx :: TcM a -> TcM a
withLocalCtx m = do
    ctx <- gets varCtx            -- salva o contexto atual
    r <- m                        -- verifica o bloco
    modify (\st -> st { varCtx = ctx })  -- restaura o contexto original
    pure r

openScope :: TcM ()
openScope = modify (\st -> st { varCtx = enterScope (varCtx st) })

-- Γ[x ↦ T]: proíbe duas declarações do mesmo nome no mesmo escopo 
addNewVar :: Position -> String -> Ty -> TcM ()
addNewVar pos v t = do
    ctx <- gets varCtx
    phi <- asks funcEnv
    cenv <- asks classEnv
    rt <- asks returnType
    let topLevelName = isNothing rt && isGlobalScope ctx
            && (Map.member v phi || classExists cenv v)
    if v == "self"
        then reportError pos "cannot assign to 'self'"
        else if isJust (lookupCurrentScope v ctx) || topLevelName
            then reportError pos ("duplicate declaration of '" ++ v ++ "' in the same scope")
            else modify (\st -> st { varCtx = declareCtx v t (varCtx st) })

-- (T-Var): x ∈ dom(Γ); senão, função de Φ, classe ou erro
lookupVar :: Position -> String -> TcM Ty
lookupVar pos v = do
    ctx <- gets varCtx
    case lookupCtx v ctx of
        Just t -> pure t
        Nothing -> do
            phi <- asks funcEnv
            cenv <- asks classEnv
            cls <- asks currentClass
            case Map.lookup v phi of
                Just sig -> do
                    checkDeclaredTop pos v
                    instantiate v sig
                Nothing
                    | v == "self" && isNothing cls -> typeError pos "'self' used outside a method"
                    | v `elem` builtinNames ->
                        typeError pos ("builtin function '" ++ v ++ "' cannot be used as a value")
                    | classExists cenv v ->
                        typeError pos ("class '" ++ v ++ "' cannot be used as a value")
                    | otherwise -> typeError pos ("undeclared variable: '" ++ v ++ "'")

-- No nível superior, funções e classes só podem ser usadas após a declaração
checkDeclaredTop :: Position -> String -> TcM ()
checkDeclaredTop pos name = do
    rt <- asks returnType
    decl <- gets declaredTop
    when (isNothing rt && not (Set.member name decl)) $
        typeError pos ("'" ++ name ++ "' used before its declaration")

-- ---------------------------------------------------------------------------
-- Anotações de tipo
-- ---------------------------------------------------------------------------

annotationType :: Position -> Type -> TcM Ty
annotationType pos ann = case ann of
    TInt -> pure TyInt
    TFloat -> pure TyFloat
    TBool -> pure TyBool
    TStr -> pure TyStr
    TNone -> pure TyNone
    TList a -> TyList <$> annotationType pos a
    TFunction ps r -> TyFun <$> mapM (annotationType pos) ps <*> annotationType pos r
    TNamed n -> do
        cenv <- asks classEnv
        if classExists cenv n
            then pure (TyClass n)
            else if isTypeVarName n
                then pure (TyRigid n)          -- variável de tipo 
                else typeError pos ("undefined type '" ++ n ++ "'")

-- Parâmetro sem anotação recebe uma variável de inferência
paramType :: Param -> TcM Ty
paramType (Param pos _ mt) = maybe freshMeta (annotationType pos) mt

-- ---------------------------------------------------------------------------
-- Inferência: variáveis de unificação, substituição e unificação
-- ---------------------------------------------------------------------------

freshMeta :: TcM Ty
freshMeta = do
    n <- gets nextMeta
    modify (\st -> st { nextMeta = n + 1 })
    pure (TyMeta n)

zonk :: Ty -> TcM Ty
zonk t = do
    s <- gets subst
    pure (applySubst s t)

isMeta :: Ty -> Bool
isMeta (TyMeta _) = True
isMeta _ = False

data UnifyFailure = Mismatch | OccursCheck Ty

unify :: Ty -> Ty -> TcM (Either UnifyFailure ())
unify t1 t2 = do
    a <- zonk t1
    b <- zonk t2
    case (a, b) of
        (TyError, _) -> pure (Right ())
        (_, TyError) -> pure (Right ())
        (TyMeta m, TyMeta n) | m == n -> pure (Right ())
        (TyMeta m, _) -> bindMeta m b
        (_, TyMeta n) -> bindMeta n a
        (TyList x, TyList y) -> unify x y
        (TyFun ps r, TyFun qs s)
            | length ps == length qs -> unifyMany (ps ++ [r]) (qs ++ [s])
        _   | a == b -> pure (Right ())
            | otherwise -> pure (Left Mismatch)

unifyMany :: [Ty] -> [Ty] -> TcM (Either UnifyFailure ())
unifyMany (x : xs) (y : ys) = do
    r <- unify x y
    case r of
        Left failure -> pure (Left failure)
        Right () -> unifyMany xs ys
unifyMany [] [] = pure (Right ())
unifyMany _ _ = pure (Left Mismatch)

-- rejeita substituições circulares como a := list[a]
bindMeta :: Int -> Ty -> TcM (Either UnifyFailure ())
bindMeta m t
    | m `elem` freeMetas t = pure (Left (OccursCheck t))
    | otherwise = do
        modify (\st -> st { subst = Map.insert m t (subst st) })
        pure (Right ())

-- actual <: expected: unificação no resto
compatible :: Ty -> Ty -> TcM (Either UnifyFailure ())
compatible actual expected = do
    a <- zonk actual
    e <- zonk expected
    cenv <- asks classEnv
    case (a, e) of
        (TyClass d, TyClass c)
            | isSubclass cenv d c -> pure (Right ())
            | otherwise -> pure (Left Mismatch)
        _ -> unify a e

-- Verifica actual <: expected; mkMsg recebe (esperado, obtido)
checkCompatible :: Position -> (String -> String -> String) -> Ty -> Ty -> TcM ()
checkCompatible pos mkMsg actual expected = do
    r <- compatible actual expected
    case r of
        Right () -> pure ()
        Left Mismatch -> do
            a <- zonk actual
            e <- zonk expected
            typeError pos (mkMsg (showTy e) (showTy a))
        Left (OccursCheck t) ->
            typeError pos ("infinite type: a type variable cannot be unified with '" ++ showTy t ++ "'")

-- Variáveis de tipo das anotações são sempre quantificadas; variáveis de inferência
-- só depois que o corpo da função foi verificado 
instantiate :: String -> FunSig -> TcM Ty
instantiate name sig = do
    gen <- gets generalized
    ty <- zonk (TyFun (sigParams sig) (sigReturn sig))
    let metas = if Set.member name gen then freeMetas ty else []
    rigidMap <- mapM (\r -> do { m <- freshMeta; pure (r, m) }) (rigidVars ty)
    metaMap <- mapM (\n -> do { m <- freshMeta; pure (n, m) }) metas
    pure (replaceVars rigidMap metaMap ty)

-- ---------------------------------------------------------------------------
-- Expressões
-- ---------------------------------------------------------------------------

tcExp :: Expr -> TcM Ty
tcExp (EInt _ _) = pure TyInt                       -- (T-Int)
tcExp (EFloat _ _) = pure TyFloat                   -- (T-Float)
tcExp (EBool _ _) = pure TyBool                     -- (T-Bool)
tcExp (EString _ _) = pure TyStr                    -- (T-Str)
tcExp (ENone _) = pure TyNone                       -- (T-None)
tcExp (EVar pos v) = lookupVar pos v                -- (T-Var)
tcExp (EBinOp pos op e1 e2) = do                    -- (T-ArithOp/T-CmpOp/T-LogicOp)
    ty1 <- tcExp e1
    ty2 <- tcExp e2
    tcBinOp pos (opSymbol op) op ty1 ty2
tcExp (EUnaryOp pos Not e) = do                     -- (T-Not)
    t <- tcExp e
    _ <- unify t TyBool
    t' <- zonk t
    unless (t' == TyBool || t' == TyError) $
        typeError pos ("operator 'not' requires an operand of type 'bool', got '" ++ showTy t' ++ "'")
    pure TyBool
tcExp (EUnaryOp pos op e) = do                      -- (T-Neg) / (T-Pos)
    t <- tcExp e >>= zonk
    let sym = if op == Neg then "-" else "+"
    when (isMeta t) $
        typeError pos ("cannot infer the operand type of unary operator '" ++ sym ++ "'")
    unless (t `elem` [TyInt, TyFloat, TyError]) $
        typeError pos ("unary operator '" ++ sym ++ "' requires an operand of type 'int' or 'float', got '"
            ++ showTy t ++ "'")
    pure t
tcExp (EConditional pos e1 cond e2) = do            -- (T-CondExpr): e1 if cond else e2
    tcCondition "conditional expression" cond
    t1 <- tcExp e1
    t2 <- tcExp e2
    r1 <- compatible t2 t1
    case r1 of
        Right () -> zonk t1
        Left _ -> do
            r2 <- compatible t1 t2
            case r2 of
                Right () -> zonk t2
                Left _ -> do
                    a <- zonk t1
                    b <- zonk t2
                    typeError pos ("branches of conditional expression must have the same type, got '"
                        ++ showTy a ++ "' and '" ++ showTy b ++ "'")
tcExp (ELambda pos params body) = tcLambda pos params body Nothing   -- (T-Lambda)
tcExp (ECall pos callee args) = tcCall pos callee args                -- (T-CallExpr)
tcExp (EIndex pos xs i) = do                        -- (T-Index)
    txs <- tcExp xs
    ti <- tcExp i
    checkCompatible (exprPosition i) (\_ a -> "index must have type 'int', got '" ++ a ++ "'") ti TyInt
    t <- zonk txs
    case t of
        TyList el -> pure el
        TyStr -> pure TyStr
        TyError -> pure TyError
        TyMeta _ -> do
            el <- freshMeta
            _ <- unify t (TyList el)
            pure el
        _ -> typeError pos ("type '" ++ showTy t ++ "' is not indexable")
tcExp (EAttribute pos obj f) = do                   -- (T-Field)
    t <- tcExp obj >>= zonk
    cenv <- asks classEnv
    case t of
        TyClass c -> case lookupField cenv c f of   -- Delta(C)(f)
            Just ft -> pure ft
            Nothing -> case lookupMethod cenv c f of
                Just mi -> pure (methodType mi)
                Nothing -> typeError pos ("class '" ++ c ++ "' has no field '" ++ f ++ "'")
        TyError -> pure TyError
        _ -> typeError pos ("attribute access on non-object type '" ++ showTy t ++ "'")
tcExp (EList pos es) = tcList pos es Nothing        -- (T-List)

-- Verificação com tipo esperado: permite inferir os parâmetros de lambdas e o
-- tipo de listas vazias a partir do contexto (anotação, parâmetro, retorno)
tcExpExpect :: Ty -> Expr -> TcM Ty
tcExpExpect expected e = do
    ex <- zonk expected
    case e of
        ELambda pos params body -> case ex of
            TyFun _ _ -> tcLambda pos params body (Just ex)
            _ -> tcExp e
        EList pos es -> case ex of
            TyList _ -> tcList pos es (Just ex)
            TyMeta _ -> do
                el <- freshMeta
                _ <- unify ex (TyList el)
                tcList pos es (Just (TyList el))
            _ -> tcExp e
        _ -> tcExp e

tcCondition :: String -> Expr -> TcM ()
tcCondition what cond = do
    t <- tcExp cond
    checkCompatible (exprPosition cond)
        (\_ a -> "condition of " ++ what ++ " must have type 'bool', got '" ++ a ++ "'") t TyBool

-- (T-Lambda): λ x1..xn. e : (T1, ..., Tn) -> R
-- O corpo enxerga o contexto envolvente (captura somente leitura)
tcLambda :: Position -> [String] -> Expr -> Maybe Ty -> TcM Ty
tcLambda pos params body expected = do
    unless (length (nub params) == length params) $
        typeError pos "duplicate parameter in lambda"
    paramTys <- case expected of
        Just (TyFun ps _)
            | length ps == length params -> pure ps
            | otherwise -> typeError pos ("lambda has " ++ plural (length params) "parameter"
                ++ ", but a function with " ++ plural (length ps) "parameter" ++ " was expected")
        _ -> mapM (const freshMeta) params
    withLocalCtx $ do
        openScope
        forM_ (zip params paramTys) $ \(v, t) ->
            modify (\st -> st { varCtx = declareCtx v t (varCtx st) })
        tb <- case expected of
            Just (TyFun _ r) -> tcExpExpect r body
            _ -> tcExp body
        pure (TyFun paramTys tb)

-- (T-List): todos os elementos com o mesmo tipo T; [] exige tipo esperado
tcList :: Position -> [Expr] -> Maybe Ty -> TcM Ty
tcList pos es expected = case (es, expected) of
    (_, Just (TyList el)) -> do
        forM_ es $ \x -> do
            tx <- tcExpExpect el x
            checkCompatible (exprPosition x)
                (\e a -> "list element has wrong type: expected '" ++ e ++ "', got '" ++ a ++ "'") tx el
        pure (TyList el)
    ([], _) -> typeError pos "cannot infer the type of an empty list; add a type annotation"
    (x : rest, _) -> do
        t <- tcExp x
        forM_ rest $ \y -> do
            ty <- tcExp y
            checkCompatible (exprPosition y)
                (\e a -> "list elements must have the same type: expected '" ++ e ++ "', got '" ++ a ++ "'")
                ty t
        TyList <$> zonk t

-- ---------------------------------------------------------------------------
-- Operadores
-- ---------------------------------------------------------------------------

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

-- Operador binário correspondente a uma atribuição aumentada
augBase :: BinOp -> BinOp
augBase op = case op of
    AddAssign -> Add
    SubAssign -> Sub
    MulAssign -> Mul
    DivAssign -> Div
    FloorDivAssign -> FloorDiv
    ModAssign -> Mod
    _ -> op

isComparison :: BinOp -> Bool
isComparison op = op `elem` [Eq, Neq, Lt, Le, Gt, Ge]

-- Tipos aceitos por cada operador
allowedOperands :: BinOp -> [Ty]
allowedOperands op = case op of
    Add -> [TyInt, TyFloat, TyStr]       -- + também concatena strings
    FloorDiv -> [TyInt]
    Mod -> [TyInt]
    _ | isComparison op -> [TyInt, TyFloat, TyStr]
      | otherwise -> [TyInt, TyFloat]   -- -, *, /, **

resultType :: BinOp -> Ty -> Ty
resultType op t
    | isComparison op = TyBool
    | op == Div = TyFloat                -- int / int produz float
    | otherwise = t

tcBinOp :: Position -> String -> BinOp -> Ty -> Ty -> TcM Ty
tcBinOp pos sym op t1 t2
    | op == And || op == Or = do                    -- (T-LogicOp)
        _ <- unify t1 TyBool
        _ <- unify t2 TyBool
        a <- zonk t1
        b <- zonk t2
        unless (isBool a && isBool b) $
            typeError pos ("operator '" ++ sym ++ "' requires operands of type 'bool', got '"
                ++ showTy a ++ "' and '" ++ showTy b ++ "'")
        pure TyBool
    | otherwise = do                                -- (T-ArithOp) / (T-CmpOp)
        _ <- unify t1 t2                            -- operandos do mesmo tipo
        when (allowed == [TyInt]) $ void (unify t1 TyInt)
        a <- zonk t1
        b <- zonk t2
        if a == TyError || b == TyError
            then pure (resultType op TyError)
            else do
                when (isMeta a || isMeta b) $
                    typeError pos ("cannot infer the operand types of operator '" ++ sym ++ "'")
                unless (a == b && a `elem` allowed) $
                    typeError pos (operandMsg a b)
                pure (resultType op a)
  where
    allowed = allowedOperands op
    isBool t = t == TyBool || t == TyError
    got a b = ", got '" ++ showTy a ++ "' and '" ++ showTy b ++ "'"
    operandMsg a b
        | allowed == [TyInt] = "operator '" ++ sym ++ "' requires operands of type 'int'" ++ got a b
        | otherwise = "operator '" ++ sym ++ "' requires operands of the same type ("
            ++ describe allowed ++ ")" ++ got a b
    describe tys = case reverse (map showTy tys) of
        (x : rest@(_ : _)) -> intercalate ", " (reverse rest) ++ " or " ++ x
        names -> concat names

-- ---------------------------------------------------------------------------
-- Chamadas
-- ---------------------------------------------------------------------------

builtinNames :: [String]
builtinNames = ["print", "input", "int", "float", "str", "bool", "len", "range", "append"]

tcCall :: Position -> Expr -> [Expr] -> TcM Ty
tcCall pos callee args = case callee of
    EVar vpos name -> do
        ctx <- gets varCtx
        phi <- asks funcEnv
        cenv <- asks classEnv
        case lookupCtx name ctx of
            Just t -> callValue pos (Just name) t args         -- variável de tipo função
            Nothing
                | Map.member name phi -> do                    -- Φ(f)
                    t <- lookupVar vpos name
                    callValue pos (Just name) t args
                | name `elem` builtinNames -> tcBuiltin pos name args
                | classExists cenv name -> tcConstructor pos name args
                | name == "self" -> typeError vpos "'self' used outside a method"
                | otherwise -> typeError vpos ("undeclared function: '" ++ name ++ "'")
    EAttribute _ obj m -> do
        classRef <- refersToClass obj
        case (classRef, obj) of
            (True, EVar cpos cname) -> do                      -- Pai.metodo(self, ...)
                checkDeclaredTop cpos cname
                tcQualifiedCall pos cname m args
            _ -> tcMethodCall pos obj m args
    _ -> do
        t <- tcExp callee
        callValue pos Nothing t args

refersToClass :: Expr -> TcM Bool
refersToClass (EVar _ n) = do
    ctx <- gets varCtx
    cenv <- asks classEnv
    pure (isNothing (lookupCtx n ctx) && classExists cenv n)
refersToClass _ = pure False

-- Aplica um valor de tipo função aos argumentos
callValue :: Position -> Maybe String -> Ty -> [Expr] -> TcM Ty
callValue pos mname t args = do
    t' <- zonk t
    case t' of
        TyFun ps r -> do
            checkArgs pos desc ps args
            pure r
        TyMeta _ -> do                  -- função cujo tipo ainda está sendo inferido
            argTys <- mapM tcExp args
            r <- freshMeta
            res <- unify t' (TyFun argTys r)
            case res of
                Right () -> pure r
                Left _ -> typeError pos (desc ++ " cannot be applied to these arguments")
        TyError -> pure TyError
        _ -> typeError pos (maybe "expression" (\n -> "'" ++ n ++ "'") mname
                ++ " is not a function (type '" ++ showTy t' ++ "')")
  where
    desc = maybe "function" (\n -> "function '" ++ n ++ "'") mname


-- Argumentos lambda são verificados por último, quando os tipos dos
-- parâmetros já foram determinados pelos demais argumentos.
checkArgs :: Position -> String -> [Ty] -> [Expr] -> TcM ()
checkArgs pos desc paramTys args = do
    unless (length args == length paramTys) $
        typeError pos (desc ++ " expects " ++ plural (length paramTys) "argument"
            ++ ", got " ++ show (length args))
    let numbered = zip3 [1 :: Int ..] paramTys args
        (lambdas, others) = partition (\(_, _, a) -> isLambda a) numbered
    mapM_ checkArg (others ++ lambdas)
  where
    checkArg (i, pty, arg) = do
        t <- tcExpExpect pty arg
        checkCompatible (exprPosition arg)
            (\e a -> "argument " ++ show i ++ " of " ++ desc ++ " has wrong type: expected '"
                ++ e ++ "', got '" ++ a ++ "'")
            t pty
    isLambda (ELambda {}) = True
    isLambda _ = False

--casos especiais
tcBuiltin :: Position -> String -> [Expr] -> TcM Ty
tcBuiltin pos name args = case name of
    "print" -> do                                   -- (str) -> None
        checkArgs pos desc [TyStr] args
        pure TyNone
    "input" -> do                                   -- () -> str
        checkArgs pos desc [] args
        pure TyStr
    "int" -> conversion [TyStr, TyFloat] TyInt      -- (str ou float) -> int
    "float" -> conversion [TyStr, TyInt] TyFloat    -- (str ou int) -> float
    "str" -> conversion [TyInt, TyFloat, TyBool] TyStr
    "bool" -> conversion [TyInt] TyBool
    "len" -> do                                     -- (list[T] ou str) -> int
        arg <- singleArg
        t <- tcExp arg >>= zonk
        case t of
            TyList _ -> pure ()
            TyStr -> pure ()
            TyError -> pure ()
            TyMeta _ -> do
                el <- freshMeta
                void (unify t (TyList el))
            _ -> typeError (exprPosition arg) (argMsg (quoteOr ["list[T]", "str"]) t)
        pure TyInt
    "range" -> do                                   -- (int[, int[, int]]) -> list[int]
        unless (length args >= 1 && length args <= 3) $
            typeError pos ("function 'range' expects 1 to 3 arguments, got " ++ show (length args))
        checkArgs pos desc (map (const TyInt) args) args
        pure (TyList TyInt)
    "append" -> case args of                        -- (list[T], T) -> None
        [xs, e] -> do
            txs <- tcExp xs >>= zonk
            el <- case txs of
                TyList t -> pure t
                TyError -> pure TyError
                TyMeta _ -> do
                    t <- freshMeta
                    _ <- unify txs (TyList t)
                    pure t
                _ -> typeError (exprPosition xs) (argMsg "'list[T]'" txs)
            appendElement desc 2 el e
        _ -> typeError pos (desc ++ " expects 2 arguments, got " ++ show (length args))
    _ -> typeError pos ("undeclared function: '" ++ name ++ "'")
  where
    desc = "function '" ++ name ++ "'"
    singleArg = case args of
        [a] -> pure a
        _ -> typeError pos (desc ++ " expects 1 argument, got " ++ show (length args))
    argMsg expected t =
        "argument 1 of " ++ desc ++ " has wrong type: expected " ++ expected
            ++ ", got '" ++ showTy t ++ "'"
    conversion accepted result = do
        arg <- singleArg
        t <- tcExp arg >>= zonk
        when (isMeta t) $
            typeError (exprPosition arg) ("cannot infer the type of the argument of '" ++ name ++ "'")
        unless (t `elem` (TyError : accepted)) $
            typeError (exprPosition arg) (argMsg (quoteOr (map showTy accepted)) t)
        pure result

-- O elemento acrescentado deve ter o tipo dos elementos da lista
appendElement :: String -> Int -> Ty -> Expr -> TcM Ty
appendElement desc i el e = do
    te <- tcExpExpect el e
    checkCompatible (exprPosition e)
        (\ex a -> "argument " ++ show i ++ " of " ++ desc ++ " has wrong type: expected '"
            ++ ex ++ "', got '" ++ a ++ "'")
        te el
    pure TyNone

-- (T-New): C(args) verifica os argumentos contra __init__ (próprio ou herdado)
tcConstructor :: Position -> String -> [Expr] -> TcM Ty
tcConstructor pos c args = do
    checkDeclaredTop pos c
    cenv <- asks classEnv
    let ps = maybe [] methodParams (lookupMethod cenv c "__init__")
    checkArgs pos ("constructor of class '" ++ c ++ "'") ps args
    pure (TyClass c)

-- (T-MethodCall): obj.m(args), usando o tipo estático de obj (regra 17)
tcMethodCall :: Position -> Expr -> String -> [Expr] -> TcM Ty
tcMethodCall pos obj m args = do
    tobj <- tcExp obj >>= zonk
    cenv <- asks classEnv
    case tobj of
        TyClass c -> case lookupMethod cenv c m of
            Just mi -> do
                checkArgs pos ("method '" ++ m ++ "'") (methodParams mi) args
                pure (methodReturn mi)
            Nothing -> case lookupField cenv c m of
                Just ft -> callValue pos (Just m) ft args
                Nothing -> typeError pos ("class '" ++ c ++ "' has no method '" ++ m ++ "'")
        TyList el | m == "append" -> case args of  -- xs.append(e) = append(xs, e)
            [e] -> appendElement "method 'append'" 1 el e
            _ -> typeError pos ("method 'append' expects 1 argument, got " ++ show (length args))
        TyError -> pure TyError
        TyMeta _ -> typeError pos ("cannot infer the type of the object in call to method '" ++ m ++ "'")
        _ -> typeError pos ("type '" ++ showTy tobj ++ "' has no method '" ++ m ++ "'")

-- Pai.metodo(self, args): self é passado explicitamente
tcQualifiedCall :: Position -> String -> String -> [Expr] -> TcM Ty
tcQualifiedCall pos c m args = do
    cenv <- asks classEnv
    case lookupMethod cenv c m of
        Nothing -> typeError pos ("class '" ++ c ++ "' has no method '" ++ m ++ "'")
        Just mi -> do
            checkArgs pos ("method '" ++ c ++ "." ++ m ++ "'") (TyClass c : methodParams mi) args
            pure (methodReturn mi)

-- ---------------------------------------------------------------------------
-- Comandos
-- ---------------------------------------------------------------------------

tcStmtSafe :: Stmt -> TcM ()
tcStmtSafe s = recover () (tcStmt s)

-- Como em TWhile: o bloco tem seu próprio escopo, descartado ao sair
tcBlock :: [Stmt] -> TcM ()
tcBlock ss = withLocalCtx $ do
    openScope
    mapM_ tcStmtSafe ss

tcStmt :: Stmt -> TcM ()
tcStmt (SAnnAssign pos v ann e) = do                -- (T-Decl): x : T = e
    t <- recover TyError (annotationType pos ann)
    recover () $ do
        te <- tcExpExpect t e
        checkCompatible pos (mismatchMsg ("declaration of '" ++ v ++ "'")) te t
    addNewVar pos v t
tcStmt (SAssign _ target e) = case target of
    EVar tpos "self" -> typeError tpos "cannot assign to 'self'"
    EVar tpos v -> do
        ctx <- gets varCtx
        case lookupCtx v ctx of
            Just t -> do                            -- (T-Assign): x := e
                te <- tcExpExpect t e
                checkCompatible tpos (mismatchMsg ("assignment to '" ++ v ++ "'")) te t
            Nothing -> do                           -- (T-DeclInfer): x = e sem anotação
                te <- recover TyError (tcExp e >>= zonk)
                addNewVar tpos v te
    EIndex _ xs i -> tcIndexAssign xs i e
    EAttribute _ obj f -> tcFieldAssign obj f e
    _ -> typeError (exprPosition target) "invalid assignment target"
tcStmt (SAugAssign pos target op e) = do            -- (T-AugAssign): x op= e
    unless (isAssignable target) $
        typeError (exprPosition target) "invalid assignment target"
    tt <- tcExp target
    te <- tcExp e
    let sym = opSymbol op
    tr <- tcBinOp pos sym (augBase op) tt te
    checkCompatible pos
        (\ex a -> "augmented assignment '" ++ sym ++ "' produces '" ++ a
            ++ "', but the target has type '" ++ ex ++ "'")
        tr tt
  where
    isAssignable x = case x of
        EVar _ _ -> True
        EIndex {} -> True
        EAttribute {} -> True
        _ -> False
tcStmt (SExpr _ e) = void (tcExp e)                 -- (T-ExprStmt)
tcStmt (SPass _) = pure ()                          -- (T-Pass)
tcStmt (SBreak pos) = do                            -- (T-Break)
    loop <- asks inLoop
    unless loop $ typeError pos "'break' outside a loop"
tcStmt (SContinue pos) = do                         -- (T-Continue)
    loop <- asks inLoop
    unless loop $ typeError pos "'continue' outside a loop"
tcStmt (SReturn pos Nothing) = do                   -- (T-RetVoid)
    mrt <- asks returnType
    case mrt of
        Nothing -> typeError pos "'return' outside a function"
        Just rt -> do
            r <- unify rt TyNone
            case r of
                Right () -> pure ()
                Left _ -> do
                    rt' <- zonk rt
                    typeError pos ("'return' with no value in function returning '" ++ showTy rt' ++ "'")
tcStmt (SReturn pos (Just e)) = do                  -- (T-RetVal)
    mrt <- asks returnType
    case mrt of
        Nothing -> typeError pos "'return' outside a function"
        Just rt -> do
            t' <- tcExpExpect rt e
            checkCompatible pos
                (\ex a -> "return type mismatch: expected '" ++ ex ++ "', got '" ++ a ++ "'") t' rt
tcStmt (SIf _ cond b1 elifs mb2) = do               -- (T-If)
    recover () (tcCondition "'if'" cond)
    tcBlock b1
    forM_ elifs $ \(c, b) -> do
        recover () (tcCondition "'elif'" c)
        tcBlock b
    maybe (pure ()) tcBlock mb2
tcStmt (SWhile _ cond body) = do                    -- (T-While)
    recover () (tcCondition "'while'" cond)
    local (\env -> env { inLoop = True }) (tcBlock body)
tcStmt (SFor pos v e body) = do                     -- (T-For)
    te <- recover TyError (tcExp e >>= zonk)
    el <- case te of
        TyList t -> pure t
        TyError -> pure TyError
        TyMeta _ -> do
            t <- freshMeta
            _ <- unify te (TyList t)
            pure t
        _ -> do
            reportError (exprPosition e) ("'for' requires a list or range, got '" ++ showTy te ++ "'")
            pure TyError
    withLocalCtx $ do
        openScope
        addNewVar pos v el
        local (\env -> env { inLoop = True }) (tcBlock body)
tcStmt (SFunction pos name params mret body) = do   -- (T-LocalFuncDecl)
    -- Funções locais não são generalizadas (regra 19)
    paramTys <- mapM (recover TyError . paramType) params
    rt <- maybe freshMeta (recover TyError . annotationType pos) mret
    let fty = TyFun paramTys rt
    addNewVar pos name fty
    checkFunctionBody pos ("function '" ++ name ++ "'") (zip params paramTys) rt body Nothing [(name, fty)]
tcStmt (SClass pos _ _ _) =
    typeError pos "class declarations are only allowed at the top level"

-- (T-IndexAssign): xs[i] = e
tcIndexAssign :: Expr -> Expr -> Expr -> TcM ()
tcIndexAssign xs i e = do
    txs <- tcExp xs >>= zonk
    ti <- tcExp i
    checkCompatible (exprPosition i) (\_ a -> "index must have type 'int', got '" ++ a ++ "'") ti TyInt
    el <- case txs of
        TyList t -> pure t
        TyError -> pure TyError
        TyMeta _ -> do
            t <- freshMeta
            _ <- unify txs (TyList t)
            pure t
        TyStr -> typeError (exprPosition xs) "cannot assign to an index of 'str'"
        _ -> typeError (exprPosition xs) ("type '" ++ showTy txs ++ "' is not indexable")
    te <- tcExpExpect el e
    checkCompatible (exprPosition xs) (mismatchMsg "assignment to list element") te el

-- (T-FieldAssign): obj.f = e
tcFieldAssign :: Expr -> String -> Expr -> TcM ()
tcFieldAssign obj f e = do
    tobj <- tcExp obj >>= zonk
    cenv <- asks classEnv
    case tobj of
        TyClass c -> case lookupField cenv c f of   -- Delta(C)(f)
            Nothing -> typeError (exprPosition obj) ("class '" ++ c ++ "' has no field '" ++ f ++ "'")
            Just ft -> do
                te <- tcExpExpect ft e
                checkCompatible (exprPosition obj) (mismatchMsg ("assignment to field '" ++ f ++ "'")) te ft
        TyError -> pure ()
        _ -> typeError (exprPosition obj) ("attribute access on non-object type '" ++ showTy tobj ++ "'")

-- ---------------------------------------------------------------------------
-- Funções
-- ---------------------------------------------------------------------------

-- Φ: registra as assinaturas de todas as funções de nível superior antes de
-- verificar os corpos (recursão e referência mútua)
buildFuncEnv :: [Stmt] -> TcM (Map String FunSig)
buildFuncEnv = foldM addSig Map.empty
  where
    addSig phi (SFunction pos name params mret _) = do
        cenv <- asks classEnv
        if Map.member name phi || classExists cenv name
            then do
                reportError pos ("duplicate declaration of '" ++ name ++ "' in the same scope")
                pure phi
            else do
                pts <- mapM (recover TyError . paramType) params
                rt <- maybe freshMeta (recover TyError . annotationType pos) mret
                pure (Map.insert name (FunSig pts rt pos) phi)
    addSig phi _ = pure phi

-- (T-FuncDecl) para uma função de nível superior
tcFuncDecl :: Position -> String -> [Param] -> [Stmt] -> TcM ()
tcFuncDecl pos name params body = do
    phi <- asks funcEnv
    case Map.lookup name phi of
        Just sig | sigPos sig == pos -> do
            checkFunctionBody pos ("function '" ++ name ++ "'") (zip params (sigParams sig))
                (sigReturn sig) body Nothing []
            modify (\st -> st { generalized = Set.insert name (generalized st) })
        _ -> pure ()   -- declaração duplicada, já reportada

-- Verifica o corpo com Γ0 = [x1 ↦ τ1, ..., xn ↦ τn] e ρret = τ.
-- O contexto externo fica invisível (funções nomeadas não formam closures).
checkFunctionBody :: Position -> String -> [(Param, Ty)] -> Ty -> [Stmt] -> Maybe String
                  -> [(String, Ty)] -> TcM ()
checkFunctionBody pos what binds rt body mclass extra = do
    saved <- gets varCtx
    let initCtx = [Map.fromList (extra ++ [(v, t) | (Param _ v _, t) <- binds])]
    modify (\st -> st { varCtx = initCtx })
    local (\env -> env { returnType = Just rt, currentClass = mclass, inLoop = False }) $
        mapM_ tcStmtSafe body
    modify (\st -> st { varCtx = saved })
    -- Retorno omitido sem nenhum "return e": o tipo inferido é None
    rt' <- zonk rt
    when (isMeta rt' && not (any returnsValue body)) $
        void (unify rt' TyNone)
    --  retorno obrigatório em todos os caminhos
    rtFinal <- zonk rt
    unless (rtFinal == TyNone || rtFinal == TyError || alwaysReturns body) $
        reportError pos (what ++ " must return a value of type '" ++ showTy rtFinal ++ "' on all paths")

-- Existe algum "return e" no corpo (sem entrar em funções aninhadas)?
returnsValue :: Stmt -> Bool
returnsValue s = case s of
    SReturn _ (Just _) -> True
    SIf _ _ b1 elifs mb2 ->
        any returnsValue b1 || any (any returnsValue . snd) elifs || maybe False (any returnsValue) mb2
    SWhile _ _ b -> any returnsValue b
    SFor _ _ _ b -> any returnsValue b
    _ -> False

-- Todos os caminhos de execução terminam em return? Laços não contam, pois
-- podem executar zero vezes; if sem else também não.
alwaysReturns :: [Stmt] -> Bool
alwaysReturns = any stmtReturns
  where
    stmtReturns s = case s of
        SReturn _ _ -> True
        SIf _ _ b1 elifs (Just b2) ->
            alwaysReturns b1 && all (alwaysReturns . snd) elifs && alwaysReturns b2
        _ -> False

-- ---------------------------------------------------------------------------
-- Classes
-- ---------------------------------------------------------------------------

-- Δ: campos e assinaturas de métodos de todas as classes
buildClassEnv :: [Stmt] -> TcM ClassEnv
buildClassEnv prog = do
    let decls = [(pos, name, parent, members) | SClass pos name parent members <- prog]
    unique <- foldM keepFirst [] decls
    -- Primeiro só os nomes, para que anotações possam citar qualquer classe
    let skeleton = Map.fromList
            [(name, ClassInfo parent Map.empty [] Map.empty pos) | (pos, name, parent, _) <- unique]
    infos <- local (\env -> env { classEnv = skeleton }) (mapM buildClassInfo unique)
    pure (Map.fromList infos)
  where
    keepFirst acc d@(pos, name, _, _)
        | name `elem` [n | (_, n, _, _) <- acc] = do
            reportError pos ("duplicate declaration of '" ++ name ++ "' in the same scope")
            pure acc
        | otherwise = pure (acc ++ [d])

buildClassInfo :: (Position, String, Maybe String, [ClassMember]) -> TcM (String, ClassInfo)
buildClassInfo (pos, name, parent, members) = do
    fieldList <- foldM addField [] [(fp, f, t) | CField fp f t <- members]
    methodList <- foldM addMethod [] [s | CMethod s <- members]
    pure (name, ClassInfo
        { parentClass = parent
        , fields = Map.fromList fieldList
        , fieldOrder = map fst fieldList
        , methods = Map.fromList methodList
        , classPos = pos
        })
  where
    addField acc (fp, f, ann)
        | f `elem` map fst acc = do
            reportError fp ("duplicate declaration of field '" ++ f ++ "' in class '" ++ name ++ "'")
            pure acc
        | otherwise = do
            t <- recover TyError (annotationType fp ann)
            pure (acc ++ [(f, t)])
    addMethod acc (SFunction mpos m params mret _)
        | m `elem` map fst acc = do
            reportError mpos ("duplicate declaration of method '" ++ m ++ "' in class '" ++ name ++ "'")
            pure acc
        | otherwise = do
            -- o primeiro parâmetro é sempre self (inserido pelo parser)
            pts <- mapM (recover TyError . paramType) (drop 1 params)
            rt <- maybe freshMeta (recover TyError . annotationType mpos) mret
            pure (acc ++ [(m, MethodInfo pts rt mpos name)])
    addMethod acc _ = pure acc

-- Herança simples válida, sem ciclos 
validateClasses :: TcM ()
validateClasses = do
    cenv <- asks classEnv
    forM_ (Map.toList cenv) $ \(name, info) ->
        case parentClass info of
            Nothing -> pure ()
            Just p
                | not (classExists cenv p) ->
                    reportError (classPos info)
                        ("undefined parent class '" ++ p ++ "' of class '" ++ name ++ "'")
                | inheritanceCycle cenv name ->
                    reportError (classPos info) ("cyclic inheritance involving class '" ++ name ++ "'")
                | otherwise -> checkOverrides name info

checkOverrides :: String -> ClassInfo -> TcM ()
checkOverrides name info = do
    cenv <- asks classEnv
    forM_ (Map.toList (methods info)) $ \(m, mi) ->
        case overriddenMethod cenv name m of
            Just parentMi | m /= "__init__" -> do
                r <- unify (methodType mi) (methodType parentMi)
                case r of
                    Right () -> pure ()
                    Left _ -> do
                        own <- zonk (methodType mi)
                        inherited <- zonk (methodType parentMi)
                        reportError (methodPos mi)
                            ("method '" ++ m ++ "' of class '" ++ name ++ "' overrides '"
                                ++ methodOwner parentMi ++ "." ++ m
                                ++ "' with a different signature: expected '" ++ showTy inherited
                                ++ "', got '" ++ showTy own ++ "'")
            _ -> pure ()

tcClassDecl :: Position -> String -> [ClassMember] -> TcM ()
tcClassDecl pos name members = do
    cenv <- asks classEnv
    case Map.lookup name cenv of
        Just info | classPos info == pos -> do
            forM_ [s | CMethod s <- members] (tcMethod name info)
            checkInit name info members
        _ -> pure ()   -- classe duplicada, já reportada

-- Cada método é verificado com self : C no contexto inicial
tcMethod :: String -> ClassInfo -> Stmt -> TcM ()
tcMethod cname info (SFunction mpos m params _ body) =
    case Map.lookup m (methods info) of
        Just mi | methodPos mi == mpos -> do
            checkFunctionBody mpos ("method '" ++ m ++ "'") (zip (drop 1 params) (methodParams mi))
                (methodReturn mi) body (Just cname) [("self", TyClass cname)]
            when (m == "__init__") $ do
                r <- zonk (methodReturn mi)
                unless (r == TyNone || r == TyError) $
                    reportError mpos "'__init__' must have return type 'None'"
        _ -> pure ()
tcMethod _ _ _ = pure ()

-- classe com campos precisa de __init__ que atribua todos eles
-- via self.campo = expr, sem usá-los antes da atribuição
checkInit :: String -> ClassInfo -> [ClassMember] -> TcM ()
checkInit name info members = do
    let own = fieldOrder info
        inits = [(mpos, body) | CMethod (SFunction mpos "__init__" _ _ body) <- members]
    case inits of
        [] -> unless (null own) $
            reportError (classPos info) ("class '" ++ name ++ "' declares fields but has no '__init__' method")
        ((mpos, body) : _) -> do
            let (assigned, uses) = initFlow own Set.empty body
            forM_ uses $ \(p, f) ->
                reportError p ("field '" ++ f ++ "' used before assignment in '__init__'")
            forM_ own $ \f -> unless (Set.member f assigned) $
                reportError mpos ("field '" ++ f ++ "' of class '" ++ name ++ "' is not assigned in '__init__'")

-- Análise de atribuição definitiva dos campos em __init__: devolve os campos
-- atribuídos em todos os caminhos e as leituras de campos ainda não atribuídos
initFlow :: [String] -> Set String -> [Stmt] -> (Set String, [(Position, String)])
initFlow own = go
  where
    go assigned [] = (assigned, [])
    go assigned (s : rest) =
        let (assigned', uses) = step assigned s
            (final, uses') = go assigned' rest
        in (final, uses ++ uses')

    readsIn assigned e =
        [(p, f) | (p, f) <- selfFieldReads e, f `elem` own, not (Set.member f assigned)]

    step assigned s = case s of
        SAssign _ (EAttribute _ (EVar _ "self") f) e -> (Set.insert f assigned, readsIn assigned e)
        SAssign _ target e -> (assigned, readsIn assigned target ++ readsIn assigned e)
        SAnnAssign _ _ _ e -> (assigned, readsIn assigned e)
        SAugAssign _ target _ e -> (assigned, readsIn assigned target ++ readsIn assigned e)
        SExpr _ e -> (assigned, readsIn assigned e)
        SReturn _ (Just e) -> (assigned, readsIn assigned e)
        SIf _ c b1 elifs mb2 ->
            let condUses = concatMap (readsIn assigned) (c : map fst elifs)
                results = map (go assigned) (b1 : map snd elifs) ++ maybe [] (\b -> [go assigned b]) mb2
                assigned' = case mb2 of
                    Just _ -> foldr1 Set.intersection (map fst results)
                    Nothing -> assigned
            in (assigned', condUses ++ concatMap snd results)
        SWhile _ c b -> (assigned, readsIn assigned c ++ snd (go assigned b))
        SFor _ _ e b -> (assigned, readsIn assigned e ++ snd (go assigned b))
        _ -> (assigned, [])

-- Leituras self.f dentro de uma expressão
selfFieldReads :: Expr -> [(Position, String)]
selfFieldReads e = case e of
    EAttribute p (EVar _ "self") f -> [(p, f)]
    EAttribute _ obj _ -> selfFieldReads obj
    EBinOp _ _ a b -> selfFieldReads a ++ selfFieldReads b
    EUnaryOp _ _ a -> selfFieldReads a
    EConditional _ a c b -> concatMap selfFieldReads [a, c, b]
    ELambda _ _ body -> selfFieldReads body
    ECall _ f args -> selfFieldReads f ++ concatMap selfFieldReads args
    EIndex _ a i -> selfFieldReads a ++ selfFieldReads i
    EList _ es -> concatMap selfFieldReads es
    _ -> []
