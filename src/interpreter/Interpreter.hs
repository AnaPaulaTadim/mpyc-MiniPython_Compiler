-- Interpretador da MiniPython (semântica big-step)
-- Cada regra vira uma equação de evalExp ou execStmt
module Interpreter
    ( runProgram
    ) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Control.Monad.State (get)
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import qualified Data.Map as Map
import Data.Maybe (isNothing)

import Builtins
import Env
import RDSyntax
import Token (Position)
import TypeEnv (exprPosition)
import Value

-- Ponto de entrada

-- Registra as funções e classes e depois executa o programa
runProgram :: FilePath -> (String -> IO ()) -> IO (Maybe String) -> [Stmt] -> IO (Either String ())
runProgram file outFn inFn prog = do
    let env = InterpEnv
            { fileName = file
            , funcEnv = buildFuncEnv prog          -- funções
            , classEnv = buildClassEnv prog        -- tabela de classes
            , outputFn = outFn
            , inputFn = inFn
            }
    r <- runInterp env (interpProgram prog)
    case r of
        Left err -> pure (Left (formatRuntimeError file err))
        Right _ -> pure (Right ())

buildFuncEnv :: [Stmt] -> Map.Map String FuncDef
buildFuncEnv prog = Map.fromList
    [ (name, FuncDef (paramNames params) body) | SFunction _ name params _ body <- prog ]

buildClassEnv :: [Stmt] -> Map.Map String ClassDef
buildClassEnv prog = Map.fromList
    [ (name, ClassDef parent [f | CField _ f _ <- members] (methodsOf members))
    | SClass _ name parent members <- prog ]
  where
    methodsOf members = Map.fromList
        [ (m, MethodDef (drop 1 (paramNames params)) body)   -- tira o self
        | CMethod (SFunction _ m params _ body) <- members ]

paramNames :: [Param] -> [String]
paramNames params = [v | Param _ v _ <- params]

-- Executa os comandos em ordem (def e class já foram registrados)
interpProgram :: [Stmt] -> Interp ()
interpProgram prog = mapM_ interpTopLevel prog
  where
    interpTopLevel s = case s of
        SFunction {} -> pure ()
        SClass {} -> pure ()
        _ -> do
            _ <- execStmt s
            pure ()

-- Expressões

evalExp :: Expr -> Interp Value
evalExp (EInt _ n) = pure (VInt (toInteger n))                 -- (Num)
evalExp (EFloat _ d) = pure (VFloat d)                         -- (Float)
evalExp (EBool _ b) = pure (VBool b)                           -- (Bool)
evalExp (EString _ s) = pure (VStr s)                          -- (Str)
evalExp (ENone _) = pure VNone                                 -- (None)
evalExp (EVar pos v) = askVar pos v                            -- (Var)
evalExp (EBinOp pos Add e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .+. v2) }    -- (Add)
evalExp (EBinOp pos Sub e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .-. v2) }    -- (Sub)
evalExp (EBinOp pos Mul e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .*. v2) }    -- (Mul)
evalExp (EBinOp pos Div e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 ./. v2) }    -- (Div)
evalExp (EBinOp pos FloorDiv e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .//. v2) } -- (FloorDiv)
evalExp (EBinOp pos Mod e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .%. v2) }    -- (Mod)
evalExp (EBinOp pos Pow e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .**. v2) }   -- (Pow)
evalExp (EBinOp pos Eq e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .==. v2) }    -- (Eq)
evalExp (EBinOp pos Neq e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .!=. v2) }   -- (Neq)
evalExp (EBinOp pos Lt e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .<. v2) }     -- (Lt)
evalExp (EBinOp pos Le e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .<=. v2) }    -- (Le)
evalExp (EBinOp pos Gt e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .>. v2) }     -- (Gt)
evalExp (EBinOp pos Ge e1 e2) = do { v1 <- evalExp e1; v2 <- evalExp e2; checkOp pos (v1 .>=. v2) }    -- (Ge)
evalExp (EBinOp pos And e1 e2) = do                            -- (AndFalse) / (AndTrue)
    v1 <- evalExp e1
    case v1 of
        VBool False -> pure (VBool False)      -- não avalia e2
        VBool True -> evalExp e2
        _ -> runtimeError pos "operator 'and' expects 'bool' operands"
evalExp (EBinOp pos Or e1 e2) = do                             -- (OrTrue) / (OrFalse)
    v1 <- evalExp e1
    case v1 of
        VBool True -> pure (VBool True)        -- não avalia e2
        VBool False -> evalExp e2
        _ -> runtimeError pos "operator 'or' expects 'bool' operands"
evalExp (EBinOp pos _ _ _) = runtimeError pos "invalid operator in expression"
evalExp (EUnaryOp pos Not e) = do { v <- evalExp e; checkOp pos (vnot v) }   -- (Not)
evalExp (EUnaryOp pos Neg e) = do { v <- evalExp e; checkOp pos (vneg v) }   -- (Neg)
evalExp (EUnaryOp pos Pos e) = do { v <- evalExp e; checkOp pos (vpos v) }   -- (Pos)
evalExp (EConditional pos e1 cond e2) = do                     -- (Cond)
    v <- evalExp cond
    case v of
        VBool True -> evalExp e1               -- (CondTrue)
        VBool False -> evalExp e2              -- (CondFalse)
        _ -> runtimeError pos "expecting a boolean value in conditional expression"
evalExp (ELambda _ params body) = do                           -- (Lambda)
    env <- get                                 -- guarda o ambiente atual
    pure (VClosure params body env)
evalExp (ECall pos callee args) = evalCall pos callee args     -- (Call)
evalExp (EIndex pos xs i) = do                                 -- (Index)
    vxs <- evalExp xs
    vi <- evalExp i
    case (vxs, vi) of
        (VList ref, VInt n) -> do
            items <- liftIO (readIORef ref)
            checkIndex pos n (length items)
            pure (items !! fromInteger n)
        (VStr s, VInt n) -> do
            checkIndex pos n (length s)
            pure (VStr [s !! fromInteger n])
        _ -> runtimeError pos ("value of type '" ++ typeName vxs ++ "' is not indexable")
evalExp (EAttribute pos e f) = do                              -- (Field)
    v <- evalExp e
    case v of
        VObject cname ref -> do
            fields <- liftIO (readIORef ref)
            case Map.lookup f fields of
                Just val -> pure val
                Nothing -> runtimeError pos ("object of class '" ++ cname ++ "' has no field '" ++ f ++ "'")
        _ -> runtimeError pos ("field access on non-object value of type '" ++ typeName v ++ "'")
evalExp (EList _ es) = do                                      -- (List)
    vs <- mapM evalExp es
    ref <- liftIO (newIORef vs)
    pure (VList ref)

-- Verifica se o índice está dentro da lista
checkIndex :: Position -> Integer -> Int -> Interp ()
checkIndex pos i len
    | i >= 0 && i < toInteger len = pure ()
    | otherwise = runtimeError pos ("index out of range: index " ++ show i ++ ", length " ++ show len)

-- Chamadas

evalCall :: Position -> Expr -> [Expr] -> Interp Value
evalCall pos callee args = case callee of
    -- f(args)
    EVar _ name -> do
        mref <- lookupVarRef name
        fenv <- asks funcEnv
        cenv <- asks classEnv
        vals <- mapM evalExp args
        case mref of
            Just _ -> do
                f <- askVar pos name
                callValue pos f vals
            Nothing
                | Map.member name fenv -> callFunc pos name vals
                | isBuiltin name -> callBuiltin pos name vals
                | Map.member name cenv -> newObject pos name vals
                | otherwise -> runtimeError pos ("undefined function '" ++ name ++ "'")
    -- Pai.metodo(self, args)
    EAttribute _ obj@(EVar _ cname) m -> do
        mref <- lookupVarRef cname
        cenv <- asks classEnv
        if isNothing mref && Map.member cname cenv
            then do
                vals <- mapM evalExp args
                callQualified pos cname m vals
            else callMethod pos obj m args
    -- obj.metodo(args)
    EAttribute _ obj m -> callMethod pos obj m args
    -- outra expressão que dá uma função
    _ -> do
        f <- evalExp callee
        vals <- mapM evalExp args
        callValue pos f vals

-- Chama uma função declarada com def
callFunc :: Position -> String -> [Value] -> Interp Value
callFunc pos fname vals = do
    fenv <- asks funcEnv
    case Map.lookup fname fenv of
        Nothing -> runtimeError pos ("undefined function: " ++ fname)
        Just fd -> callValue pos (VFunction fname (funcParams fd) (funcBody fd)) vals

-- Chama um valor função com os argumentos
callValue :: Position -> Value -> [Value] -> Interp Value
callValue pos f vals = case f of
    -- def: ambiente novo com os parâmetros e o nome da função (recursão)
    VFunction name params body -> do
        checkArity pos ("function '" ++ name ++ "'") params vals
        r <- withFreshEnv ((name, f) : zip params vals) (execBlock body)
        pure (returnValue r)
    -- lambda: usa o ambiente que ela guardou
    VClosure params body captured -> do
        checkArity pos "lambda" params vals
        scope <- newScope (zip params vals)
        withEnv (scope : captured) (evalExp body)
    _ -> runtimeError pos ("value of type '" ++ typeName f ++ "' is not callable")

-- Pega o valor do return (sem return é None)
returnValue :: Flow -> Value
returnValue (ReturnFlow v) = v
returnValue _ = VNone

checkArity :: Position -> String -> [String] -> [Value] -> Interp ()
checkArity pos what params vals
    | length params == length vals = pure ()
    | otherwise = runtimeError pos (what ++ " expects " ++ show (length params)
        ++ " argument(s), got " ++ show (length vals))

-- obj.m(args): procura o método pela classe do objeto (despacho dinâmico)
callMethod :: Position -> Expr -> String -> [Expr] -> Interp Value
callMethod pos obj m args = do
    v <- evalExp obj
    vals <- mapM evalExp args
    case v of
        VObject cname _ -> do
            mmethod <- lookupMethod cname m
            case mmethod of
                Just md -> invokeMethod pos v md vals
                Nothing -> runtimeError pos ("object of class '" ++ cname ++ "' has no method '" ++ m ++ "'")
        VList _ | m == "append" -> callBuiltin pos "append" (v : vals)   -- xs.append(e)
        _ -> runtimeError pos ("value of type '" ++ typeName v ++ "' has no method '" ++ m ++ "'")

-- Executa o método com self
invokeMethod :: Position -> Value -> MethodDef -> [Value] -> Interp Value
invokeMethod pos self md vals = do
    checkArity pos "method" (methodParams md) vals
    r <- withFreshEnv (("self", self) : zip (methodParams md) vals) (execBlock (methodBody md))
    pure (returnValue r)

-- Pai.m(self, args): usa o método da classe Pai
callQualified :: Position -> String -> String -> [Value] -> Interp Value
callQualified pos cname m vals = do
    mmethod <- lookupMethod cname m
    case (mmethod, vals) of
        (Just md, self : rest) -> invokeMethod pos self md rest
        (Just _, []) -> runtimeError pos ("'" ++ cname ++ "." ++ m ++ "' requires 'self' as first argument")
        (Nothing, _) -> runtimeError pos ("class '" ++ cname ++ "' has no method '" ++ m ++ "'")

-- Cria o objeto e chama o __init__
newObject :: Position -> String -> [Value] -> Interp Value
newObject pos cname vals = do
    names <- allFields cname
    ref <- liftIO (newIORef (Map.fromList [(f, VNone) | f <- names]))
    let obj = VObject cname ref
    minit <- lookupMethod cname "__init__"
    case minit of
        Just md -> do
            _ <- invokeMethod pos obj md vals
            pure obj
        Nothing -> do
            checkArity pos ("constructor of class '" ++ cname ++ "'") [] vals
            pure obj

-- Comandos

-- Executa os comandos em sequência
execBlock :: [Stmt] -> Interp Flow
execBlock [] = pure Normal                     -- (BlkNil)
execBlock (s : ss) = do
    r <- execStmt s
    case r of
        Normal -> execBlock ss                 -- (BlkCons)
        _ -> pure r                            -- (BlkRet)

-- Bloco com escopo próprio (if, while, for)
execLocalBlock :: [Stmt] -> Interp Flow
execLocalBlock ss = withLocalEnv (execBlock ss)

execStmt :: Stmt -> Interp Flow
execStmt (SAnnAssign _ v _ e) = do                             -- (Decl)
    val <- evalExp e
    declareVar v val
    pure Normal
execStmt (SAssign _ target e) = do                             -- (Assign)
    val <- evalExp e
    assignTarget target val
    pure Normal
execStmt (SAugAssign pos target op e) = do                     -- (AugAssign)
    old <- evalExp target
    val <- evalExp e
    new <- checkOp pos (augOperator op old val)
    assignTarget target new
    pure Normal
execStmt (SExpr _ e) = do                                      -- (ExprStmt)
    _ <- evalExp e
    pure Normal
execStmt (SPass _) = pure Normal                               -- (Pass)
execStmt (SBreak _) = pure BreakFlow                           -- (Break)
execStmt (SContinue _) = pure ContinueFlow                     -- (Continue)
execStmt (SReturn _ Nothing) = pure (ReturnFlow VNone)         -- (RetVoid)
execStmt (SReturn _ (Just e)) = ReturnFlow <$> evalExp e       -- (RetVal)
execStmt (SIf pos e blk1 elifs mblk2) = do
    v <- evalExp e
    case v of
        VBool True -> execLocalBlock blk1                      -- (IfTrue)
        VBool False -> case elifs of                           -- (IfFalse)
            ((e', blk') : rest) -> execStmt (SIf pos e' blk' rest mblk2)   -- elif
            [] -> maybe (pure Normal) execLocalBlock mblk2                 -- else
        _ -> runtimeError pos "expecting a boolean value in 'if'"
execStmt (SWhile pos e blk) = do
    v <- evalExp e
    case v of
        VBool False -> pure Normal                             -- (WhileFalse)
        VBool True -> do                                       -- (WhileTrue)
            r <- execLocalBlock blk
            case r of
                BreakFlow -> pure Normal
                ReturnFlow val -> pure (ReturnFlow val)
                _ -> execStmt (SWhile pos e blk)               -- continua o laço
        _ -> runtimeError pos "expecting a boolean value in 'while'"
execStmt (SFor pos x e blk) = do                               -- (For)
    v <- evalExp e
    case v of
        VList ref -> do
            items <- liftIO (readIORef ref)
            withLocalEnv $ do
                declareVar x VNone
                execFor x items blk
        _ -> runtimeError pos ("'for' requires a list, got '" ++ typeName v ++ "'")
execStmt (SFunction _ name params _ body) = do                 -- (LocalFunc)
    declareVar name (VFunction name (paramNames params) body)
    pure Normal
execStmt (SClass _ _ _ _) = pure Normal                        -- já registrada

-- Executa o for para cada elemento
execFor :: String -> [Value] -> [Stmt] -> Interp Flow
execFor _ [] _ = pure Normal                                   -- (ForNil)
execFor x (item : rest) blk = do                               -- (ForCons)
    updateVar x item
    r <- execLocalBlock blk
    case r of
        BreakFlow -> pure Normal
        ReturnFlow val -> pure (ReturnFlow val)
        _ -> execFor x rest blk                                -- continua o laço

-- Operador do +=, -=, ...
augOperator :: BinOp -> Value -> Value -> Either String Value
augOperator op v1 v2 = case op of
    AddAssign -> v1 .+. v2
    SubAssign -> v1 .-. v2
    MulAssign -> v1 .*. v2
    DivAssign -> v1 ./. v2
    FloorDivAssign -> v1 .//. v2
    ModAssign -> v1 .%. v2
    _ -> Left "invalid augmented assignment"

-- Atribui em variável, lista ou campo
assignTarget :: Expr -> Value -> Interp ()
assignTarget (EVar _ v) val = updateVar v val                  -- (Assign)
assignTarget (EIndex pos xs i) val = do                        -- (IndexAssign)
    vxs <- evalExp xs
    vi <- evalExp i
    case (vxs, vi) of
        (VList ref, VInt n) -> do
            items <- liftIO (readIORef ref)
            checkIndex pos n (length items)
            let k = fromInteger n
            liftIO (writeIORef ref (take k items ++ [val] ++ drop (k + 1) items))
        _ -> runtimeError pos ("cannot assign to an index of '" ++ typeName vxs ++ "'")
assignTarget (EAttribute pos e f) val = do                     -- (FieldAssign)
    v <- evalExp e
    case v of
        VObject _ ref -> liftIO (modifyIORef ref (Map.insert f val))   -- muda o objeto
        _ -> runtimeError pos ("field assignment on non-object value of type '" ++ typeName v ++ "'")
assignTarget target _ = runtimeError (exprPosition target) "invalid assignment target"
