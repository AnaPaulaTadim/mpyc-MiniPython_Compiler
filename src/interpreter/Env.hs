-- Mônada do interpretador, ambiente de variáveis e tabelas de funções e classes
module Env
    ( FuncDef (..)
    , MethodDef (..)
    , ClassDef (..)
    , InterpEnv (..)
    , RuntimeError (..)
    , Interp
    , runInterp
    , runtimeError
    , checkOp
    , formatRuntimeError
      -- Variáveis
    , askVar
    , lookupVarRef
    , declareVar
    , updateVar
    , withLocalEnv
    , withFreshEnv
    , withEnv
    , newScope
      -- Classes
    , lookupMethod
    , allFields
    ) where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, asks, runReaderT)
import Control.Monad.State (StateT, evalStateT, get, modify, put)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map (Map)
import qualified Data.Map as Map

import RDSyntax (Stmt)
import Token (Position (..))
import Value

-- Função: parâmetros e corpo
data FuncDef = FuncDef
    { funcParams :: [String]
    , funcBody   :: [Stmt]
    }

-- Método: parâmetros (sem o self) e corpo
data MethodDef = MethodDef
    { methodParams :: [String]
    , methodBody   :: [Stmt]
    }

-- Classe: pai, campos e métodos
data ClassDef = ClassDef
    { classParent  :: Maybe String
    , classFields  :: [String]
    , classMethods :: Map String MethodDef
    }

data InterpEnv = InterpEnv
    { fileName   :: FilePath
    , funcEnv    :: Map String FuncDef      -- funções do programa
    , classEnv   :: Map String ClassDef     -- tabela de classes
    , outputFn   :: String -> IO ()         -- usado por print
    , inputFn    :: IO (Maybe String)       -- usado por input
    }

data RuntimeError = RuntimeError Position String

type Interp a = ReaderT InterpEnv (StateT Scopes (ExceptT RuntimeError IO)) a

-- Começa com o escopo global vazio
runInterp :: InterpEnv -> Interp a -> IO (Either RuntimeError a)
runInterp env m = runExceptT (evalStateT (runReaderT m env) [Map.empty])

runtimeError :: Position -> String -> Interp a
runtimeError pos msg = throwError (RuntimeError pos msg)

-- Se o operador deu erro, lança o erro com a posição
checkOp :: Position -> Either String Value -> Interp Value
checkOp pos r = case r of
    Right v -> pure v
    Left msg -> runtimeError pos msg

-- Formato: arquivo:linha:coluna: runtime error: mensagem
formatRuntimeError :: FilePath -> RuntimeError -> String
formatRuntimeError file (RuntimeError pos msg) =
    file ++ ":" ++ show (line pos) ++ ":" ++ show (column pos) ++ ": runtime error: " ++ msg

-- Variáveis

-- Busca o valor da variável; se não achar, procura nas funções
askVar :: Position -> String -> Interp Value
askVar pos v = do
    mref <- lookupVarRef v
    case mref of
        Just ref -> liftIO (readIORef ref)
        Nothing -> do
            fenv <- asks funcEnv
            case Map.lookup v fenv of
                Just fd -> pure (VFunction v (funcParams fd) (funcBody fd))
                Nothing -> runtimeError pos ("undefined variable '" ++ v ++ "'")

-- Procura do escopo mais interno para o mais externo
lookupVarRef :: String -> Interp (Maybe (IORef Value))
lookupVarRef v = do
    env <- get
    pure (findRef env)
  where
    findRef [] = Nothing
    findRef (scope : rest) = case Map.lookup v scope of
        Just r -> Just r
        Nothing -> findRef rest

-- Cria a variável no escopo atual
declareVar :: String -> Value -> Interp ()
declareVar v val = do
    r <- liftIO (newIORef val)
    modify (\env -> case env of
        (scope : rest) -> Map.insert v r scope : rest
        [] -> [Map.singleton v r])

-- Atualiza a variável; se ela não existe, cria
updateVar :: String -> Value -> Interp ()
updateVar v val = do
    mref <- lookupVarRef v
    case mref of
        Just r -> liftIO (writeIORef r val)
        Nothing -> declareVar v val

-- Executa um bloco com um escopo novo
withLocalEnv :: Interp a -> Interp a
withLocalEnv m = do
    saved <- get              -- salva o ambiente atual
    put (Map.empty : saved)
    r <- m                    -- executa
    put saved                 -- volta o ambiente
    pure r

-- Executa com um ambiente novo só com os parâmetros
withFreshEnv :: [(String, Value)] -> Interp a -> Interp a
withFreshEnv bindings m = do
    scope <- newScope bindings
    withEnv [scope] m

-- Executa com o ambiente dado e depois volta o anterior
withEnv :: Scopes -> Interp a -> Interp a
withEnv env m = do
    saved <- get
    put env
    r <- m
    put saved
    pure r

-- Cria um escopo com os pares (nome, valor)
newScope :: [(String, Value)] -> Interp (Map String (IORef Value))
newScope bindings = do
    refs <- mapM (\(v, val) -> do { r <- liftIO (newIORef val); pure (v, r) }) bindings
    pure (Map.fromList refs)

-- Classes

-- Procura o método na classe e depois nas classes pai
lookupMethod :: String -> String -> Interp (Maybe MethodDef)
lookupMethod cname m = do
    cenv <- asks classEnv
    pure (search cenv cname (0 :: Int))
  where
    search cenv c depth
        | depth > Map.size cenv = Nothing        -- evita laço infinito
        | otherwise = case Map.lookup c cenv of
            Nothing -> Nothing
            Just cdef -> case Map.lookup m (classMethods cdef) of
                Just md -> Just md
                Nothing -> case classParent cdef of
                    Just p -> search cenv p (depth + 1)
                    Nothing -> Nothing

-- Campos da classe e dos pais
allFields :: String -> Interp [String]
allFields cname = do
    cenv <- asks classEnv
    pure (collect cenv cname (0 :: Int))
  where
    collect cenv c depth
        | depth > Map.size cenv = []
        | otherwise = case Map.lookup c cenv of
            Nothing -> []
            Just cdef ->
                maybe [] (\p -> collect cenv p (depth + 1)) (classParent cdef) ++ classFields cdef
