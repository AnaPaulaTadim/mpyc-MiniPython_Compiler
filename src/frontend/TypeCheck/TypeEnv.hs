-- Tipos usados pelo verificador, contexto de variáveis e funções auxiliares
module TypeEnv
    ( Ty (..)
    , FunSig (..)
    , VarCtx
    , TcError (..)
    , showTy
    , isTypeVarName
    , typeVars
    , substTy
    , matchTy
    , exprPosition
    , errorPosition
    , formatError
      -- Contexto de variáveis
    , lookupCtx
    , lookupCurrentScope
    , declareCtx
    ) where

import Data.Char (isLower)
import Data.List (intercalate, nub)
import Data.Map (Map)
import qualified Data.Map as Map

import RDSyntax (Expr (..))
import Token (Position (..))

-- Tipos da MiniPython
data Ty
    = TyInt
    | TyFloat
    | TyBool
    | TyStr
    | TyNone
    | TyList Ty
    | TyFun [Ty] Ty          -- (parâmetros) -> retorno
    | TyClass String
    | TyVar String           -- variável de tipo (a, b, ...)
    | TyError                -- tipo usado depois de um erro, para não repetir erros
    deriving (Show, Eq)

-- Assinatura de uma função: tipos dos parâmetros, retorno e posição do def
data FunSig = FunSig
    { sigParams :: [Ty]
    , sigReturn :: Ty
    , sigPos    :: Position
    } deriving (Show)

-- Erro com a posição no código
data TcError = TcError Position String
    deriving (Show, Eq)

errorPosition :: TcError -> Position
errorPosition (TcError pos _) = pos

-- Formato: arquivo:linha:coluna: error: mensagem
formatError :: FilePath -> TcError -> String
formatError file (TcError pos msg) =
    file ++ ":" ++ show (line pos) ++ ":" ++ show (column pos) ++ ": error: " ++ msg

showTy :: Ty -> String
showTy TyInt = "int"
showTy TyFloat = "float"
showTy TyBool = "bool"
showTy TyStr = "str"
showTy TyNone = "None"
showTy (TyList t) = "list[" ++ showTy t ++ "]"
showTy (TyFun ps r) = "(" ++ intercalate ", " (map showTy ps) ++ ") -> " ++ showTy r
showTy (TyClass c) = c
showTy (TyVar a) = a
showTy TyError = "<error>"

-- Nome em minúscula que não é tipo primitivo é variável de tipo
isTypeVarName :: String -> Bool
isTypeVarName name = case name of
    (c : _) -> isLower c && name `notElem` ["int", "float", "bool", "str", "list"]
    [] -> False

-- Variáveis de tipo que aparecem num tipo
typeVars :: Ty -> [String]
typeVars t = nub (go t)
  where
    go (TyVar a) = [a]
    go (TyList a) = go a
    go (TyFun ps r) = concatMap go ps ++ go r
    go _ = []

-- Troca as variáveis de tipo pelos tipos do mapa
substTy :: Map String Ty -> Ty -> Ty
substTy s (TyVar a) = case Map.lookup a s of
    Just t -> t
    Nothing -> TyVar a
substTy s (TyList a) = TyList (substTy s a)
substTy s (TyFun ps r) = TyFun (map (substTy s) ps) (substTy s r)
substTy _ t = t

-- Compara o tipo do parâmetro (que pode ter variáveis de tipo) com o tipo do
-- argumento e vai descobrindo o valor de cada variável.
-- Ex: matchTy vazio (list[a]) (list[int]) = Just [a = int]
matchTy :: Map String Ty -> Ty -> Ty -> Maybe (Map String Ty)
matchTy s _ TyError = Just s
matchTy s (TyVar a) t = case Map.lookup a s of
    Nothing -> Just (Map.insert a t s)          -- primeira vez: guarda o tipo
    Just t' -> if t' == t then Just s else Nothing
matchTy s (TyList p) (TyList t) = matchTy s p t
matchTy s (TyFun ps r) (TyFun ts t)
    | length ps == length ts = matchList s (ps ++ [r]) (ts ++ [t])
matchTy s p t = if p == t then Just s else Nothing

matchList :: Map String Ty -> [Ty] -> [Ty] -> Maybe (Map String Ty)
matchList s [] [] = Just s
matchList s (p : ps) (t : ts) = case matchTy s p t of
    Nothing -> Nothing
    Just s' -> matchList s' ps ts
matchList _ _ _ = Nothing

-- Posição de uma expressão
exprPosition :: Expr -> Position
exprPosition e = case e of
    EInt p _ -> p
    EFloat p _ -> p
    EBool p _ -> p
    EString p _ -> p
    EVar p _ -> p
    ENone p -> p
    EBinOp p _ _ _ -> p
    EUnaryOp p _ _ -> p
    EConditional p _ _ _ -> p
    ELambda p _ _ -> p
    ECall p _ _ -> p
    EIndex p _ _ -> p
    EAttribute p _ _ -> p
    EList p _ -> p

-- Contexto de variáveis: um Map para cada escopo, o primeiro é o mais interno
type VarCtx = [Map String Ty]

-- Procura do escopo mais interno para o mais externo
lookupCtx :: String -> VarCtx -> Maybe Ty
lookupCtx _ [] = Nothing
lookupCtx v (scope : rest) = case Map.lookup v scope of
    Just t -> Just t
    Nothing -> lookupCtx v rest

-- Procura só no escopo atual (para achar declaração repetida)
lookupCurrentScope :: String -> VarCtx -> Maybe Ty
lookupCurrentScope v (scope : _) = Map.lookup v scope
lookupCurrentScope _ [] = Nothing

-- Coloca a variável no escopo atual
declareCtx :: String -> Ty -> VarCtx -> VarCtx
declareCtx v t (scope : rest) = Map.insert v t scope : rest
declareCtx v t [] = [Map.singleton v t]
