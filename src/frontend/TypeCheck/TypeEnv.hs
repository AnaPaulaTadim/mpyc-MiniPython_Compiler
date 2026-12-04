-- Tipos usados pelo verificador, contexto de variáveis (Γ) com escopos
-- aninhados e assinaturas de funções (Φ)
module TypeEnv
    ( Ty (..)
    , FunSig (..)
    , VarCtx
    , TcError (..)
    , showTy
    , isTypeVarName
    , applySubst
    , freeMetas
    , rigidVars
    , replaceVars
    , exprPosition
    , errorPosition
    , formatError
      -- Operações sobre o contexto de variáveis
    , emptyCtx
    , enterScope
    , exitScope
    , lookupCtx
    , lookupCurrentScope
    , declareCtx
    , isGlobalScope
    ) where

import Data.Char (isLower)
import Data.List (intercalate, nub)
import Data.Map (Map)
import qualified Data.Map as Map

import RDSyntax (Expr (..))
import Token (Position (..))

-- Tipos internos do verificador. 
data Ty
    = TyInt
    | TyFloat
    | TyBool
    | TyStr
    | TyNone
    | TyList Ty
    | TyFun [Ty] Ty
    | TyClass String
    | TyRigid String
    | TyMeta Int
    | TyError
    deriving (Show, Eq)

-- Assinatura de uma função de nível superior
data FunSig = FunSig
    { sigParams :: [Ty]
    , sigReturn :: Ty
    , sigPos    :: Position   -- posição da declaração (distingue duplicatas)
    } deriving (Show)

-- Erro semântico com a posição do nó da AST
data TcError = TcError Position String
    deriving (Show, Eq)

errorPosition :: TcError -> Position
errorPosition (TcError pos _) = pos

-- <arquivo>:<linha>:<coluna>: error: <mensagem>
formatError :: FilePath -> TcError -> String
formatError file (TcError pos msg) =
    file ++ ":" ++ show (line pos) ++ ":" ++ show (column pos) ++ ": error: " ++ msg

showTy :: Ty -> String
showTy t = case t of
    TyInt -> "int"
    TyFloat -> "float"
    TyBool -> "bool"
    TyStr -> "str"
    TyNone -> "None"
    TyList a -> "list[" ++ showTy a ++ "]"
    TyFun ps r -> "(" ++ intercalate ", " (map showTy ps) ++ ") -> " ++ showTy r
    TyClass c -> c
    TyRigid a -> a
    TyMeta _ -> "?"
    TyError -> "<error>"

-- Identificadores de tipo em minúscula que não são tipos primitivos são
-- variáveis de tipo (§3.5 da especificação)
isTypeVarName :: String -> Bool
isTypeVarName name = case name of
    (c : _) -> isLower c && name `notElem` ["int", "float", "bool", "str", "list"]
    [] -> False

-- Aplica a substituição das variáveis de unificação
applySubst :: Map Int Ty -> Ty -> Ty
applySubst s t = case t of
    TyMeta n -> case Map.lookup n s of
        Just t' -> applySubst s t'
        Nothing -> t
    TyList a -> TyList (applySubst s a)
    TyFun ps r -> TyFun (map (applySubst s) ps) (applySubst s r)
    _ -> t

freeMetas :: Ty -> [Int]
freeMetas t = nub (go t)
  where
    go (TyMeta n) = [n]
    go (TyList a) = go a
    go (TyFun ps r) = concatMap go ps ++ go r
    go _ = []

rigidVars :: Ty -> [String]
rigidVars t = nub (go t)
  where
    go (TyRigid a) = [a]
    go (TyList a) = go a
    go (TyFun ps r) = concatMap go ps ++ go r
    go _ = []

-- Substitui variáveis rígidas e metas (usada na instanciação de esquemas)
replaceVars :: [(String, Ty)] -> [(Int, Ty)] -> Ty -> Ty
replaceVars rigids metas t = case t of
    TyRigid a -> maybe t id (lookup a rigids)
    TyMeta n -> maybe t id (lookup n metas)
    TyList a -> TyList (replaceVars rigids metas a)
    TyFun ps r -> TyFun (map (replaceVars rigids metas) ps) (replaceVars rigids metas r)
    _ -> t

-- Posição de uma expressão (a mesma convenção usada pelos parsers)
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

-- Contexto de variáveis Γ : Var ⇀ Ty, com um Map por escopo.
-- A cabeça da lista é o escopo mais interno.
type VarCtx = [Map String Ty]

emptyCtx :: VarCtx
emptyCtx = [Map.empty]

enterScope :: VarCtx -> VarCtx
enterScope ctx = Map.empty : ctx

exitScope :: VarCtx -> VarCtx
exitScope (_ : rest@(_ : _)) = rest
exitScope ctx = ctx

-- Consulta do escopo mais interno para o mais externo (permite shadowing)
lookupCtx :: String -> VarCtx -> Maybe Ty
lookupCtx v ctx = case [t | scope <- ctx, Just t <- [Map.lookup v scope]] of
    (t : _) -> Just t
    [] -> Nothing

lookupCurrentScope :: String -> VarCtx -> Maybe Ty
lookupCurrentScope v ctx = case ctx of
    (scope : _) -> Map.lookup v scope
    [] -> Nothing

-- Γ[x ↦ T] no escopo corrente
declareCtx :: String -> Ty -> VarCtx -> VarCtx
declareCtx v t ctx = case ctx of
    (scope : rest) -> Map.insert v t scope : rest
    [] -> [Map.singleton v t]

isGlobalScope :: VarCtx -> Bool
isGlobalScope ctx = length ctx == 1
