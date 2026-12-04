-- Ambiente de classes (Δ): classe pai, campos tipados, métodos e consultas
-- sobre a hierarquia (herança, subtipagem e override)
module ClassEnv
    ( ClassInfo (..)
    , MethodInfo (..)
    , ClassEnv
    , classExists
    , ancestors
    , isSubclass
    , inheritanceCycle
    , lookupField
    , lookupMethod
    , overriddenMethod
    , methodType
    ) where

import Data.Map (Map)
import qualified Data.Map as Map

import Token (Position)
import TypeEnv (Ty (..))

-- Assinatura de um método, sem o parâmetro self
data MethodInfo = MethodInfo
    { methodParams :: [Ty]
    , methodReturn :: Ty
    , methodPos    :: Position
    , methodOwner  :: String     -- classe em que o método foi declarado
    } deriving (Show)

data ClassInfo = ClassInfo
    { parentClass :: Maybe String
    , fields      :: Map String Ty
    , fieldOrder  :: [String]    -- campos próprios, na ordem de declaração
    , methods     :: Map String MethodInfo
    , classPos    :: Position
    } deriving (Show)

-- Δ : Nome ⇀ ClassInfo
type ClassEnv = Map String ClassInfo

classExists :: ClassEnv -> String -> Bool
classExists env c = Map.member c env

-- A própria classe seguida de seus ancestrais. A lista de visitados
-- impede laço infinito quando há ciclo de herança.
ancestors :: ClassEnv -> String -> [String]
ancestors env = go []
  where
    go seen c
        | c `elem` seen = []
        | otherwise = case Map.lookup c env of
            Nothing -> []
            Just info -> c : maybe [] (go (c : seen)) (parentClass info)

-- D <: C (reflexiva e transitiva)
isSubclass :: ClassEnv -> String -> String -> Bool
isSubclass env d c = c `elem` ancestors env d

-- Verdadeiro se, seguindo as classes pai a partir de c, voltamos a c
inheritanceCycle :: ClassEnv -> String -> Bool
inheritanceCycle env c = go [] c
  where
    go seen x = case Map.lookup x env >>= parentClass of
        Nothing -> False
        Just p
            | p == c -> True
            | p `elem` seen -> False
            | otherwise -> go (p : seen) p

-- Δ(C)(f): procura o campo na classe e depois nos ancestrais
lookupField :: ClassEnv -> String -> String -> Maybe Ty
lookupField env c f =
    firstJust [Map.lookup f (fields info) | a <- ancestors env c, Just info <- [Map.lookup a env]]

-- Procura o método na classe e depois nos ancestrais
lookupMethod :: ClassEnv -> String -> String -> Maybe MethodInfo
lookupMethod env c m =
    firstJust [Map.lookup m (methods info) | a <- ancestors env c, Just info <- [Map.lookup a env]]

-- Método de um ancestral (estrito) que é sobrescrito por m em c
overriddenMethod :: ClassEnv -> String -> String -> Maybe MethodInfo
overriddenMethod env c m = do
    info <- Map.lookup c env
    parent <- parentClass info
    lookupMethod env parent m

methodType :: MethodInfo -> Ty
methodType mi = TyFun (methodParams mi) (methodReturn mi)

firstJust :: [Maybe a] -> Maybe a
firstJust xs = case [x | Just x <- xs] of
    (x : _) -> Just x
    [] -> Nothing
