-- Ambiente de classes (Delta): classe pai, campos e métodos de cada classe
module ClassEnv
    ( ClassInfo (..)
    , MethodInfo (..)
    , ClassEnv
    , classExists
    , ancestors
    , isSubclass
    , lookupField
    , lookupMethod
    , overriddenMethod
    , methodType
    ) where

import Data.Map (Map)
import qualified Data.Map as Map

import Token (Position)
import TypeEnv (Ty (..))

-- Assinatura do método (sem o self)
data MethodInfo = MethodInfo
    { methodParams :: [Ty]
    , methodReturn :: Ty
    , methodPos    :: Position
    , methodOwner  :: String     -- classe onde o método foi declarado
    } deriving (Show)

data ClassInfo = ClassInfo
    { parentClass :: Maybe String
    , fields      :: Map String Ty
    , fieldOrder  :: [String]    -- campos da própria classe, em ordem
    , methods     :: Map String MethodInfo
    , classPos    :: Position
    } deriving (Show)

-- nome da classe -> informações
type ClassEnv = Map String ClassInfo

classExists :: ClassEnv -> String -> Bool
classExists env c = Map.member c env

-- A classe e todos os pais dela (seen evita laço infinito se tiver ciclo)
ancestors :: ClassEnv -> String -> [String]
ancestors env = go []
  where
    go seen c
        | c `elem` seen = []
        | otherwise = case Map.lookup c env of
            Nothing -> []
            Just info -> c : maybe [] (go (c : seen)) (parentClass info)

-- D é subclasse de C? (D <: C)
isSubclass :: ClassEnv -> String -> String -> Bool
isSubclass env d c = c `elem` ancestors env d

-- Procura o campo na classe e depois nos pais
lookupField :: ClassEnv -> String -> String -> Maybe Ty
lookupField env c f =
    firstJust [Map.lookup f (fields info) | a <- ancestors env c, Just info <- [Map.lookup a env]]

-- Procura o método na classe e depois nos pais
lookupMethod :: ClassEnv -> String -> String -> Maybe MethodInfo
lookupMethod env c m =
    firstJust [Map.lookup m (methods info) | a <- ancestors env c, Just info <- [Map.lookup a env]]

-- Método do pai que o método m de c está sobrescrevendo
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
