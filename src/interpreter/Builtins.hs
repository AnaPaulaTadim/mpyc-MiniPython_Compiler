-- Funções primitivas: print, input, int, float, str, bool, len, range e append
module Builtins
    ( isBuiltin
    , callBuiltin
    ) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Char (isSpace)
import Data.IORef (modifyIORef, newIORef, readIORef)

import Env
import Token (Position)
import Value

isBuiltin :: String -> Bool
isBuiltin name = name `elem` ["print", "input", "int", "float", "str", "bool", "len", "range", "append"]

-- Os tipos dos argumentos já foram conferidos pelo verificador de tipos
callBuiltin :: Position -> String -> [Value] -> Interp Value
-- print
callBuiltin _ "print" [VStr s] = do
    out <- asks outputFn
    liftIO (out s)
    pure VNone
-- input
callBuiltin pos "input" [] = do
    inp <- asks inputFn
    ml <- liftIO inp
    case ml of
        Just l -> pure (VStr l)
        Nothing -> runtimeError pos "input(): end of input"
-- int
callBuiltin pos "int" [VStr s] = case reads (trim s) :: [(Integer, String)] of
    [(n, "")] -> pure (VInt n)
    _ -> runtimeError pos ("invalid literal for int(): '" ++ s ++ "'")
callBuiltin _ "int" [VFloat d] = pure (VInt (truncate d))     -- tira a parte decimal
-- float
callBuiltin pos "float" [VStr s] = case reads (trim s) :: [(Double, String)] of
    [(d, "")] -> pure (VFloat d)
    _ -> runtimeError pos ("could not convert string to float: '" ++ s ++ "'")
callBuiltin _ "float" [VInt n] = pure (VFloat (fromInteger n))
-- str
callBuiltin _ "str" [v] = pure (VStr (showValue v))
-- bool: 0 é False
callBuiltin _ "bool" [VInt n] = pure (VBool (n /= 0))
-- len
callBuiltin _ "len" [VList ref] = do
    xs <- liftIO (readIORef ref)
    pure (VInt (toInteger (length xs)))
callBuiltin _ "len" [VStr s] = pure (VInt (toInteger (length s)))
-- range
callBuiltin pos "range" [VInt n] = makeRange pos 0 n 1
callBuiltin pos "range" [VInt s, VInt e] = makeRange pos s e 1
callBuiltin pos "range" [VInt s, VInt e, VInt step] = makeRange pos s e step
-- append: altera a lista
callBuiltin _ "append" [VList ref, v] = do
    liftIO (modifyIORef ref (\xs -> xs ++ [v]))
    pure VNone
callBuiltin pos name _ = runtimeError pos ("invalid call to '" ++ name ++ "'")

-- Lista com os números de s até e (sem incluir e), de passo em passo
makeRange :: Position -> Integer -> Integer -> Integer -> Interp Value
makeRange pos s e step
    | step == 0 = runtimeError pos "range() step must not be zero"
    | otherwise = do
        let nums = if step > 0
                then takeWhile (< e) [s, s + step ..]
                else takeWhile (> e) [s, s + step ..]
        ref <- liftIO (newIORef (map VInt nums))
        pure (VList ref)

-- Tira os espaços do começo e do fim
trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
