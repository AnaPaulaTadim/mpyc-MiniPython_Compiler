-- Ponto de entrada de linha de comando para o lexer e os três parsers
module Main (main) where

import Data.List (isPrefixOf)
import Data.Tree (drawTree)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hFlush, hPutStrLn, isEOF, stderr, stdout)

import AST (Program, toTree)
import LALR (parseMiniPythonFile)
import Lexer (lexerFile, showToken)
import PEGParser (parseProgramPEG)
import RDParser (programParserWithFile)
import Interpreter (runProgram)
import TypeCheck (typeCheck)

helpText :: String
helpText = unlines
  [ "Uso: mpyc [OPCAO] <arquivo.mpy>"
  , ""
  , "Opcoes:"
  , "  --lex          Executa somente o analisador lexico e imprime os tokens"
  , "  --parse-rd     Parser descendente recursivo e imprime a AST (padrao)"
  , "  --parse-peg    Parser PEG e imprime a AST"
  , "  --parse-lalr   Parser LALR e imprime a AST"
  , "  --check        Parser RD seguido da verificacao de tipos"
  , "  --check-rd     Parser RD seguido da verificacao de tipos"
  , "  --check-peg    Parser PEG seguido da verificacao de tipos"
  , "  --check-lalr   Parser LALR seguido da verificacao de tipos"
  , "  --run          Verifica os tipos e interpreta o programa"
  , "  --help         Exibe esta ajuda"
  ]

-- Um lexing bem-sucedido imprime um token por linha; as falhas vão para o stderr
runLex :: FilePath -> IO ()
runLex path = do
  src <- readFile path
  case lexerFile path src of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right ts -> mapM_ (putStrLn . showToken) ts

runParseRd :: FilePath -> IO ()
runParseRd path = do
  src <- readFile path
  case lexerFile path src of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right ts -> case programParserWithFile path ts of
      Left err   -> hPutStrLn stderr err >> exitFailure
      Right prog -> putStrLn (drawTree (toTree prog))

runParsePeg :: FilePath -> IO ()
runParsePeg path = do
  src <- readFile path
  case lexerFile path src of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right ts -> case parseProgramPEG path ts of
      Left err   -> hPutStrLn stderr err >> exitFailure
      Right prog -> putStrLn (drawTree (toTree prog))

runParseLalr :: FilePath -> IO ()
runParseLalr path = do
  src <- readFile path
  let result = parseMiniPythonFile path src
  case result of
    Left err   -> hPutStrLn stderr err >> exitFailure
    Right prog -> putStrLn (drawTree (toTree prog))

-- Qual parser usar (os três geram a mesma AST)
data ParserKind = UseRd | UsePeg | UseLalr

parseWith :: ParserKind -> FilePath -> String -> Either String Program
parseWith UseLalr path src = parseMiniPythonFile path src
parseWith UsePeg path src = lexerFile path src >>= parseProgramPEG path
parseWith UseRd path src = lexerFile path src >>= programParserWithFile path

-- Roda o parser escolhido e o verificador de tipos; os erros vão para o stderr
runCheck :: ParserKind -> FilePath -> IO ()
runCheck kind path = do
  src <- readFile path
  case parseWith kind path src of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right prog -> case typeCheck path prog of
      Left errs -> mapM_ (hPutStrLn stderr) errs >> exitFailure
      Right () -> pure ()

-- Roda o parser RD, verifica os tipos e, se não tiver erro, interpreta o programa
runRun :: FilePath -> IO ()
runRun path = do
  src <- readFile path
  case parseWith UseRd path src of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right prog -> case typeCheck path prog of
      Left errs -> mapM_ (hPutStrLn stderr) errs >> exitFailure
      Right () -> do
        result <- runProgram path printLine readLine prog
        case result of
          Left err -> hPutStrLn stderr err >> exitFailure
          Right () -> pure ()
  where
    printLine s = putStrLn s >> hFlush stdout
    readLine = do
      eof <- isEOF
      if eof then pure Nothing else Just <$> getLine

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--help"]         -> putStr helpText
    ["--lex", f]       -> runLex f
    ["--parse-rd", f]  -> runParseRd f
    ["--parse-peg", f] -> runParsePeg f
    ["--parse-lalr", f] -> runParseLalr f
    ["--check", f]      -> runCheck UseRd f
    ["--check-rd", f]   -> runCheck UseRd f
    ["--check-peg", f]  -> runCheck UsePeg f
    ["--check-lalr", f] -> runCheck UseLalr f
    ["--run", f]        -> runRun f
    [f] | not ("--" `isPrefixOf` f) -> runParseRd f
    _ -> hPutStrLn stderr helpText >> exitFailure