-- Harness de integração executado por `cabal test`, a partir da raiz do projeto
-- Roda lexer, RD, PEG e LALR sobre test/valid e test/invalid e compara o resultado com os arquivos .err

module Main (main) where

import Control.Exception (evaluate)
import Data.List (intercalate, isSuffixOf, sort)
import System.Directory (listDirectory)
import System.Exit (exitFailure)
import System.FilePath ((</>), replaceExtension, takeFileName)
import System.IO (hFlush, stdout)

import LALR (parseMiniPythonFile)
import Lexer (lexerFile)
import PEGParser (parseProgramPEG)
import RDParser (programParserWithFile)
import RDSyntax (Expr (..), Stmt (..), Type (..))
import Token (Position (..), Token)
import TypeCheck (typeCheck)


data Result = Pass | Fail String

-- Executa todos os grupos de teste, imprime o resumo e termina com código de saída diferente de zero se algum caso falhar
main :: IO ()
main = do
    validFiles <- filesWithExtension "test/valid" ".mpy"
    lexicalFiles <- filesWithExtension "test/invalid/lexical" ".mpy"
    syntaxFiles <- filesWithExtension "test/invalid/syntax" ".mpy"

    semanticFiles <- filesWithExtension "test/invalid/semantic" ".mpy"

    validResults <- mapM testValid validFiles
    lexicalResults <- mapM (testInvalid "lexical") lexicalFiles
    syntaxResults <- mapM (testInvalid "syntax") syntaxFiles
    -- Verificação de tipos: válidos não podem ter erros; inválidos comparam com .err
    typedResults <- mapM testValidTypes validFiles
    semanticResults <- mapM testSemantic semanticFiles
    unitResults <- mapM testUnit unitCases

    let results = validResults ++ lexicalResults ++ syntaxResults
            ++ typedResults ++ semanticResults ++ unitResults
        failures = [message | Fail message <- results]
    putStrLn (summary results)
    mapM_ (putStrLn . ("FAIL: " ++)) failures

    if null failures then pure () else exitFailure

summary :: [Result] -> String
summary results =
    show (length results - length failures) ++ " passed, "
        ++ show (length failures) ++ " failed"
  where
    failures = [() | Fail _ <- results]

-- Programa válido: o lexer deve aceitá-lo e os três parsers devem produzir ASTs idênticas
testValid :: FilePath -> IO Result
testValid path = do
    source <- readFile path
    let file = takeFileName path
    case lexerFile file source of
        Left err -> pure (Fail (path ++ ": lexer rejected valid input: " ++ err))
        Right tokens -> do
            -- evaluate força o resultado de cada parser neste ponto, para que uma exceção surja durante o teste
            rdResult <- evaluate (programParserWithFile file tokens)
            pegResult <- evaluate (parseProgramPEG file tokens)
            lalrResult <- evaluate (parseMiniPythonFile file source)
            -- Se algum parser rejeitar, a falha aponta qual deles; se todos aceitarem, as ASTs são comparadas
            case (rdResult, pegResult, lalrResult) of
                (Right rdAst, Right pegAst, Right lalrAst)
                    | rdAst == pegAst && rdAst == lalrAst -> pass path
                    | otherwise -> pure (Fail (path ++ ": RD, PEG and LALR ASTs differ"))
                (Left err, _, _) -> pure (Fail (path ++ ": RD parser rejected valid input: " ++ err))
                (_, Left err, _) -> pure (Fail (path ++ ": PEG parser rejected valid input: " ++ err))
                (_, _, Left err) -> pure (Fail (path ++ ": LALR parser rejected valid input: " ++ err))

-- Programa inválido (lexical ou sintático): a mensagem de erro deve ser igual ao conteúdo do arquivo .err
testInvalid :: String -> FilePath -> IO Result
testInvalid category path = do
    source <- readFile path
    expected <- readFile (replaceExtension path ".err")
    let file = takeFileName path
        -- Monta a falha mostrando o texto esperado e o obtido
        failWith actual =
            pure (Fail (path ++ ": expected:\n" ++ expected ++ "got:\n" ++ actual))
    -- Um erro léxico vem do lexer; se o lexer aceitar o arquivo, o caso é sintático e segue para os parsers
    case lexerFile file source of
        Left actual
            | category == "lexical" ->
                -- O LALR também deve reportar o mesmo erro léxico, pois usa o mesmo lexer
                case parseMiniPythonFile file source of
                    Left lalrError
                        | actual == trimEnd expected
                        , lalrError == trimEnd expected -> pass path
                        | otherwise -> failWith ("Lexer:\n" ++ actual ++ "\nLALR:\n" ++ lalrError)
                    Right _ -> pure (Fail (path ++ ": LALR parser accepted lexically invalid input"))
            -- Fora da categoria lexical o lexer não deveria falhar
            | otherwise -> pure (Fail (path ++ ": unexpected lexical error: " ++ actual))
        Right tokens
            -- Um arquivo lexicalmente inválido não pode ser aceito pelo lexer
            | category == "lexical" -> pure (Fail (path ++ ": lexer accepted invalid input"))
            -- Casos sintáticos seguem para a comparação entre os três parsers
            | category == "syntax" -> testInvalidSyntax file expected source tokens failWith
            -- Qualquer outra categoria não é tratada por este harness
            | otherwise -> pure (Fail (path ++ ": unsupported test category: " ++ category))

-- Programa sintaticamente inválido: RD, PEG e LALR devem rejeitá-lo com a mesma mensagem, igual ao .err
testInvalidSyntax :: FilePath -> String -> String -> [Token] -> (String -> IO Result) -> IO Result
testInvalidSyntax path expected source tokens failWith = do
    -- RD e PEG usam os tokens já gerados; o LALR relê o código-fonte porque tem seu próprio ponto de entrada
    rdResult <- evaluate (programParserWithFile path tokens)
    pegResult <- evaluate (parseProgramPEG path tokens)
    lalrResult <- evaluate (parseMiniPythonFile path source)
    case (rdResult, pegResult, lalrResult) of
        (Right _, _, _) -> pure (Fail (path ++ ": RD parser accepted invalid input; expected:\n" ++ expected))
        (_, Right _, _) -> pure (Fail (path ++ ": PEG parser accepted invalid input; expected:\n" ++ expected))
        (_, _, Right _) -> pure (Fail (path ++ ": LALR parser accepted invalid input; expected:\n" ++ expected))
        (Left rdError, Left pegError, Left lalrError)
            | rdError == trimEnd expected
            , pegError == trimEnd expected
            , lalrError == trimEnd expected -> pass path
            | otherwise ->
                let errors = "RD:\n" ++ rdError ++ "\nPEG:\n" ++ pegError
                        ++ "\nLALR:\n" ++ lalrError
                in if rdError /= pegError || rdError /= lalrError
                    then pure (Fail (path ++ ": parser errors differ:\n" ++ errors))
                    else failWith errors

-- Marca o caso como aprovado e imprime PASS em verde (código de escape ANSI)
pass :: FilePath -> IO Result
pass path = do
    putStrLn ("\ESC[32mPASS\ESC[0m " ++ path)
    hFlush stdout
    pure Pass

filesWithExtension :: FilePath -> String -> IO [FilePath]
filesWithExtension directory extension = do
    entries <- listDirectory directory
    pure (sort [directory </> entry | entry <- entries, extension `isSuffixOf` entry])

trimEnd :: String -> String
trimEnd = reverse . dropWhile (`elem` "\r\n") . reverse
-- ---------------------------------------------------------------------------
-- Verificação de tipos
-- ---------------------------------------------------------------------------

-- Programa válido: deve passar pelo verificador de tipos sem erros
testValidTypes :: FilePath -> IO Result
testValidTypes path = do
    source <- readFile path
    let file = takeFileName path
    case lexerFile file source >>= programParserWithFile file of
        Left err -> pure (Fail (path ++ ": [typecheck] parse failed: " ++ err))
        Right ast -> case typeCheck file ast of
            Right () -> passLabel "typecheck" path
            Left errs -> pure (Fail (path ++ ": [typecheck] valid program rejected:\n"
                ++ intercalate "\n" errs))

-- Programa semanticamente inválido: a AST de cada um dos três parsers deve
-- produzir exatamente as mensagens do arquivo .err (arquivo, linha, coluna,
-- mensagem e ordem)
testSemantic :: FilePath -> IO Result
testSemantic path = do
    source <- readFile path
    expected <- readFile (replaceExtension path ".err")
    let file = takeFileName path
    case lexerFile file source of
        Left err -> pure (Fail (path ++ ": unexpected lexical error: " ++ err))
        Right tokens -> do
            rdResult <- evaluate (programParserWithFile file tokens)
            pegResult <- evaluate (parseProgramPEG file tokens)
            lalrResult <- evaluate (parseMiniPythonFile file source)
            case (rdResult, pegResult, lalrResult) of
                (Right rdAst, Right pegAst, Right lalrAst) -> do
                    let outputs = map (semanticOutput file) [rdAst, pegAst, lalrAst]
                    if all (== trimEnd expected) outputs
                        then passLabel "semantic" path
                        else pure (Fail (path ++ ": expected:\n" ++ expected ++ "got:\n"
                            ++ intercalate "\n----\n" outputs))
                (Left err, _, _) -> pure (Fail (path ++ ": RD parser rejected input: " ++ err))
                (_, Left err, _) -> pure (Fail (path ++ ": PEG parser rejected input: " ++ err))
                (_, _, Left err) -> pure (Fail (path ++ ": LALR parser rejected input: " ++ err))

semanticOutput :: FilePath -> [Stmt] -> String
semanticOutput file ast = case typeCheck file ast of
    Left errs -> intercalate "\n" errs
    Right () -> "<no semantic errors>"

-- break/continue/return fora de contexto já são rejeitados pelos parsers;
-- estes casos verificam diretamente as regras do verificador sobre ASTs
unitCases :: [(String, [Stmt], String)]
unitCases =
    [ ( "unit: 'break' outside a loop"
      , [SBreak (Position 1 1)]
      , "unit.mpy:1:1: error: 'break' outside a loop" )
    , ( "unit: 'continue' outside a loop"
      , [SContinue (Position 2 5)]
      , "unit.mpy:2:5: error: 'continue' outside a loop" )
    , ( "unit: 'return' outside a function"
      , [SReturn (Position 3 1) Nothing]
      , "unit.mpy:3:1: error: 'return' outside a function" )
    , ( "unit: 'break' in a function body outside a loop"
      , [SFunction (Position 1 1) "f" [] (Just TNone) [SBreak (Position 2 5)]]
      , "unit.mpy:2:5: error: 'break' outside a loop" )
    , ( "unit: 'continue' inside while is accepted"
      , [SWhile (Position 1 1) (EBool (Position 1 7) True) [SContinue (Position 2 5)]]
      , "<no semantic errors>" )
    ]

testUnit :: (String, [Stmt], String) -> IO Result
testUnit (name, ast, expected) =
    let actual = semanticOutput "unit.mpy" ast
    in if actual == expected
        then passLabel "unit" name
        else pure (Fail (name ++ ": expected:\n" ++ expected ++ "\ngot:\n" ++ actual))

passLabel :: String -> String -> IO Result
passLabel label name = do
    putStrLn ("\ESC[32mPASS\ESC[0m [" ++ label ++ "] " ++ name)
    hFlush stdout
    pure Pass
