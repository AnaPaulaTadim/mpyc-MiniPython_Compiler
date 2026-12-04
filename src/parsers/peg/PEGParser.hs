-- | Analisador sintático PEG (typed-peg) da MiniPython
--
-- Mesma interface do RDParser: recebe os tokens do lexer e devolve a mesma AST
-- (RDSyntax), de modo que as fases seguintes não dependem da estratégia de análise
module PEGParser (parseProgramPEG) where

import PEG

import PEGActions (StmtT, renderTokens, syntaxError)
import PEGGrammar (pegProgram)
import Token

-- | Em caso de erro, devolve @arquivo:linha:coluna: error: ...@ com a posição
-- mais à direita em que o reconhecimento falhou
parseProgramPEG :: FilePath -> [Token] -> Either String [StmtT]
parseProgramPEG file tokens =
  case validateContext file tokens of
    Left err -> Left err
    Right () -> case parse (pegProgram table) source of
      OK prog _ _ -> Right prog
      Fail err    -> Left (syntaxError file table (errOffset err))
  where
    (source, table) = renderTokens tokens

data BlockKind = Function | Loop | Other deriving (Eq)

validateContext :: FilePath -> [Token] -> Either String ()
validateContext file tokens = go (filter ((/= TkEOF) . tokenLexeme) tokens) [] Nothing Nothing
  where
    go [] _ _ _ = Right ()
    go (tok:rest) blocks header parameterNames =
      case tokenLexeme tok of
        TkNewline -> go rest blocks header Nothing
        TkIndent -> go rest (blockKind header : blocks) Nothing Nothing
        TkDedent -> go rest (dropOne blocks) header parameterNames
        TkDef -> go rest blocks (Just Function) parameterNames
        TkWhile -> go rest blocks (Just Loop) parameterNames
        TkFor -> go rest blocks (Just Loop) parameterNames
        TkLParen
          | header == Just Function -> go rest blocks header (Just [])
        TkReturn
          | not (hasBlock Function blocks) -> Left (contextError file tok "'return' outside a function")
        TkBreak
          | not (hasBlock Loop blocks) -> Left (contextError file tok "'break' outside a loop")
        TkIdent name
          | Just names <- parameterNames
          , isParameterStart rest
                , name `elem` names -> Left (duplicateParameterError file tok name)
          | Just names <- parameterNames
          , isParameterStart rest -> go rest blocks header (Just (name : names))
        _ -> go rest blocks header parameterNames

    isParameterStart remaining = case remaining of
      (Token _ TkColon : _) -> True
      (Token _ TkComma : _) -> True
      _ -> False

    dropOne (_:xs) = xs
    dropOne [] = []

    hasBlock wanted = any (== wanted)

    blockKind (Just kind) = kind
    blockKind Nothing = Other

contextError :: FilePath -> Token -> String -> String
contextError file (Token pos _) message =
  file ++ ":" ++ show (line pos) ++ ":" ++ show (column pos) ++ ": error: " ++ message

duplicateParameterError :: FilePath -> Token -> String -> String
duplicateParameterError file (Token pos _) name =
  file ++ ":" ++ show (line pos) ++ ":" ++ show (column pos + 6)
    ++ ": error: duplicate parameter: '" ++ name ++ "'"