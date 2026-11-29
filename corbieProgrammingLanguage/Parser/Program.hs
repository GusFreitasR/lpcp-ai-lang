module Parser.Program where

import Data.List (isInfixOf)
import Scanner
import Text.Parsec hiding (errorPos)
import Text.Parsec.Error (errorMessages, errorPos, messageString)
import Text.Parsec.Pos (sourceColumn, sourceLine)
import Parser.Types
import Parser.Statements
import Parser.Semantic (initialSemanticState)
import Parser.Pretty (prettyProgram, prettySymbolTable)
import Parser.Evaluator (executeProgram)

program :: Parser Program
program = do
  statements <- many1 stmt
  eof
  return (Program statements)

findLexicalError :: [Token] -> Maybe (AlexPosn, String)
findLexicalError [] = Nothing
findLexicalError (Token pos (LexicalError bad) : _) = Just (pos, bad)
findLexicalError (_ : rest) = findLexicalError rest

formatParseError :: ParseError -> String
formatParseError err =
  let pos  = errorPos err
      loc  = "line " ++ show (sourceLine pos) ++ ", column " ++ show (sourceColumn pos)
      msgs = map messageString (errorMessages err)
  in case filter ("Semantic error:" `isInfixOf`) msgs of
       (semMsg : _) -> semMsg ++ " (at " ++ loc ++ ")"
       []           -> "Syntax error at " ++ loc ++ ":\n" ++ show err

parser :: FilePath -> [Token] -> IO (Either ParseError (Program, SymbolTable))
parser srcName tokens =
  runParserT (do
    parsed <- program
    st <- getState
    return (parsed, symTable st)
  ) initialSemanticState srcName tokens

runFile :: FilePath -> IO ()
runFile filename = do
  tokens <- getTokens filename
  case findLexicalError tokens of
    Just (AlexPn _ line col, bad) ->
      putStrLn ("Lexical error at line " ++ show line ++ ", column " ++ show col
        ++ ": unexpected character " ++ show bad)
    Nothing -> do
      result <- parser filename tokens
      case result of
        Left err -> putStrLn (formatParseError err)
        Right (ast, symbols) -> do
          putStrLn "=== AST ==="
          putStr (prettyProgram ast)
          putStrLn "=== Symbol Table ==="
          putStr (prettySymbolTable symbols)
          putStrLn "=== Execution Output ==="
          execResult <- executeProgram ast
          case execResult of
            Left rtErr -> putStrLn ("Runtime error: " ++ rtErr)
            Right ()   -> return ()
