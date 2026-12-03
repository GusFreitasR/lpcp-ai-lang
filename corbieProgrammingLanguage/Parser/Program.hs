module Parser.Program where

import Data.List (isInfixOf, isPrefixOf)
import Scanner
import Text.Parsec hiding (errorPos)
import Text.Parsec.Error (errorMessages, errorPos, messageString, showErrorMessages)
import Text.Parsec.Pos (newPos, sourceColumn, sourceLine, sourceName)
import Parser.Types
import Parser.Tokens (anyTok, showTokenReadable)
import Parser.Statements
import Parser.Semantic (initialSemanticState)
import Parser.Pretty (prettyProgram, prettySymbolTable)
import Parser.Evaluator (executeProgram)

initStartPos :: Parser ()
initStartPos = do
  toks <- getInput
  case toks of
    (Token (AlexPn _ line col) _ : _) -> do
      sp <- getPosition
      setPosition (newPos (sourceName sp) line col)
    [] -> return ()

checkTrailingTokens :: Parser ()
checkTrailingTokens = do
  mNext <- optionMaybe (lookAhead anyTok)
  case mNext of
    Nothing -> return ()
    Just (Token (AlexPn _ line col) CloseBrace) ->
      fail ("Syntax error at line " ++ show line ++ ", column " ++ show col
        ++ ": unexpected '}' without matching '{'")
    Just tok@(Token (AlexPn _ line col) _) ->
      fail ("Syntax error at line " ++ show line ++ ", column " ++ show col
        ++ ": unexpected " ++ showTokenReadable tok)

program :: Parser Program
program = do
  initStartPos
  statements <- many1 stmt
  checkTrailingTokens
  eof
  return (Program statements)

findLexicalError :: [Token] -> Maybe (AlexPosn, String)
findLexicalError [] = Nothing
findLexicalError (Token pos (LexicalError bad) : _) = Just (pos, bad)
findLexicalError (_ : rest) = findLexicalError rest

formatLexicalError :: Int -> Int -> String -> String
formatLexicalError line col msg =
  let detail = case msg of
        [_] -> "unexpected character " ++ show msg
        _   -> msg
  in "Lexical error at line " ++ show line ++ ", column " ++ show col ++ ": " ++ detail

formatParseError :: ParseError -> String
formatParseError err =
  let pos  = errorPos err
      loc  = "line " ++ show (sourceLine pos) ++ ", column " ++ show (sourceColumn pos)
      msgs = map messageString (errorMessages err)
  in case filter (\m -> "Semantic error at " `isPrefixOf` m || "Syntax error at " `isPrefixOf` m) msgs of
       (exactMsg : _) -> exactMsg
       [] -> case filter ("Semantic error:" `isInfixOf`) msgs of
         (semMsg : _) -> semMsg ++ " (at " ++ loc ++ ")"
         [] ->
           let details = dropWhile (== '\n')
                 (showErrorMessages "or" "unknown parse error" "expecting" "unexpected" "end of input" (errorMessages err))
           in "Syntax error at " ++ loc ++ ":\n" ++ details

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
      putStrLn (formatLexicalError line col bad)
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
