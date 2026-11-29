module Parser.SymbolTable where

import Scanner
import Parser.Types

initialParserState :: ParserState
initialParserState = ParserState
  { symTable     = []
  , scopeStack   = ["global"]
  , scopeCounter = 0
  , varTypes     = []
  , funcSigs     = []
  , funcReturn   = Nothing
  }

currentScopeName :: ParserState -> String
currentScopeName st = case scopeStack st of
  (s : _) -> s
  []      -> "global"

scopedName :: String -> String -> String
scopedName scope name = scope ++ "#" ++ name

scopedToken :: String -> Token -> Token
scopedToken scope (Token pos (Identifier name)) = Token pos (Identifier (scopedName scope name))
scopedToken _ tok = tok

enterNamedScope :: String -> ParserState -> ParserState
enterNamedScope name st =
  let (parent, base) = case scopeStack st of
        (s : rest) -> (s, s : rest)
        []         -> ("global", ["global"])
      nextScope = parent ++ "." ++ name
  in st { scopeStack = nextScope : base }

enterAnonScope :: String -> ParserState -> ParserState
enterAnonScope prefix st =
  let (parent, base) = case scopeStack st of
        (s : rest) -> (s, s : rest)
        []         -> ("global", ["global"])
      nextId    = scopeCounter st + 1
      nextScope = parent ++ "." ++ prefix ++ "_" ++ show nextId
  in st { scopeStack = nextScope : base, scopeCounter = nextId }

exitScope :: ParserState -> ParserState
exitScope st = case scopeStack st of
  (_ : outer@(_ : _)) -> st { scopeStack = outer }
  []                  -> st { scopeStack = ["global"] }
  _                   -> st

symtable_lookup :: Token -> SymbolTable -> Maybe (Token, Token, Bool)
symtable_lookup _ [] = Nothing
symtable_lookup token1@(Token _ c1) (entry@(Token _ c2, _, _) : rest)
  | c1 == c2  = Just entry
  | otherwise = symtable_lookup token1 rest

symtable_insert :: (Token, Token, Bool) -> SymbolTable -> Either String SymbolTable
symtable_insert symbol@(keyTok, _, _) table =
  case symtable_lookup keyTok table of
    Just _  -> Left "variable already declared"
    Nothing -> Right (symbol : table)

-- | Atualiza o token de valor preservando a posicao original da declaracao
--   (token2) e impedindo sobrescrita de entradas marcadas como imutaveis.
symtable_update :: (Token, Token) -> SymbolTable -> Either String SymbolTable
symtable_update _ [] = Left "variable not found"
symtable_update (token1@(Token _ c1), v1) ((token2@(Token _ c2), v2, isConst) : rest)
  | c1 == c2 =
      if isConst
        then Left "cannot overwrite constant symbol"
        else Right ((token2, v1, False) : rest)
  | otherwise = case symtable_update (token1, v1) rest of
      Left err -> Left err
      Right xs -> Right ((token2, v2, isConst) : xs)

symtable_remove :: Token -> SymbolTable -> Either String SymbolTable
symtable_remove _ [] = Left "variable not found"
symtable_remove token1@(Token _ c1) ((token2@(Token _ c2), v2, isConst) : rest)
  | c1 == c2  = Right rest
  | otherwise = case symtable_remove token1 rest of
      Left err -> Left err
      Right xs -> Right ((token2, v2, isConst) : xs)

symtable_lookup_scoped :: String -> ParserState -> Maybe (String, (Token, Token, Bool))
symtable_lookup_scoped name st = go (scopeStack st)
  where
    go [] = Nothing
    go (scope : outer) =
      let key = scopedName scope name
          dummyTok = Token (AlexPn 0 0 0) (Identifier key)
      in case symtable_lookup dummyTok (symTable st) of
           Just entry -> Just (key, entry)
           Nothing    -> go outer

lookupInCurrentScope :: String -> ParserState -> Maybe (String, (Token, Token, Bool))
lookupInCurrentScope name st =
  let key = scopedName (currentScopeName st) name
      dummyTok = Token (AlexPn 0 0 0) (Identifier key)
  in case symtable_lookup dummyTok (symTable st) of
       Just entry -> Just (key, entry)
       Nothing    -> Nothing

lookupByKey :: String -> ParserState -> Maybe (Token, Token, Bool)
lookupByKey key st =
  let dummyTok = Token (AlexPn 0 0 0) (Identifier key)
  in symtable_lookup dummyTok (symTable st)

upsertAssoc :: Eq k => k -> v -> [(k, v)] -> [(k, v)]
upsertAssoc k v [] = [(k, v)]
upsertAssoc k v ((k', v') : rest)
  | k == k'   = (k, v) : rest
  | otherwise = (k', v') : upsertAssoc k v rest

isConstKey :: String -> ParserState -> Bool
isConstKey key st = case lookupByKey key st of
  Just (_, _, isConst) -> isConst
  Nothing              -> False

isZeroToken :: Token -> Bool
isZeroToken (Token _ (IntLiteral 0))     = True
isZeroToken (Token _ (FloatLiteral 0.0)) = True
isZeroToken _                            = False

isConstZeroKey :: String -> ParserState -> Bool
isConstZeroKey key st = case lookupByKey key st of
  Just (_, valTok, True) -> isZeroToken valTok
  _                      -> False

insertScopedSymbol :: Token -> Token -> CorbieType -> Bool -> ParserState -> Either String ParserState
insertScopedSymbol nameTok valTok typ isConst st =
  let scope = currentScopeName st
      key   = scopedName scope (rawTokName nameTok)
      sTok  = scopedToken scope nameTok
  in case symtable_insert (sTok, valTok, isConst) (symTable st) of
       Left err -> Left err
       Right newTbl -> Right st
         { symTable = newTbl
         , varTypes = upsertAssoc key typ (varTypes st)
         }

updateScopedSymbol :: String -> Token -> Token -> CorbieType -> ParserState -> Either String ParserState
updateScopedSymbol key nameTok valTok typ st =
  let pos  = case nameTok of Token p _ -> p
      sTok = Token pos (Identifier key)
  in case symtable_update (sTok, valTok) (symTable st) of
       Left err -> Left err
       Right newTbl -> Right st
         { symTable = newTbl
         , varTypes = upsertAssoc key typ (varTypes st)
         }

rawTokName :: Token -> String
rawTokName (Token _ (Identifier s)) = s
rawTokName (Token _ tc)             = show tc
