module Parser.Statements where

import Scanner
import Text.Parsec
import Parser.Types
import Parser.Tokens
import Parser.SymbolTable
import Parser.Expressions
import Parser.Semantic

-- =========================================================================
-- Helpers de erro sintatico com linha/coluna exata (;, { e })
-- =========================================================================

syntaxErrorAt :: Token -> String -> Parser a
syntaxErrorAt (Token (AlexPn _ line col) _) msg =
  fail ("Syntax error at line " ++ show line ++ ", column " ++ show col ++ ": " ++ msg)

syntaxErrorAtLine :: Int -> String -> Parser a
syntaxErrorAtLine line msg =
  fail ("Syntax error at line " ++ show line ++ ": " ++ msg)

expectSemiColonFor :: Token -> Parser ()
expectSemiColonFor (Token (AlexPn _ declLine _) _) =
  (semiColonToken >> return ())
  <|> do
    mNext <- optionMaybe (lookAhead anyTok)
    case mNext of
      Nothing ->
        syntaxErrorAtLine declLine "missing ';' at end of statement"
      Just nextTok@(Token (AlexPn _ nextLine nextCol) _) ->
        if nextLine > declLine
          then syntaxErrorAtLine declLine
                 ("missing ';' at end of statement (found " ++ showTokenReadable nextTok
                  ++ " at line " ++ show nextLine ++ ", column " ++ show nextCol ++ ")")
          else syntaxErrorAt nextTok
                 ("missing ';' before " ++ showTokenReadable nextTok)

expectOpenBrace :: String -> Token -> Parser Token
expectOpenBrace ctx (Token (AlexPn _ hdrLine _) _) =
  openBraceToken
  <|> do
    mNext <- optionMaybe (lookAhead anyTok)
    case mNext of
      Nothing ->
        syntaxErrorAtLine hdrLine ("missing '{' to open " ++ ctx)
      Just nextTok@(Token (AlexPn _ nextLine nextCol) _) ->
        syntaxErrorAtLine hdrLine
          ("missing '{' to open " ++ ctx ++ " (found " ++ showTokenReadable nextTok
           ++ " at line " ++ show nextLine ++ ", column " ++ show nextCol ++ ")")

expectCloseBrace :: String -> Token -> Parser Token
expectCloseBrace ctx (Token (AlexPn _ openLine openCol) _) =
  closeBraceToken
  <|> do
    mNext <- optionMaybe (lookAhead anyTok)
    case mNext of
      Nothing ->
        syntaxErrorAtLine openLine
          ("missing '}' to close " ++ ctx ++ " opened at line " ++ show openLine ++ ", column " ++ show openCol)
      Just nextTok ->
        syntaxErrorAt nextTok
          ("missing '}' to close " ++ ctx ++ " opened at line " ++ show openLine ++ ", column " ++ show openCol
           ++ " (found " ++ showTokenReadable nextTok ++ ")")

blockStatements :: String -> Token -> Parser [Stmt]
blockStatements ctx hdrTok = do
  openTok <- expectOpenBrace ctx hdrTok
  statements <- many stmt
  _ <- expectCloseBrace ctx openTok
  return statements

scopedBlock :: String -> String -> Token -> Parser [Stmt]
scopedBlock prefix ctx hdrTok = do
  openTok <- expectOpenBrace ctx hdrTok
  modifyState (enterAnonScope prefix)
  statements <- many stmt
  _ <- expectCloseBrace ctx openTok
  modifyState exitScope
  return statements

stmt :: Parser Stmt
stmt = choice
  [ funcDefStmt, ifStmt, whileStmt, forStmt
  , assignOrCallStmt
  , printStmt
  , returnStmt
  , constDeclStmt
  , modelDefStmt, enumDefStmt
  ]

assignOrCallStmt :: Parser Stmt
assignOrCallStmt = do
  isCall <- optionMaybe (try (lookAhead (idToken >> openParenToken)))
  case isCall of
    Just _  -> funcCallStmt
    Nothing -> assignStmt

funcDefStmt :: Parser Stmt
funcDefStmt = do
  defTok <- defToken
  nameTok <- idToken
  openParenToken
  params <- sepBy idToken commaToken
  closeParenToken
  scopedFn <- declareFunc nameTok defTok params
  stBefore <- getState
  let prevRet = funcReturn stBefore
  modifyState (\s -> enterNamedScope (tokenName nameTok) (s { funcReturn = Just Nothing }))
  mapM_ (\param -> declareParam param defTok) params
  body <- blockStatements ("function '" ++ tokenName nameTok ++ "'") defTok
  finalizeFuncReturn scopedFn (length params)
  modifyState (\s -> (exitScope s) { funcReturn = prevRet })
  return (FuncDefStmt (tokenName nameTok) (map tokenName params) body)

ifStmt :: Parser Stmt
ifStmt = do
  ifTok <- ifToken
  openParenToken
  condition <- logicExpr
  closeParenToken
  condType <- evalExpr condition
  checkBoolCondition "if" condType
  thenBlock <- scopedBlock "if" "if block" ifTok
  elseBlock <- optionMaybe elsePart
  return (IfStmt condition thenBlock elseBlock)

elsePart :: Parser [Stmt]
elsePart = do
  elseTok <- elseToken
  fmap (: []) ifStmt <|> scopedBlock "else" "else block" elseTok

whileStmt :: Parser Stmt
whileStmt = do
  whileTok <- whileToken
  openParenToken
  condition <- logicExpr
  closeParenToken
  condType <- evalExpr condition
  checkBoolCondition "while" condType
  body <- scopedBlock "while" "while loop" whileTok
  return (WhileStmt condition body)

forStmt :: Parser Stmt
forStmt = do
  forTok <- forToken
  openParenToken
  isForIn <- optionMaybe (try (lookAhead (idToken >> inToken)))
  case isForIn of
    Just _  -> forIn forTok
    Nothing -> forTraditional forTok

forTraditional :: Token -> Parser Stmt
forTraditional forTok = do
  modifyState (enterAnonScope "for")
  (initial, initTok) <- assignParserWithTok
  expectSemiColonFor initTok
  condition <- logicExpr
  condType <- evalExpr condition
  checkBoolCondition "for" condType
  expectSemiColonFor forTok
  step <- assignParser
  closeParenToken
  body <- blockStatements "for loop" forTok
  modifyState exitScope
  return (ForStmt initial condition step body)

forIn :: Token -> Parser Stmt
forIn forTok = do
  variable <- idToken
  inTok <- inToken
  source <- expr
  closeParenToken
  srcType <- evalExpr source
  if not (isIterable srcType)
    then semanticErrorAt variable ("'for ... in' source must be iterable, got " ++ show srcType)
    else do
      modifyState (enterAnonScope "for")
      declareSymbol variable inTok TDynamic False
      body <- blockStatements "for-in loop" forTok
      modifyState exitScope
      return (ForInStmt (tokenName variable) source body)

assignStmt :: Parser Stmt
assignStmt = do
  (assignNode, baseTok) <- assignParserWithTok
  expectSemiColonFor baseTok
  return (AssignStmt assignNode)

assignParser :: Parser Assign
assignParser = fmap fst assignParserWithTok

assignParserWithTok :: Parser (Assign, Token)
assignParserWithTok = do
  (variable, baseTok) <- varParser
  operation <- assignOpParser
  value <- logicExpr
  checkAssign baseTok variable operation value
  return (AssignNode variable operation value, baseTok)

assignOpParser :: Parser AssignOp
assignOpParser = choice
  [ assignToken >> return OpAssign, plusAssignToken >> return OpPlusAssign
  , minusAssignToken >> return OpMinusAssign, multAssignToken >> return OpMultAssign
  , divAssignToken >> return OpDivAssign
  ]

funcCallStmt :: Parser Stmt
funcCallStmt = do
  nameTok <- lookAhead idToken
  fc@(CallFunc fnName args) <- funcCallParser
  _ <- checkFuncCall fnName args
  expectSemiColonFor nameTok
  return (FuncCallStmt fc)

returnStmt :: Parser Stmt
returnStmt = do
  retTok <- returnToken
  mExpr <- optionMaybe logicExpr
  checkReturnStmt retTok mExpr
  expectSemiColonFor retTok
  return (ReturnStmt mExpr)

printStmt :: Parser Stmt
printStmt = do
  pTok <- printToken
  openParenToken
  value <- logicExpr
  closeParenToken
  _ <- evalExpr value
  expectSemiColonFor pTok
  return (PrintStmt value)

constDeclStmt :: Parser Stmt
constDeclStmt = do
  constTok <- constToken
  nameTok <- idToken
  assignToken
  (value, mValTok) <- constValParser
  expectSemiColonFor constTok
  declareConst nameTok value mValTok
  return (ConstDeclStmt (tokenName nameTok) value)

constValParser :: Parser (Expr, Maybe Token)
constValParser = choice
  [ do
      signTok <- minusToken
      choice
        [ do Token _ (IntLiteral n) <- intToken
             return (LitExpr (IntLit (-n)), Just (Token (tokPos signTok) (IntLiteral (-n))))
        , do Token _ (FloatLiteral n) <- floatToken
             return (LitExpr (FloatLit (-n)), Just (Token (tokPos signTok) (FloatLiteral (-n))))
        ]
  , do
      signTok <- plusToken
      choice
        [ do Token _ (IntLiteral n) <- intToken
             return (LitExpr (IntLit n), Just (Token (tokPos signTok) (IntLiteral n)))
        , do Token _ (FloatLiteral n) <- floatToken
             return (LitExpr (FloatLit n), Just (Token (tokPos signTok) (FloatLiteral n)))
        ]
  , do t@(Token _ (IntLiteral n)) <- intToken; return (LitExpr (IntLit n), Just t)
  , do t@(Token _ (FloatLiteral n)) <- floatToken; return (LitExpr (FloatLit n), Just t)
  , do t@(Token _ (StringLiteral s)) <- stringToken; return (LitExpr (StringLit s), Just t)
  , do t@(Token _ (BoolLiteral b)) <- boolToken; return (LitExpr (BoolLit b), Just t)
  , do t <- idToken; return (VarExpr (SimpleVar t), Just t)
  ]

modelDefStmt :: Parser Stmt
modelDefStmt = do
  modelTok <- modelToken
  nameTok <- idToken
  declareModel nameTok modelTok
  stBefore <- getState
  let prevRet = funcReturn stBefore
  modifyState (\s -> enterNamedScope (tokenName nameTok) (s { funcReturn = Nothing }))
  body <- blockStatements ("model '" ++ tokenName nameTok ++ "'") modelTok
  modifyState (\s -> (exitScope s) { funcReturn = prevRet })
  return (ModelDefStmt (tokenName nameTok) body)

enumDefStmt :: Parser Stmt
enumDefStmt = do
  enumTok <- enumToken
  nameTok <- idToken
  openTok <- expectOpenBrace ("enum '" ++ tokenName nameTok ++ "'") enumTok
  members <- sepBy1 idToken commaToken
  _ <- expectCloseBrace ("enum '" ++ tokenName nameTok ++ "'") openTok
  declareEnum nameTok enumTok members
  return (EnumDefStmt (tokenName nameTok) (map tokenName members))
