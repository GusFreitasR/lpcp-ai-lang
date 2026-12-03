module Parser.Semantic where

import Scanner
import Text.Parsec (getState, modifyState)
import Parser.Types
import Parser.SymbolTable

-- | Coercao numerica centralizada usando fromIntegral do Haskell.
coerceIntToFloat :: Int -> Double
coerceIntToFloat = fromIntegral

promoteNumericType :: CorbieType -> CorbieType -> CorbieType
promoteNumericType TDynamic _     = TDynamic
promoteNumericType _ TDynamic     = TDynamic
promoteNumericType TFloat _       = TFloat
promoteNumericType _ TFloat       = TFloat
promoteNumericType TInt TInt      = TInt
promoteNumericType _ _            = TDynamic

builtInFuncSigs :: [(String, (FuncArity, CorbieType))]
builtInFuncSigs =
  [ ("input",     ((0, Just 1), TDynamic))
  , ("len",       ((1, Just 1), TInt))
  , ("split",     ((2, Just 2), TList ShapeUnknown))
  , ("zeros",     ((1, Nothing), TList ShapeUnknown))
  , ("ones",      ((1, Nothing), TList ShapeUnknown))
  , ("reshape",   ((2, Just 2), TList ShapeUnknown))
  , ("dot",       ((2, Just 2), TDynamic))
  , ("to_int",    ((1, Just 1), TInt))
  , ("to_float",  ((1, Just 1), TFloat))
  , ("to_string", ((1, Just 1), TString))
  , ("to_bool",   ((1, Just 1), TBool))
  , ("int",       ((1, Just 1), TInt))
  , ("float",     ((1, Just 1), TFloat))
  , ("str",       ((1, Just 1), TString))
  , ("bool",      ((1, Just 1), TBool))
  ]

initialSemanticState :: ParserState
initialSemanticState = initialParserState { funcSigs = builtInFuncSigs }

formatAlexPos :: AlexPosn -> String
formatAlexPos (AlexPn _ line col) = "line " ++ show line ++ ", column " ++ show col

semanticError :: String -> Parser a
semanticError msg = fail ("Semantic error: " ++ msg)

semanticErrorAt :: Token -> String -> Parser a
semanticErrorAt tok msg =
  fail ("Semantic error at " ++ formatAlexPos (tokPos tok) ++ ": " ++ msg)

tokPos :: Token -> AlexPosn
tokPos (Token p _) = p

liftEitherState :: Either String ParserState -> Parser ()
liftEitherState (Left err)   = semanticError err
liftEitherState (Right newS) = modifyState (const newS)

liftEitherStateAt :: Token -> Either String ParserState -> Parser ()
liftEitherStateAt tok (Left err)   = semanticErrorAt tok err
liftEitherStateAt _   (Right newS) = modifyState (const newS)

declareSymbol :: Token -> Token -> CorbieType -> Bool -> Parser ()
declareSymbol nameTok valTok typ isConst = do
  st <- getState
  liftEitherStateAt nameTok (insertScopedSymbol nameTok valTok typ isConst st)

declareParam :: Token -> Token -> Parser ()
declareParam paramTok defTok = declareSymbol paramTok defTok TDynamic False

declareModel :: Token -> Token -> Parser ()
declareModel nameTok modelTok =
  declareSymbol nameTok modelTok (TModel (rawTokName nameTok)) True

declareEnum :: Token -> Token -> [Token] -> Parser ()
declareEnum nameTok enumTok members = do
  let enumT = TEnum (rawTokName nameTok)
  declareSymbol nameTok enumTok enumT True
  mapM_ (\m -> declareSymbol m enumTok enumT True) members

declareFunc :: Token -> Token -> [Token] -> Parser String
declareFunc nameTok defTok params = do
  let fnName = rawTokName nameTok
      arity  = (length params, Just (length params))
  st <- getState
  let scope    = currentScopeName st
      scopedFn = scopedName scope fnName
  case insertScopedSymbol nameTok defTok TDynamic True st of
    Left err -> semanticErrorAt nameTok err
    Right st' -> do
      let newSigs = upsertAssoc scopedFn (arity, TDynamic) (funcSigs st')
      modifyState (const (st' { funcSigs = newSigs }))
      return scopedFn

finalizeFuncReturn :: String -> Int -> Parser ()
finalizeFuncReturn scopedFn paramCount = do
  st <- getState
  let inferredRet = case funcReturn st of
        Just (Just t) -> t
        _             -> TVoid
      arity   = (paramCount, Just paramCount)
      newSigs = upsertAssoc scopedFn (arity, inferredRet) (funcSigs st)
  modifyState (\s -> s { funcSigs = newSigs })

declareConst :: Token -> Expr -> Maybe Token -> Parser ()
declareConst nameTok valExpr mValTok = do
  (typ, resolvedTok) <- checkConstExpr valExpr mValTok nameTok
  declareSymbol nameTok resolvedTok typ True

checkConstExpr :: Expr -> Maybe Token -> Token -> Parser (CorbieType, Token)
checkConstExpr (LitExpr (IntLit n)) mTok fallback =
  return (TInt, maybe (Token (tokPos fallback) (IntLiteral n)) id mTok)
checkConstExpr (LitExpr (FloatLit n)) mTok fallback =
  return (TFloat, maybe (Token (tokPos fallback) (FloatLiteral n)) id mTok)
checkConstExpr (LitExpr (StringLit s)) mTok fallback =
  return (TString, maybe (Token (tokPos fallback) (StringLiteral s)) id mTok)
checkConstExpr (LitExpr (BoolLit b)) mTok fallback =
  return (TBool, maybe (Token (tokPos fallback) (BoolLiteral b)) id mTok)
checkConstExpr (VarExpr (SimpleVar refTok)) mTok fallback = do
  let errTok = maybe fallback id mTok
      refName = rawTokName refTok
  st <- getState
  case symtable_lookup_scoped refName st of
    Nothing -> semanticErrorAt errTok ("undeclared constant '" ++ refName ++ "'")
    Just (key, (_, existingValTok, isConst)) ->
      if not isConst
        then semanticErrorAt errTok ("constant initializer '" ++ refName ++ "' is not a constant")
        else case existingValTok of
          Token _ Def   -> semanticErrorAt errTok ("constant initializer '" ++ refName ++ "' is a function, not a constant value")
          Token _ Model -> semanticErrorAt errTok ("constant initializer '" ++ refName ++ "' is a model, not a constant value")
          _             -> return (lookupTypeOrDyn key st, existingValTok)
checkConstExpr _ _ fallback = semanticErrorAt fallback "constant must be initialized with a literal or another constant"

lookupTypeOrDyn :: String -> ParserState -> CorbieType
lookupTypeOrDyn key st = case lookup key (varTypes st) of
  Just t  -> t
  Nothing -> TDynamic

lookupFuncSig :: String -> ParserState -> Maybe (FuncArity, CorbieType)
lookupFuncSig fnName st = go (scopeStack st)
  where
    go [] = lookup fnName (funcSigs st)
    go (scope : outer) =
      let key = scopedName scope fnName
      in case lookup key (funcSigs st) of
           Just sig -> Just sig
           Nothing  -> go outer

checkArity :: String -> FuncArity -> Int -> Parser ()
checkArity fnName (minArgs, mMaxArgs) argCount
  | argCount < minArgs =
      semanticError ("function '" ++ fnName ++ "' expects at least " ++ show minArgs ++ " argument(s), got " ++ show argCount)
  | otherwise = case mMaxArgs of
      Just maxArgs | argCount > maxArgs ->
        semanticError ("function '" ++ fnName ++ "' expects at most " ++ show maxArgs ++ " argument(s), got " ++ show argCount)
      _ -> return ()

checkFuncCall :: String -> [Expr] -> Parser CorbieType
checkFuncCall fnName args = do
  st <- getState
  isUserFunc <- case symtable_lookup_scoped fnName st of
    Nothing                          -> return False
    Just (_, (_, Token _ Def, True)) -> return True
    Just _                           -> semanticError ("'" ++ fnName ++ "' is a variable, not a function")
  (arity, retType) <- case lookupFuncSig fnName st of
    Nothing -> semanticError ("undeclared function '" ++ fnName ++ "'")
    Just s  -> return s
  checkArity fnName arity (length args)
  argTypes <- mapM evalExpr args
  if isUserFunc
    then return retType
    else checkBuiltInArgs fnName args argTypes retType

checkBuiltInArgs :: String -> [Expr] -> [CorbieType] -> CorbieType -> Parser CorbieType
checkBuiltInArgs "len" _ [t] retT
  | isIterable t = return retT
  | otherwise    = semanticError ("'len' requires iterable argument, got " ++ show t)
checkBuiltInArgs "split" _ [sT, sepT] retT
  | (sT == TString || sT == TDynamic) && (sepT == TString || sepT == TDynamic) = return retT
  | otherwise = semanticError ("'split' requires (string, string), got (" ++ show sT ++ ", " ++ show sepT ++ ")")
checkBuiltInArgs "input" _ [pT] retT
  | pT == TString || pT == TDynamic = return retT
  | otherwise = semanticError ("'input' prompt must be string, got " ++ show pT)
checkBuiltInArgs fn args argTypes _
  | fn `elem` ["zeros", "ones"] = do
      mapM_ checkDimType argTypes
      mDims <- mapM extractPosLitInt args
      case sequence mDims of
        Just dims -> return (TList (ShapeKnown dims))
        Nothing   -> return (TList ShapeUnknown)
  | fn == "reshape" = checkReshape args argTypes
  | fn == "dot"     = checkDot args argTypes
  | fn `elem` ["to_int", "int", "to_float", "float"] =
      case argTypes of
        [t] | isCastableToNum t -> return (if fn `elem` ["to_int", "int"] then TInt else TFloat)
        [t] -> semanticError ("cannot convert " ++ show t ++ " to number in '" ++ fn ++ "'")
        _   -> return TDynamic
checkBuiltInArgs _ _ _ retT = return retT

checkDimType :: CorbieType -> Parser ()
checkDimType t
  | isIntCompatible t = return ()
  | otherwise         = semanticError ("matrix dimension must be int, got " ++ show t)

extractPosLitInt :: Expr -> Parser (Maybe Int)
extractPosLitInt (LitExpr (IntLit n))
  | n > 0     = return (Just n)
  | otherwise = semanticError ("matrix dimension must be positive, got " ++ show n)
extractPosLitInt (UnaryExpr OpNeg (LitExpr (IntLit n)))
  | n >= 0    = semanticError ("matrix dimension must be positive, got " ++ show (-n))
  | otherwise = return (Just (-n))
extractPosLitInt _ = return Nothing

checkReshape :: [Expr] -> [CorbieType] -> Parser CorbieType
checkReshape [_, shapeExpr] [mType, shapeType] = do
  case mType of
    TList ShapeIrregular -> semanticError "cannot reshape irregular matrix"
    TList _              -> return ()
    TDynamic             -> return ()
    _                    -> semanticError ("'reshape' first argument must be list/matrix, got " ++ show mType)
  case shapeType of
    TList ShapeIrregular -> semanticError "'reshape' shape argument must be a 1D int list"
    TList _              -> return ()
    TDynamic             -> return ()
    _                    -> semanticError ("'reshape' shape argument must be list, got " ++ show shapeType)
  case shapeExpr of
    ListExpr elems -> do
      elemTypes <- mapM evalExpr elems
      mapM_ checkDimType elemTypes
      mNewDims <- mapM extractPosLitInt elems
      case sequence mNewDims of
        Nothing -> return (TList ShapeUnknown)
        Just newDims ->
          case mType of
            TList (ShapeKnown oldDims) ->
              if product oldDims == product newDims
                then return (TList (ShapeKnown newDims))
                else semanticError ("cannot reshape matrix of size " ++ show (product oldDims) ++ " into shape " ++ show newDims)
            TList (ShapeNonNumeric oldDims) ->
              if product oldDims == product newDims
                then return (TList (ShapeNonNumeric newDims))
                else semanticError ("cannot reshape matrix of size " ++ show (product oldDims) ++ " into shape " ++ show newDims)
            _ -> return (TList (ShapeKnown newDims))
    _ -> return (TList ShapeUnknown)
checkReshape _ _ = return (TList ShapeUnknown)

checkDot :: [Expr] -> [CorbieType] -> Parser CorbieType
checkDot [aExpr, bExpr] [lt, rt] = do
  checkNumericMatrixExpr aExpr
  checkNumericMatrixExpr bExpr
  evalMatMul "dot" lt rt
checkDot _ _ = return TDynamic

isCastableToNum :: CorbieType -> Bool
isCastableToNum TInt     = True
isCastableToNum TFloat   = True
isCastableToNum TBool    = True
isCastableToNum TString  = True
isCastableToNum TDynamic = True
isCastableToNum _        = False

checkVarDeclared :: Token -> Parser (String, CorbieType)
checkVarDeclared nameTok = do
  st <- getState
  let name = rawTokName nameTok
  case symtable_lookup_scoped name st of
    Nothing                          -> semanticErrorAt nameTok ("undeclared variable '" ++ name ++ "'")
    Just (_, (_, Token _ Def, True)) -> semanticErrorAt nameTok ("'" ++ name ++ "' is a function, not a variable")
    Just (key, _)                    -> return (key, lookupTypeOrDyn key st)

checkVarChain :: Var -> Parser (String, CorbieType)
checkVarChain (SimpleVar nameTok) = checkVarDeclared nameTok
checkVarChain (IndexVar inner slices) = do
  (key, innerType) <- checkVarChain inner
  if not (isIndexable innerType)
    then semanticError ("type " ++ show innerType ++ " is not indexable")
    else do
      case innerType of
        TString ->
          if length slices > 1
            then semanticError "too many indices for string"
            else return ()
        TDict ->
          if length slices > 1
            then semanticError "too many indices for dict"
            else return ()
        TList (ShapeKnown dims) ->
          if length slices > length dims
            then semanticError ("too many indices for list/matrix: expected at most " ++ show (length dims) ++ ", got " ++ show (length slices))
            else return ()
        TList (ShapeNonNumeric dims) ->
          if length slices > length dims
            then semanticError ("too many indices for list/matrix: expected at most " ++ show (length dims) ++ ", got " ++ show (length slices))
            else return ()
        _ -> return ()
      mapM_ (checkSlice innerType) slices
      let resType = indexResultType innerType slices
      return (key, resType)

indexResultType :: CorbieType -> [Slice] -> CorbieType
indexResultType TString _ = TString
indexResultType (TList (ShapeKnown dims)) slices
  | any isRangeSlice slices = TList ShapeUnknown
  | otherwise =
      let remDims = drop (length slices) dims
      in if null remDims then TDynamic else TList (ShapeKnown remDims)
indexResultType (TList (ShapeNonNumeric dims)) slices
  | any isRangeSlice slices = TList ShapeUnknown
  | otherwise =
      let remDims = drop (length slices) dims
      in if null remDims then TDynamic else TList (ShapeNonNumeric remDims)
indexResultType _ _ = TDynamic

isRangeSlice :: Slice -> Bool
isRangeSlice (SliceFromTo _ _) = True
isRangeSlice (SliceSingle _)   = False

isIndexable :: CorbieType -> Bool
isIndexable (TList _) = True
isIndexable TString   = True
isIndexable TDict     = True
isIndexable TDynamic  = True
isIndexable _         = False

checkSlice :: CorbieType -> Slice -> Parser ()
checkSlice containerType (SliceSingle e) = do
  t <- evalExpr e
  case containerType of
    TDict -> if t == TString || t == TDynamic
               then return ()
               else semanticError ("dictionary key must be string, got " ++ show t)
    TDynamic -> if t == TString || isIntCompatible t
                  then return ()
                  else semanticError ("index on dynamic value must be string or int, got " ++ show t)
    _     -> if isIntCompatible t
               then return ()
               else semanticError ("index must be int, got " ++ show t)
checkSlice containerType (SliceFromTo mStart mEnd) = do
  case containerType of
    TDict -> semanticError "slicing with ':' is not supported on dict"
    _     -> do
      maybe (return ()) checkIntBound mStart
      maybe (return ()) checkIntBound mEnd
  where
    checkIntBound e = do
      t <- evalExpr e
      if isIntCompatible t
        then return ()
        else semanticError ("slice bound must be int, got " ++ show t)

isIntCompatible :: CorbieType -> Bool
isIntCompatible TInt     = True
isIntCompatible TDynamic = True
isIntCompatible _        = False

isNumeric :: CorbieType -> Bool
isNumeric TInt     = True
isNumeric TFloat   = True
isNumeric TDynamic = True
isNumeric _        = False

isListType :: CorbieType -> Bool
isListType (TList _) = True
isListType _         = False

isIterable :: CorbieType -> Bool
isIterable (TList _) = True
isIterable TString   = True
isIterable TDict     = True
isIterable TDynamic  = True
isIterable _         = False

checkBoolCondition :: String -> CorbieType -> Parser ()
checkBoolCondition _ TBool    = return ()
checkBoolCondition _ TDynamic = return ()
checkBoolCondition ctx t      = semanticError ("condition in '" ++ ctx ++ "' must be boolean, got " ++ show t)

unifyReturnTypes :: CorbieType -> CorbieType -> Parser CorbieType
unifyReturnTypes t1 t2
  | t1 == t2                       = return t1
  | t1 == TDynamic || t2 == TDynamic = return TDynamic
  | isNumeric t1 && isNumeric t2   = return (promoteNumericType t1 t2)
  | isListType t1 && isListType t2 = return (TList ShapeUnknown)
  | otherwise =
      semanticError ("inconsistent return types in function: " ++ show t1 ++ " and " ++ show t2)

checkReturnStmt :: Token -> Maybe Expr -> Parser ()
checkReturnStmt retTok mExpr = do
  st <- getState
  case funcReturn st of
    Nothing -> semanticErrorAt retTok "'return' statement not allowed outside of a function"
    Just mPrevType -> case mExpr of
      Nothing -> return ()
      Just e  -> do
        retT <- evalExpr e
        if retT == TVoid
          then semanticErrorAt retTok "cannot return a void expression"
          else do
            unified <- case mPrevType of
              Nothing    -> return retT
              Just prevT -> unifyReturnTypes prevT retT
            modifyState (\s -> s { funcReturn = Just (Just unified) })

varHasRangeSlice :: Var -> Bool
varHasRangeSlice (SimpleVar _)           = False
varHasRangeSlice (IndexVar inner slices) = any isRangeSlice slices || varHasRangeSlice inner

checkAssign :: Token -> Var -> AssignOp -> Expr -> Parser ()
checkAssign baseTok var op rhsExpr = do
  if op == OpDivAssign
    then checkZeroDivisor OpDiv rhsExpr
    else return ()
  rhsType <- evalExpr rhsExpr
  if rhsType == TVoid
    then semanticErrorAt baseTok "cannot assign void expression"
    else return ()
  let baseName = rawTokName baseTok
      valTok = case op of
        OpAssign -> case rhsExpr of
          LitExpr (IntLit n)    -> Token (tokPos baseTok) (IntLiteral n)
          LitExpr (FloatLit n)  -> Token (tokPos baseTok) (FloatLiteral n)
          LitExpr (StringLit s) -> Token (tokPos baseTok) (StringLiteral s)
          LitExpr (BoolLit b)   -> Token (tokPos baseTok) (BoolLiteral b)
          _                     -> Token (tokPos baseTok) Assign
        OpPlusAssign  -> Token (tokPos baseTok) PlusAssign
        OpMinusAssign -> Token (tokPos baseTok) MinusAssign
        OpMultAssign  -> Token (tokPos baseTok) MultAssign
        OpDivAssign   -> Token (tokPos baseTok) DivAssign
  st <- getState
  case var of
    IndexVar _ _ -> do
      if varHasRangeSlice var
        then semanticErrorAt baseTok "slice assignment with ':' is not supported"
        else do
          (key, _) <- checkVarChain var
          let baseT = lookupTypeOrDyn key st
          if isConstKey key st
            then semanticErrorAt baseTok ("cannot mutate constant '" ++ baseName ++ "'")
            else if baseT == TString
              then semanticErrorAt baseTok ("strings are immutable and cannot be assigned by index ('" ++ baseName ++ "')")
              else case op of
                OpAssign -> return ()
                _        -> checkCompoundCompat op TDynamic rhsType
    SimpleVar _ ->
      case symtable_lookup_scoped baseName st of
        Just (key, (_, existingValTok, isConst)) ->
          if isConst
            then case existingValTok of
              Token _ Def   -> semanticErrorAt baseTok ("cannot assign to function '" ++ baseName ++ "'")
              Token _ Model -> semanticErrorAt baseTok ("cannot assign to model '" ++ baseName ++ "'")
              _             -> semanticErrorAt baseTok ("cannot assign to constant '" ++ baseName ++ "'")
            else do
              let curType = lookupTypeOrDyn key st
                  newType = case op of
                    OpAssign -> rhsType
                    _        -> combineCompoundType op curType rhsType
              case op of
                OpAssign -> return ()
                _        -> checkCompoundCompat op curType rhsType
              stNow <- getState
              liftEitherStateAt baseTok (updateScopedSymbol key baseTok valTok newType stNow)
        Nothing ->
          case op of
            OpAssign -> do
              stNow <- getState
              liftEitherStateAt baseTok (insertScopedSymbol baseTok valTok rhsType False stNow)
            _ -> semanticErrorAt baseTok ("undeclared variable '" ++ baseName ++ "' in compound assignment")

checkCompoundCompat :: AssignOp -> CorbieType -> CorbieType -> Parser ()
checkCompoundCompat OpPlusAssign lt rt  = evalBinaryType OpAdd lt rt >> return ()
checkCompoundCompat OpMinusAssign lt rt = evalBinaryType OpSub lt rt >> return ()
checkCompoundCompat OpMultAssign lt rt  = evalBinaryType OpMul lt rt >> return ()
checkCompoundCompat OpDivAssign lt rt   = evalBinaryType OpDiv lt rt >> return ()
checkCompoundCompat OpAssign _ _        = return ()

combineCompoundType :: AssignOp -> CorbieType -> CorbieType -> CorbieType
combineCompoundType OpPlusAssign TString TString     = TString
combineCompoundType OpPlusAssign (TList _) (TList _) = TList ShapeUnknown
combineCompoundType OpDivAssign TInt TInt            = TInt
combineCompoundType _ lt rt
  | isNumeric lt && isNumeric rt = promoteNumericType lt rt
  | otherwise                    = TDynamic

isNegIntLiteral :: Expr -> Bool
isNegIntLiteral (UnaryExpr OpNeg (LitExpr (IntLit n))) = n > 0
isNegIntLiteral _                                      = False

evalExpr :: Expr -> Parser CorbieType
evalExpr (LitExpr (IntLit _))    = return TInt
evalExpr (LitExpr (FloatLit _))  = return TFloat
evalExpr (LitExpr (StringLit _)) = return TString
evalExpr (LitExpr (BoolLit _))   = return TBool
evalExpr (VarExpr var)           = fmap snd (checkVarChain var)
evalExpr (FuncCallExpr (CallFunc name args)) = do
  retT <- checkFuncCall name args
  if retT == TVoid
    then semanticError ("function '" ++ name ++ "' does not return a value and cannot be used in an expression")
    else return retT
evalExpr (ListExpr elems)        = inferListType elems
evalExpr (DictExpr pairs)        = mapM_ (evalExpr . snd) pairs >> return TDict
evalExpr (ListCompExpr valExpr varTok srcExpr mCond) = do
  srcType <- evalExpr srcExpr
  if not (isIterable srcType)
    then semanticErrorAt varTok ("list comprehension source must be iterable, got " ++ show srcType)
    else do
      modifyState (enterAnonScope "lc")
      let inTok = Token (tokPos varTok) In
      declareSymbol varTok inTok TDynamic False
      _ <- evalExpr valExpr
      case mCond of
        Nothing   -> return ()
        Just cond -> evalExpr cond >>= checkBoolCondition "list comprehension"
      modifyState exitScope
      return (TList ShapeUnknown)
evalExpr (UnaryExpr OpNot e) = do
  t <- evalExpr e
  if t == TBool || t == TDynamic
    then return TBool
    else semanticError ("'not' requires boolean operand, got " ++ show t)
evalExpr (UnaryExpr _ e) = do
  t <- evalExpr e
  if isNumeric t
    then return t
    else semanticError ("unary +/- requires numeric operand, got " ++ show t)
evalExpr (BinaryExpr OpMatMul left right) = do
  checkNumericMatrixExpr left
  checkNumericMatrixExpr right
  lt <- evalExpr left
  rt <- evalExpr right
  evalMatMul "@" lt rt
evalExpr (BinaryExpr OpMatAdd left right) = do
  checkNumericMatrixExpr left
  checkNumericMatrixExpr right
  lt <- evalExpr left
  rt <- evalExpr right
  evalMatAdd lt rt
evalExpr (BinaryExpr OpPow left right) = do
  lt <- evalExpr left
  rt <- evalExpr right
  baseT <- evalBinaryType OpPow lt rt
  if baseT == TInt && isNegIntLiteral right
    then return TFloat
    else return baseT
evalExpr (BinaryExpr op left right) = do
  checkZeroDivisor op right
  lt <- evalExpr left
  rt <- evalExpr right
  evalBinaryType op lt rt

inferListType :: [Expr] -> Parser CorbieType
inferListType [] = return (TList (ShapeKnown [0]))
inferListType elems = do
  elemTypes <- mapM evalExpr elems
  if any (== TList ShapeIrregular) elemTypes
    then return (TList ShapeIrregular)
    else case mapM extractRectShape elemTypes of
      Just ((firstNonNum, firstD) : rest) ->
        if all ((== firstD) . snd) rest
          then let nonNum = firstNonNum || any fst rest
                   ctor = if nonNum then ShapeNonNumeric else ShapeKnown
               in return (TList (ctor (length elems : firstD)))
          else return (TList ShapeIrregular)
      Just [] -> return (TList (ShapeKnown [0]))
      Nothing ->
        if any isListType elemTypes
          then if all isListOrDyn elemTypes
                 then return (TList ShapeUnknown)
                 else return (TList ShapeIrregular)
          else if any isScalarNonNumeric elemTypes
            then return (TList (ShapeNonNumeric [length elems]))
            else if any (== TDynamic) elemTypes
              then return (TList ShapeUnknown)
              else return (TList (ShapeKnown [length elems]))
  where
    extractRectShape (TList (ShapeKnown d))      = Just (False, d)
    extractRectShape (TList (ShapeNonNumeric d)) = Just (True, d)
    extractRectShape _                           = Nothing
    isScalarNonNumeric TInt     = False
    isScalarNonNumeric TFloat   = False
    isScalarNonNumeric TDynamic = False
    isScalarNonNumeric _        = True
    isListOrDyn (TList _) = True
    isListOrDyn TDynamic  = True
    isListOrDyn _         = False

checkNumericMatrixExpr :: Expr -> Parser ()
checkNumericMatrixExpr (ListExpr elems) = mapM_ checkElem elems
  where
    checkElem (ListExpr inner) = mapM_ checkElem inner
    checkElem e = do
      t <- evalExpr e
      if isNumeric t || isListType t
        then return ()
        else semanticError ("matrix elements must be numeric, got " ++ show t)
checkNumericMatrixExpr _ = return ()

evalMatMul :: String -> CorbieType -> CorbieType -> Parser CorbieType
evalMatMul opName (TList ShapeIrregular) _ =
  semanticError ("operator '" ++ opName ++ "' cannot be applied to irregular matrix")
evalMatMul opName _ (TList ShapeIrregular) =
  semanticError ("operator '" ++ opName ++ "' cannot be applied to irregular matrix")
evalMatMul opName (TList (ShapeNonNumeric _)) _ =
  semanticError ("matrix elements must be numeric for '" ++ opName ++ "'")
evalMatMul opName _ (TList (ShapeNonNumeric _)) =
  semanticError ("matrix elements must be numeric for '" ++ opName ++ "'")
evalMatMul opName (TList (ShapeKnown s1)) (TList (ShapeKnown s2))
  | null s1 || null s2 || any (== 0) s1 || any (== 0) s2 =
      semanticError ("cannot multiply empty matrix in '" ++ opName ++ "'")
  | otherwise = case (s1, s2) of
      ([m, n], [p, q]) ->
        if n == p then return (TList (ShapeKnown [m, q]))
        else semanticError ("matrix dimension mismatch in '" ++ opName ++ "': cannot multiply (" ++ show m ++ "x" ++ show n ++ ") by (" ++ show p ++ "x" ++ show q ++ ")")
      ([m, n], [p]) ->
        if n == p then return (TList (ShapeKnown [m]))
        else semanticError ("matrix dimension mismatch in '" ++ opName ++ "': cannot multiply (" ++ show m ++ "x" ++ show n ++ ") by vector of length " ++ show p)
      ([n], [p, q]) ->
        if n == p then return (TList (ShapeKnown [q]))
        else semanticError ("matrix dimension mismatch in '" ++ opName ++ "': cannot multiply vector of length " ++ show n ++ " by (" ++ show p ++ "x" ++ show q ++ ")")
      ([n], [p]) ->
        if n == p then return TDynamic
        else semanticError ("vector dimension mismatch in '" ++ opName ++ "': lengths " ++ show n ++ " and " ++ show p ++ " do not match")
      _ ->
        let innerLeft  = last s1
            innerRight = if length s2 >= 2 then s2 !! (length s2 - 2) else head s2
        in if innerLeft == innerRight
             then return (TList ShapeUnknown)
             else semanticError ("tensor dimension mismatch in '" ++ opName ++ "': " ++ show s1 ++ " vs " ++ show s2)
evalMatMul _ (TList _) (TList _) = return (TList ShapeUnknown)
evalMatMul _ (TList _) TDynamic  = return (TList ShapeUnknown)
evalMatMul _ TDynamic (TList _)  = return (TList ShapeUnknown)
evalMatMul _ TDynamic TDynamic   = return (TList ShapeUnknown)
evalMatMul opName lt rt =
  semanticError ("operator '" ++ opName ++ "' requires matrix/list operands, got " ++ show lt ++ " and " ++ show rt)

checkZeroDivisor :: BinOp -> Expr -> Parser ()
checkZeroDivisor op exprNode
  | op `elem` [OpDiv, OpMod] = do
      isZ <- isZeroExpr exprNode
      if isZ
        then semanticError (if op == OpDiv then "division by zero" else "modulo by zero")
        else return ()
  | otherwise = return ()

isZeroExpr :: Expr -> Parser Bool
isZeroExpr (LitExpr (IntLit 0))     = return True
isZeroExpr (LitExpr (FloatLit 0.0)) = return True
isZeroExpr (UnaryExpr OpNeg e)      = isZeroExpr e
isZeroExpr (UnaryExpr OpPos e)      = isZeroExpr e
isZeroExpr (VarExpr (SimpleVar nameTok)) = do
  st <- getState
  case symtable_lookup_scoped (rawTokName nameTok) st of
    Just (key, _) -> return (isConstZeroKey key st)
    Nothing       -> return False
isZeroExpr _ = return False

evalMatAdd :: CorbieType -> CorbieType -> Parser CorbieType
evalMatAdd (TList ShapeIrregular) _ =
  semanticError "operator '++' cannot be applied to irregular matrix"
evalMatAdd _ (TList ShapeIrregular) =
  semanticError "operator '++' cannot be applied to irregular matrix"
evalMatAdd (TList (ShapeNonNumeric _)) _ =
  semanticError "matrix elements must be numeric for '++'"
evalMatAdd _ (TList (ShapeNonNumeric _)) =
  semanticError "matrix elements must be numeric for '++'"
evalMatAdd (TList (ShapeKnown s1)) (TList (ShapeKnown s2))
  | s1 == s2  = return (TList (ShapeKnown s1))
  | otherwise = semanticError ("matrix dimension mismatch in '++': " ++ show s1 ++ " vs " ++ show s2)
evalMatAdd (TList _) (TList _) = return (TList ShapeUnknown)
evalMatAdd (TList _) TDynamic  = return (TList ShapeUnknown)
evalMatAdd TDynamic (TList _)  = return (TList ShapeUnknown)
evalMatAdd TDynamic TDynamic   = return (TList ShapeUnknown)
evalMatAdd lt rt =
  semanticError ("operator '++' requires matrix/list operands, got " ++ show lt ++ " and " ++ show rt)

evalBinaryType :: BinOp -> CorbieType -> CorbieType -> Parser CorbieType
evalBinaryType OpOr lt rt  = checkLogical "or" lt rt
evalBinaryType OpAnd lt rt = checkLogical "and" lt rt
evalBinaryType OpIn lt rt
  | rt == TString =
      if lt == TString || lt == TDynamic then return TBool
      else semanticError ("left operand of 'in' on string must be string, got " ++ show lt)
  | rt == TDict =
      if lt == TString || lt == TDynamic then return TBool
      else semanticError ("left operand of 'in' on dict must be string key, got " ++ show lt)
  | isIterable rt = return TBool
  | otherwise     = semanticError ("right operand of 'in' must be iterable, got " ++ show rt)
evalBinaryType op lt rt
  | op `elem` [OpEqual, OpNotEqual] = checkEqCompat lt rt
  | op `elem` [OpLess, OpLessEqual, OpGreater, OpGreaterEqual] = checkOrdCompat lt rt
evalBinaryType OpAdd lt rt
  | lt == TDynamic || rt == TDynamic =
      if isListType lt || isListType rt then return (TList ShapeUnknown) else return TDynamic
  | isNumeric lt && isNumeric rt     = return (promoteNumericType lt rt)
  | lt == TString && rt == TString   = return TString
  | isListType lt && isListType rt   = return (TList ShapeUnknown)
  | otherwise = semanticError ("incompatible types for '+': " ++ show lt ++ " and " ++ show rt)
evalBinaryType OpMatAdd lt rt = evalMatAdd lt rt
evalBinaryType OpCat lt rt
  | lt == TDynamic || rt == TDynamic = return TDynamic
  | lt == TString && rt == TString   = return TString
  | isListType lt && isListType rt   = return (TList ShapeUnknown)
  | otherwise = semanticError ("incompatible types for 'cat': " ++ show lt ++ " and " ++ show rt)
evalBinaryType OpMatMul lt rt = evalMatMul "@" lt rt
evalBinaryType op lt rt
  | op `elem` [OpSub, OpMul, OpDiv, OpMod, OpPow] =
      if isNumeric lt && isNumeric rt
        then return (promoteNumericType lt rt)
        else semanticError ("arithmetic operator requires numeric operands, got " ++ show lt ++ " and " ++ show rt)
evalBinaryType _ _ _ = return TDynamic

checkLogical :: String -> CorbieType -> CorbieType -> Parser CorbieType
checkLogical opName lt rt
  | (lt == TBool || lt == TDynamic) && (rt == TBool || rt == TDynamic) = return TBool
  | otherwise = semanticError ("logical '" ++ opName ++ "' requires boolean operands, got " ++ show lt ++ " and " ++ show rt)

checkEqCompat :: CorbieType -> CorbieType -> Parser CorbieType
checkEqCompat lt rt
  | lt == TDynamic || rt == TDynamic = return TBool
  | isNumeric lt && isNumeric rt     = return TBool
  | isListType lt && isListType rt   = return TBool
  | lt == rt                         = return TBool
  | otherwise = semanticError ("cannot compare incompatible types " ++ show lt ++ " and " ++ show rt)

checkOrdCompat :: CorbieType -> CorbieType -> Parser CorbieType
checkOrdCompat lt rt
  | lt == TDynamic || rt == TDynamic = return TBool
  | isNumeric lt && isNumeric rt     = return TBool
  | lt == TString && rt == TString   = return TBool
  | isListType lt && isListType rt   = return TBool
  | otherwise = semanticError ("cannot order incompatible types " ++ show lt ++ " and " ++ show rt)
