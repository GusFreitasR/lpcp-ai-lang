module Parser.Evaluator
  ( executeProgram
  , evalExprPure
  , renderEvaluatorValue
  ) where

import Control.Monad (zipWithM)
import Data.Fixed (mod')
import Data.IORef
import Data.List (intercalate, isInfixOf, isPrefixOf)
import System.IO (hFlush, isEOF, stdout)
import Text.Read (readMaybe)
import Parser.Types
import Parser.Tokens (formatFloat, tokenName)
import Parser.Semantic (coerceIntToFloat)

-- | Monada simples de avaliacao com erros de execucao tratados sem excecoes IO.
newtype Eval a = Eval { runEval :: IO (Either String a) }

instance Functor Eval where
  fmap f (Eval act) = Eval (fmap (fmap f) act)

instance Applicative Eval where
  pure x = Eval (return (Right x))
  Eval mf <*> Eval mx = Eval $ do
    ef <- mf
    case ef of
      Left err -> return (Left err)
      Right f  -> fmap (fmap f) mx

instance Monad Eval where
  return = pure
  Eval mx >>= f = Eval $ do
    ex <- mx
    case ex of
      Left err -> return (Left err)
      Right x  -> runEval (f x)

liftIO :: IO a -> Eval a
liftIO act = Eval (fmap Right act)

evalError :: String -> Eval a
evalError msg = Eval (return (Left msg))

-- | Valores em tempo de execucao: listas e dicionarios usam IORef para
--   suportar passagem por referencia e mutacao indexada (ex.: problem_5.pe).
data RtVal
  = RtInt Int
  | RtFloat Double
  | RtBool Bool
  | RtString String
  | RtList (IORef [RtVal])
  | RtDict (IORef [(String, RtVal)])
  | RtVoid

data Binding
  = VarBind RtVal Bool
  | FuncBind [String] [Stmt] [ScopeFrame]

type ScopeFrame = IORef [(String, Binding)]

data Flow = Next | Returned RtVal

rtTypeName :: RtVal -> String
rtTypeName (RtInt _)    = "int"
rtTypeName (RtFloat _)  = "float"
rtTypeName (RtBool _)   = "bool"
rtTypeName (RtString _) = "string"
rtTypeName (RtList _)   = "list"
rtTypeName (RtDict _)   = "dict"
rtTypeName RtVoid       = "void"

-- | Coercao numerica centralizada usando fromIntegral (via coerceIntToFloat).
coerceToFloat :: RtVal -> Eval Double
coerceToFloat (RtInt n)   = return (coerceIntToFloat n)
coerceToFloat (RtFloat d) = return d
coerceToFloat v           = evalError ("expected numeric value, got " ++ rtTypeName v)

checkIntRange :: String -> Integer -> Eval Int
checkIntRange ctx n
  | n < toInteger (minBound :: Int) || n > toInteger (maxBound :: Int) =
      evalError ("numeric limit exceeded in " ++ ctx ++ ": integer value out of 64-bit signed range")
  | otherwise = return (fromInteger n)

checkFloatFinite :: String -> Double -> Eval Double
checkFloatFinite ctx d
  | isInfinite d = evalError ("numeric limit exceeded in " ++ ctx ++ ": floating-point value out of range")
  | isNaN d      = evalError ("invalid floating-point result (NaN) in " ++ ctx)
  | otherwise    = return d

freezeVal :: RtVal -> Eval EvaluatorType
freezeVal (RtInt n)    = return (EvInt n)
freezeVal (RtFloat d)  = return (EvFloat d)
freezeVal (RtBool b)   = return (EvBool b)
freezeVal (RtString s) = return (EvString s)
freezeVal RtVoid       = return EvVoid
freezeVal (RtList ref) = do
  elems <- liftIO (readIORef ref)
  EvList <$> mapM freezeVal elems
freezeVal (RtDict ref) = do
  pairs <- liftIO (readIORef ref)
  EvDict <$> mapM (\(k, v) -> (\fv -> (k, fv)) <$> freezeVal v) pairs

thawVal :: EvaluatorType -> Eval RtVal
thawVal (EvInt n)    = return (RtInt n)
thawVal (EvFloat d)  = return (RtFloat d)
thawVal (EvBool b)   = return (RtBool b)
thawVal (EvString s) = return (RtString s)
thawVal EvVoid       = return RtVoid
thawVal (EvList xs)  = do
  vals <- mapM thawVal xs
  RtList <$> liftIO (newIORef vals)
thawVal (EvDict ps)  = do
  pairs <- mapM (\(k, v) -> (\rv -> (k, rv)) <$> thawVal v) ps
  RtDict <$> liftIO (newIORef pairs)

renderEvaluatorValue :: EvaluatorType -> String
renderEvaluatorValue (EvInt n)    = show n
renderEvaluatorValue (EvFloat n)  = formatFloat n
renderEvaluatorValue (EvBool b)   = if b then "true" else "false"
renderEvaluatorValue (EvString s) = s
renderEvaluatorValue EvVoid       = "void"
renderEvaluatorValue (EvList values) =
  "[" ++ intercalate ", " (map renderEvaluatorValue values) ++ "]"
renderEvaluatorValue (EvDict pairs) =
  "{" ++ intercalate ", "
    [show key ++ ": " ++ renderEvaluatorValue value | (key, value) <- pairs]
    ++ "}"

-- | Ponto de entrada principal para execucao de um programa validado.
executeProgram :: Program -> IO (Either String ())
executeProgram (Program statements) = runEval $ do
  globalFrame <- liftIO (newIORef [])
  _ <- execStmts [globalFrame] statements
  return ()

-- | Helper puro/IO para avaliar uma expressao isolada dado um RuntimeEnv.
evalExprPure :: RuntimeEnv -> Expr -> IO (Either String EvaluatorType)
evalExprPure env exprNode = runEval $ do
  bindings <- mapM (\(k, v) -> (\rv -> (k, VarBind rv False)) <$> thawVal v) env
  frame <- liftIO (newIORef bindings)
  res <- evalExprVal [frame] exprNode
  freezeVal res

-- =========================================================================
-- Gerenciamento de escopos em tempo de execucao
-- =========================================================================

newFrame :: [ScopeFrame] -> Eval [ScopeFrame]
newFrame frames = do
  f <- liftIO (newIORef [])
  return (f : frames)

upsertBinding :: String -> Binding -> [(String, Binding)] -> [(String, Binding)]
upsertBinding k v [] = [(k, v)]
upsertBinding k v ((k', v') : rest)
  | k == k'   = (k, v) : rest
  | otherwise = (k', v') : upsertBinding k v rest

lookupBinding :: String -> [ScopeFrame] -> Eval (Maybe (ScopeFrame, Binding))
lookupBinding _ [] = return Nothing
lookupBinding name (frame : outer) = do
  entries <- liftIO (readIORef frame)
  case lookup name entries of
    Just b  -> return (Just (frame, b))
    Nothing -> lookupBinding name outer

defineInCurrentFrame :: String -> Binding -> [ScopeFrame] -> Eval ()
defineInCurrentFrame _ _ [] = evalError "internal error: empty runtime scope stack"
defineInCurrentFrame name binding (frame : _) =
  liftIO (modifyIORef' frame (upsertBinding name binding))

assignSimple :: String -> AssignOp -> RtVal -> [ScopeFrame] -> Eval ()
assignSimple name op rhs frames = do
  found <- lookupBinding name frames
  case found of
    Nothing ->
      case op of
        OpAssign -> defineInCurrentFrame name (VarBind rhs False) frames
        _        -> evalError ("undeclared variable '" ++ name ++ "' in compound assignment")
    Just (frame, binding) ->
      case binding of
        VarBind _ True -> evalError ("cannot assign to constant '" ++ name ++ "'")
        FuncBind _ _ _ -> evalError ("cannot assign to function '" ++ name ++ "'")
        VarBind oldVal False -> do
          newVal <- applyAssignOp op oldVal rhs
          liftIO (modifyIORef' frame (upsertBinding name (VarBind newVal False)))

rootVarName :: Var -> String
rootVarName (SimpleVar nameTok) = tokenName nameTok
rootVarName (IndexVar inner _)  = rootVarName inner

assignVar :: Var -> AssignOp -> RtVal -> [ScopeFrame] -> Eval ()
assignVar (SimpleVar nameTok) op rhs frames = assignSimple (tokenName nameTok) op rhs frames
assignVar var@(IndexVar inner slices) op rhs frames = do
  let rootName = rootVarName var
  rootFound <- lookupBinding rootName frames
  case rootFound of
    Just (_, VarBind _ True) -> evalError ("cannot mutate constant '" ++ rootName ++ "'")
    _ -> return ()
  baseVal <- evalVarVal frames inner
  assignSlices frames baseVal slices op rhs

assignSlices :: [ScopeFrame] -> RtVal -> [Slice] -> AssignOp -> RtVal -> Eval ()
assignSlices _ _ [] _ _ = evalError "empty index list in assignment"
assignSlices frames container [SliceSingle idxExpr] op rhs =
  case container of
    RtList ref -> do
      idxVal <- evalExprVal frames idxExpr
      idx <- expectInt "list index" idxVal
      xs <- liftIO (readIORef ref)
      realIdx <- normalizeIndex idx (length xs)
      let oldVal = xs !! realIdx
      newVal <- applyAssignOp op oldVal rhs
      let updated = take realIdx xs ++ [newVal] ++ drop (realIdx + 1) xs
      liftIO (writeIORef ref updated)
    RtDict ref -> do
      keyVal <- evalExprVal frames idxExpr
      k <- expectString "dict key" keyVal
      pairs <- liftIO (readIORef ref)
      newVal <- case op of
        OpAssign -> return rhs
        _ -> case lookup k pairs of
               Just oldVal -> applyAssignOp op oldVal rhs
               Nothing     -> evalError ("key " ++ show k ++ " not found in dict for compound assignment")
      let updated = upsertPair k newVal pairs
      liftIO (writeIORef ref updated)
    RtString _ -> evalError "strings are immutable and cannot be assigned by index"
    _ -> evalError ("cannot index value of type " ++ rtTypeName container)
assignSlices frames container (SliceSingle idxExpr : rest) op rhs = do
  nextContainer <- applySingleIndex frames container idxExpr
  assignSlices frames nextContainer rest op rhs
assignSlices _ _ (SliceFromTo _ _ : _) _ _ =
  evalError "slice assignment with ':' is not supported"

upsertPair :: Eq k => k -> v -> [(k, v)] -> [(k, v)]
upsertPair k v [] = [(k, v)]
upsertPair k v ((k', v') : rest)
  | k == k'   = (k, v) : rest
  | otherwise = (k', v') : upsertPair k v rest

applyAssignOp :: AssignOp -> RtVal -> RtVal -> Eval RtVal
applyAssignOp OpAssign _ rhs        = return rhs
applyAssignOp OpPlusAssign lhs rhs  = evalBinVal OpAdd lhs rhs
applyAssignOp OpMinusAssign lhs rhs = evalBinVal OpSub lhs rhs
applyAssignOp OpMultAssign lhs rhs  = evalBinVal OpMul lhs rhs
applyAssignOp OpDivAssign lhs rhs   = evalBinVal OpDiv lhs rhs

-- =========================================================================
-- Execucao de comandos (statements)
-- =========================================================================

execStmts :: [ScopeFrame] -> [Stmt] -> Eval Flow
execStmts _ [] = return Next
execStmts frames (s : rest) = do
  flow <- execStmt frames s
  case flow of
    Next       -> execStmts frames rest
    Returned v -> return (Returned v)

execStmt :: [ScopeFrame] -> Stmt -> Eval Flow
execStmt frames (FuncDefStmt name params body) = do
  defineInCurrentFrame name (FuncBind params body frames) frames
  return Next
execStmt frames (ModelDefStmt name body) = do
  defineInCurrentFrame name (VarBind (RtString name) True) frames
  modelFrames <- newFrame frames
  _ <- execStmts modelFrames body
  return Next
execStmt frames (EnumDefStmt name members) = do
  defineInCurrentFrame name (VarBind (RtString name) True) frames
  mapM_ (\(m, idx) -> defineInCurrentFrame m (VarBind (RtInt idx) True) frames)
        (zip members [0 ..])
  return Next
execStmt frames (ConstDeclStmt name exprNode) = do
  val <- evalExprVal frames exprNode
  defineInCurrentFrame name (VarBind val True) frames
  return Next
execStmt frames (AssignStmt (AssignNode var op exprNode)) = do
  val <- evalExprVal frames exprNode
  assignVar var op val frames
  return Next
execStmt frames (FuncCallStmt callNode) = do
  _ <- evalFuncCall frames callNode
  return Next
execStmt frames (PrintStmt exprNode) = do
  val <- evalExprVal frames exprNode
  frozen <- freezeVal val
  liftIO (putStrLn (renderEvaluatorValue frozen))
  return Next
execStmt frames (ReturnStmt mExpr) = do
  val <- case mExpr of
    Nothing -> return RtVoid
    Just e  -> evalExprVal frames e
  return (Returned val)
execStmt frames (IfStmt cond thenBody mElseBody) = do
  condVal <- evalExprVal frames cond
  b <- expectBool "if condition" condVal
  if b
    then do
      blockFrames <- newFrame frames
      execStmts blockFrames thenBody
    else case mElseBody of
      Nothing       -> return Next
      Just elseBody -> do
        blockFrames <- newFrame frames
        execStmts blockFrames elseBody
execStmt frames (WhileStmt cond body) = loop
  where
    loop = do
      condVal <- evalExprVal frames cond
      b <- expectBool "while condition" condVal
      if not b
        then return Next
        else do
          blockFrames <- newFrame frames
          flow <- execStmts blockFrames body
          case flow of
            Next       -> loop
            Returned v -> return (Returned v)
execStmt frames (ForStmt initAssign cond stepAssign body) = do
  forFrames <- newFrame frames
  _ <- execStmt forFrames (AssignStmt initAssign)
  loop forFrames
  where
    loop forFrames = do
      condVal <- evalExprVal forFrames cond
      b <- expectBool "for condition" condVal
      if not b
        then return Next
        else do
          flow <- execStmts forFrames body
          case flow of
            Returned v -> return (Returned v)
            Next -> do
              _ <- execStmt forFrames (AssignStmt stepAssign)
              loop forFrames
execStmt frames (ForInStmt varName srcExpr body) = do
  srcVal <- evalExprVal frames srcExpr
  items <- toIterableItems srcVal
  loop items
  where
    loop [] = return Next
    loop (item : rest) = do
      iterFrames <- newFrame frames
      defineInCurrentFrame varName (VarBind item False) iterFrames
      flow <- execStmts iterFrames body
      case flow of
        Returned v -> return (Returned v)
        Next       -> loop rest

toIterableItems :: RtVal -> Eval [RtVal]
toIterableItems (RtList ref) = liftIO (readIORef ref)
toIterableItems (RtString s) = return [RtString [c] | c <- s]
toIterableItems (RtDict ref) = do
  pairs <- liftIO (readIORef ref)
  return [RtString k | (k, _) <- pairs]
toIterableItems v = evalError ("value of type " ++ rtTypeName v ++ " is not iterable")

-- =========================================================================
-- Avaliacao de expressoes
-- =========================================================================

evalExprVal :: [ScopeFrame] -> Expr -> Eval RtVal
evalExprVal _ (LitExpr (IntLit n))    = return (RtInt n)
evalExprVal _ (LitExpr (FloatLit d))  = return (RtFloat d)
evalExprVal _ (LitExpr (BoolLit b))   = return (RtBool b)
evalExprVal _ (LitExpr (StringLit s)) = return (RtString s)
evalExprVal frames (VarExpr var)      = evalVarVal frames var
evalExprVal frames (FuncCallExpr fc)  = evalFuncCall frames fc
evalExprVal frames (ListExpr elems)   = do
  vals <- mapM (evalExprVal frames) elems
  RtList <$> liftIO (newIORef vals)
evalExprVal frames (DictExpr pairs)   = do
  vals <- mapM (\(k, e) -> (\v -> (k, v)) <$> evalExprVal frames e) pairs
  RtDict <$> liftIO (newIORef vals)
evalExprVal frames (ListCompExpr valExpr varTok srcExpr mCond) = do
  srcVal <- evalExprVal frames srcExpr
  items <- toIterableItems srcVal
  results <- evalCompItems items
  RtList <$> liftIO (newIORef results)
  where
    varName = tokenName varTok
    evalCompItems [] = return []
    evalCompItems (item : rest) = do
      lcFrames <- newFrame frames
      defineInCurrentFrame varName (VarBind item False) lcFrames
      include <- case mCond of
        Nothing   -> return True
        Just cond -> evalExprVal lcFrames cond >>= expectBool "list comprehension condition"
      if include
        then do
          v <- evalExprVal lcFrames valExpr
          vs <- evalCompItems rest
          return (v : vs)
        else evalCompItems rest
evalExprVal frames (UnaryExpr OpNot e) = do
  v <- evalExprVal frames e
  b <- expectBool "'not'" v
  return (RtBool (not b))
evalExprVal frames (UnaryExpr OpNeg e) = do
  v <- evalExprVal frames e
  case v of
    RtInt n   -> RtInt <$> checkIntRange "unary '-'" (-(toInteger n))
    RtFloat d -> RtFloat <$> checkFloatFinite "unary '-'" (-d)
    _         -> evalError ("unary '-' requires numeric operand, got " ++ rtTypeName v)
evalExprVal frames (UnaryExpr OpPos e) = do
  v <- evalExprVal frames e
  case v of
    RtInt n   -> return (RtInt n)
    RtFloat d -> return (RtFloat d)
    _         -> evalError ("unary '+' requires numeric operand, got " ++ rtTypeName v)
evalExprVal frames (BinaryExpr OpAnd leftExpr rightExpr) = do
  lv <- evalExprVal frames leftExpr
  lb <- expectBool "logical 'and'" lv
  if not lb
    then return (RtBool False)
    else do
      rv <- evalExprVal frames rightExpr
      rb <- expectBool "logical 'and'" rv
      return (RtBool rb)
evalExprVal frames (BinaryExpr OpOr leftExpr rightExpr) = do
  lv <- evalExprVal frames leftExpr
  lb <- expectBool "logical 'or'" lv
  if lb
    then return (RtBool True)
    else do
      rv <- evalExprVal frames rightExpr
      rb <- expectBool "logical 'or'" rv
      return (RtBool rb)
evalExprVal frames (BinaryExpr op leftExpr rightExpr) = do
  lv <- evalExprVal frames leftExpr
  rv <- evalExprVal frames rightExpr
  evalBinVal op lv rv

-- =========================================================================
-- Variaveis, indexacao e fatiamento
-- =========================================================================

evalVarVal :: [ScopeFrame] -> Var -> Eval RtVal
evalVarVal frames (SimpleVar nameTok) = do
  let name = tokenName nameTok
  found <- lookupBinding name frames
  case found of
    Just (_, VarBind val _) -> return val
    Just (_, FuncBind _ _ _) -> evalError ("'" ++ name ++ "' is a function, not a variable")
    Nothing -> evalError ("runtime variable '" ++ name ++ "' has no value")
evalVarVal frames (IndexVar inner slices) = do
  baseVal <- evalVarVal frames inner
  applySlices frames baseVal slices

applySlices :: [ScopeFrame] -> RtVal -> [Slice] -> Eval RtVal
applySlices _ val [] = return val
applySlices frames val (SliceSingle idxExpr : rest) = do
  nextVal <- applySingleIndex frames val idxExpr
  applySlices frames nextVal rest
applySlices frames val (SliceFromTo mStart mEnd : rest) = do
  sliced <- applyRangeSlice frames val mStart mEnd
  applySlices frames sliced rest

applySingleIndex :: [ScopeFrame] -> RtVal -> Expr -> Eval RtVal
applySingleIndex frames container idxExpr =
  case container of
    RtList ref -> do
      idxVal <- evalExprVal frames idxExpr
      idx <- expectInt "list index" idxVal
      xs <- liftIO (readIORef ref)
      realIdx <- normalizeIndex idx (length xs)
      return (xs !! realIdx)
    RtString s -> do
      idxVal <- evalExprVal frames idxExpr
      idx <- expectInt "string index" idxVal
      realIdx <- normalizeIndex idx (length s)
      return (RtString [s !! realIdx])
    RtDict ref -> do
      keyVal <- evalExprVal frames idxExpr
      k <- expectString "dict key" keyVal
      pairs <- liftIO (readIORef ref)
      case lookup k pairs of
        Just v  -> return v
        Nothing -> evalError ("key " ++ show k ++ " not found in dict")
    _ -> evalError ("type " ++ rtTypeName container ++ " is not indexable")

applyRangeSlice :: [ScopeFrame] -> RtVal -> Maybe Expr -> Maybe Expr -> Eval RtVal
applyRangeSlice frames container mStart mEnd =
  case container of
    RtList ref -> do
      xs <- liftIO (readIORef ref)
      (lo, hi) <- resolveSliceBounds frames (length xs) mStart mEnd
      let sub = take (max 0 (hi - lo)) (drop lo xs)
      RtList <$> liftIO (newIORef sub)
    RtString s -> do
      (lo, hi) <- resolveSliceBounds frames (length s) mStart mEnd
      return (RtString (take (max 0 (hi - lo)) (drop lo s)))
    _ -> evalError ("slicing with ':' is not supported on " ++ rtTypeName container)

resolveSliceBounds :: [ScopeFrame] -> Int -> Maybe Expr -> Maybe Expr -> Eval (Int, Int)
resolveSliceBounds frames len mStart mEnd = do
  lo <- case mStart of
    Nothing -> return 0
    Just e  -> clampBound len <$> (evalExprVal frames e >>= expectInt "slice start")
  hi <- case mEnd of
    Nothing -> return len
    Just e  -> clampBound len <$> (evalExprVal frames e >>= expectInt "slice end")
  return (lo, hi)
  where
    clampBound n i =
      let i' = if i < 0 then n + i else i
      in max 0 (min n i')

normalizeIndex :: Int -> Int -> Eval Int
normalizeIndex idx len =
  let realIdx = if idx < 0 then len + idx else idx
  in if realIdx < 0 || realIdx >= len
       then evalError ("index " ++ show idx ++ " out of bounds for length " ++ show len)
       else return realIdx

-- =========================================================================
-- Operadores binarios (com coercao centralizada via fromIntegral)
-- =========================================================================

evalBinVal :: BinOp -> RtVal -> RtVal -> Eval RtVal
evalBinVal OpAdd (RtInt a) (RtInt b)       = RtInt <$> checkIntRange "'+'" (toInteger a + toInteger b)
evalBinVal OpAdd (RtString a) (RtString b) = return (RtString (a ++ b))
evalBinVal OpAdd (RtList r1) (RtList r2)   = do
  xs <- liftIO (readIORef r1)
  ys <- liftIO (readIORef r2)
  RtList <$> liftIO (newIORef (xs ++ ys))
evalBinVal OpAdd a b
  | isRtNum a && isRtNum b = do
      fa <- coerceToFloat a
      fb <- coerceToFloat b
      RtFloat <$> checkFloatFinite "'+'" (fa + fb)
  | otherwise = evalError ("operator '+' is not supported for " ++ rtTypeName a ++ " and " ++ rtTypeName b)

evalBinVal OpMatAdd (RtList r1) (RtList r2) = do
  s1 <- validateMatAddShape (RtList r1)
  s2 <- validateMatAddShape (RtList r2)
  if s1 /= s2
    then evalError ("matrix dimension mismatch in '++': " ++ show s1 ++ " vs " ++ show s2)
    else evalMatAddVal (RtList r1) (RtList r2)
evalBinVal OpMatAdd a b =
  evalError ("operator '++' requires list/matrix operands, got " ++ rtTypeName a ++ " and " ++ rtTypeName b)

evalBinVal OpCat (RtString a) (RtString b) = return (RtString (a ++ b))
evalBinVal OpCat (RtList r1) (RtList r2)   = do
  xs <- liftIO (readIORef r1)
  ys <- liftIO (readIORef r2)
  RtList <$> liftIO (newIORef (xs ++ ys))
evalBinVal OpCat a b =
  evalError ("operator 'cat' is not supported for " ++ rtTypeName a ++ " and " ++ rtTypeName b)

evalBinVal OpSub (RtInt a) (RtInt b) = RtInt <$> checkIntRange "'-'" (toInteger a - toInteger b)
evalBinVal OpSub a b
  | isRtNum a && isRtNum b = do
      fa <- coerceToFloat a
      fb <- coerceToFloat b
      RtFloat <$> checkFloatFinite "'-'" (fa - fb)
  | otherwise = evalError ("operator '-' requires numeric operands, got " ++ rtTypeName a ++ " and " ++ rtTypeName b)

evalBinVal OpMul (RtInt a) (RtInt b) = RtInt <$> checkIntRange "'*'" (toInteger a * toInteger b)
evalBinVal OpMul a b
  | isRtNum a && isRtNum b = do
      fa <- coerceToFloat a
      fb <- coerceToFloat b
      RtFloat <$> checkFloatFinite "'*'" (fa * fb)
  | otherwise = evalError ("operator '*' requires numeric operands, got " ++ rtTypeName a ++ " and " ++ rtTypeName b)

evalBinVal OpDiv _ (RtInt 0)     = evalError "division by zero"
evalBinVal OpDiv _ (RtFloat 0.0) = evalError "division by zero"
evalBinVal OpDiv (RtInt a) (RtInt b) = RtInt <$> checkIntRange "'/'" (toInteger a `div` toInteger b)
evalBinVal OpDiv a b
  | isRtNum a && isRtNum b = do
      fa <- coerceToFloat a
      fb <- coerceToFloat b
      RtFloat <$> checkFloatFinite "'/'" (fa / fb)
  | otherwise = evalError ("operator '/' requires numeric operands, got " ++ rtTypeName a ++ " and " ++ rtTypeName b)

evalBinVal OpMod _ (RtInt 0)     = evalError "modulo by zero"
evalBinVal OpMod _ (RtFloat 0.0) = evalError "modulo by zero"
evalBinVal OpMod (RtInt a) (RtInt b) = RtInt <$> checkIntRange "'%'" (toInteger a `mod` toInteger b)
evalBinVal OpMod a b
  | isRtNum a && isRtNum b = do
      fa <- coerceToFloat a
      fb <- coerceToFloat b
      RtFloat <$> checkFloatFinite "'%'" (mod' fa fb)
  | otherwise = evalError ("operator '%' requires numeric operands, got " ++ rtTypeName a ++ " and " ++ rtTypeName b)

evalBinVal OpPow (RtInt a) (RtInt b)
  | b < 0     = RtFloat <$> checkFloatFinite "'**'" (coerceIntToFloat a ** coerceIntToFloat b)
  | b == 0    = return (RtInt 1)
  | a == 0    = return (RtInt 0)
  | a == 1    = return (RtInt 1)
  | a == (-1) = return (RtInt (if even b then 1 else -1))
  | b >= 64   = evalError "numeric limit exceeded in '**': integer value out of 64-bit signed range"
  | otherwise = RtInt <$> checkIntRange "'**'" ((toInteger a) ^ b)
evalBinVal OpPow a b
  | isRtNum a && isRtNum b = do
      fa <- coerceToFloat a
      fb <- coerceToFloat b
      RtFloat <$> checkFloatFinite "'**'" (fa ** fb)
  | otherwise = evalError ("operator '**' requires numeric operands, got " ++ rtTypeName a ++ " and " ++ rtTypeName b)

evalBinVal OpEqual a b = do
  fa <- freezeVal a
  fb <- freezeVal b
  return (RtBool (equalFrozen fa fb))
evalBinVal OpNotEqual a b = do
  fa <- freezeVal a
  fb <- freezeVal b
  return (RtBool (not (equalFrozen fa fb)))

evalBinVal OpLess a b         = RtBool . (== LT) <$> compareRt a b
evalBinVal OpLessEqual a b    = RtBool . (/= GT) <$> compareRt a b
evalBinVal OpGreater a b      = RtBool . (== GT) <$> compareRt a b
evalBinVal OpGreaterEqual a b = RtBool . (/= LT) <$> compareRt a b

evalBinVal OpIn left right =
  case right of
    RtString s -> do
      sub <- expectString "left operand of 'in'" left
      return (RtBool (sub `isInfixOf` s))
    RtDict ref -> do
      k <- expectString "dict key in 'in'" left
      pairs <- liftIO (readIORef ref)
      return (RtBool (any ((== k) . fst) pairs))
    RtList ref -> do
      fl <- freezeVal left
      xs <- liftIO (readIORef ref)
      fxs <- mapM freezeVal xs
      return (RtBool (any (equalFrozen fl) fxs))
    _ -> evalError ("right operand of 'in' must be iterable, got " ++ rtTypeName right)

evalBinVal OpMatMul a b = evalMatMulVal "@" a b

evalBinVal op a b =
  evalError ("operator " ++ show op ++ " is not supported for " ++ rtTypeName a ++ " and " ++ rtTypeName b)

validateMatAddShape :: RtVal -> Eval [Int]
validateMatAddShape (RtList ref) = do
  xs <- liftIO (readIORef ref)
  case xs of
    [] -> return [0]
    _  ->
      if all isRtList xs
        then do
          subShapes <- mapM validateMatAddShape xs
          case subShapes of
            (firstS : restS) | all (== firstS) restS -> return (length xs : firstS)
            _ -> evalError "operator '++' cannot be applied to irregular matrix"
        else if any isRtList xs
          then evalError "operator '++' cannot be applied to irregular matrix"
          else if all isRtNum xs
            then return [length xs]
            else evalError "matrix elements must be numeric for '++'"
  where
    isRtList (RtList _) = True
    isRtList _          = False
validateMatAddShape v =
  evalError ("operator '++' requires list/matrix operands, got " ++ rtTypeName v)

evalMatAddVal :: RtVal -> RtVal -> Eval RtVal
evalMatAddVal (RtList r1) (RtList r2) = do
  xs <- liftIO (readIORef r1)
  ys <- liftIO (readIORef r2)
  if length xs /= length ys
    then evalError ("matrix/list dimension mismatch in '++': " ++ show (length xs) ++ " vs " ++ show (length ys))
    else do
      summed <- zipWithM evalMatAddVal xs ys
      RtList <$> liftIO (newIORef summed)
evalMatAddVal (RtInt a) (RtInt b) =
  RtInt <$> checkIntRange "'++'" (toInteger a + toInteger b)
evalMatAddVal a b
  | isRtNum a && isRtNum b = do
      fa <- coerceToFloat a
      fb <- coerceToFloat b
      RtFloat <$> checkFloatFinite "'++'" (fa + fb)
  | otherwise =
      evalError ("matrix elements must be numeric for '++', got " ++ rtTypeName a ++ " and " ++ rtTypeName b)

isRtNum :: RtVal -> Bool
isRtNum (RtInt _)   = True
isRtNum (RtFloat _) = True
isRtNum _           = False

equalFrozen :: EvaluatorType -> EvaluatorType -> Bool
equalFrozen (EvInt a) (EvInt b)       = a == b
equalFrozen (EvFloat a) (EvFloat b)   = a == b
equalFrozen (EvInt a) (EvFloat b)     = coerceIntToFloat a == b
equalFrozen (EvFloat a) (EvInt b)     = a == coerceIntToFloat b
equalFrozen (EvBool a) (EvBool b)     = a == b
equalFrozen (EvString a) (EvString b) = a == b
equalFrozen (EvList xs) (EvList ys)   = length xs == length ys && and (zipWith equalFrozen xs ys)
equalFrozen (EvDict xs) (EvDict ys)   =
  length xs == length ys
    && all (\(k, v) -> maybe False (equalFrozen v) (lookup k ys)) xs
equalFrozen EvVoid EvVoid             = True
equalFrozen _ _                       = False

compareRt :: RtVal -> RtVal -> Eval Ordering
compareRt a b = do
  fa <- freezeVal a
  fb <- freezeVal b
  compareFrozen fa fb

compareFrozen :: EvaluatorType -> EvaluatorType -> Eval Ordering
compareFrozen (EvInt a) (EvInt b)       = return (compare a b)
compareFrozen (EvFloat a) (EvFloat b)   = return (compare a b)
compareFrozen (EvInt a) (EvFloat b)     = return (compare (coerceIntToFloat a) b)
compareFrozen (EvFloat a) (EvInt b)     = return (compare a (coerceIntToFloat b))
compareFrozen (EvString a) (EvString b) = return (compare a b)
compareFrozen (EvList xs) (EvList ys)   = compareLists xs ys
  where
    compareLists [] [] = return EQ
    compareLists [] _  = return LT
    compareLists _ []  = return GT
    compareLists (u : us) (v : vs) = do
      c <- compareFrozen u v
      if c == EQ then compareLists us vs else return c
compareFrozen a b =
  evalError ("cannot order values of type " ++ frozenTypeName a ++ " and " ++ frozenTypeName b)

frozenTypeName :: EvaluatorType -> String
frozenTypeName (EvInt _)    = "int"
frozenTypeName (EvFloat _)  = "float"
frozenTypeName (EvBool _)   = "bool"
frozenTypeName (EvString _) = "string"
frozenTypeName (EvList _)   = "list"
frozenTypeName (EvDict _)   = "dict"
frozenTypeName EvVoid       = "void"

-- =========================================================================
-- Multiplicacao matricial (@ e dot)
-- =========================================================================

evalMatMulVal :: String -> RtVal -> RtVal -> Eval RtVal
evalMatMulVal opName a b = do
  fa <- freezeVal a
  fb <- freezeVal b
  res <- matMulFrozen opName fa fb
  thawVal res

matMulFrozen :: String -> EvaluatorType -> EvaluatorType -> Eval EvaluatorType
matMulFrozen opName (EvList xs) (EvList ys)
  | null xs || null ys = evalError ("cannot multiply empty matrix in '" ++ opName ++ "'")
  | otherwise =
      case (all isEvList xs, all isEvList ys) of
        (False, False) ->
          if length xs /= length ys
            then evalError ("vector dimension mismatch in '" ++ opName ++ "'")
            else dotFrozen xs ys
        (True, True) -> do
          rowsA <- mapM unwrapRow xs
          rowsB <- mapM unwrapRow ys
          let colsA = length (head rowsA)
              rowsBLen = length rowsB
          if any ((/= colsA) . length) rowsA || any ((/= length (head rowsB)) . length) rowsB
            then evalError ("irregular matrix in '" ++ opName ++ "'")
            else if colsA /= rowsBLen
              then evalError ("matrix dimension mismatch in '" ++ opName ++ "'")
              else do
                let colsB = transposeRows rowsB
                outRows <- mapM (\rA -> EvList <$> mapM (dotFrozen rA) colsB) rowsA
                return (EvList outRows)
        (True, False) -> do
          rowsA <- mapM unwrapRow xs
          let colsA = length (head rowsA)
          if any ((/= colsA) . length) rowsA
            then evalError ("irregular matrix in '" ++ opName ++ "'")
            else if colsA /= length ys
              then evalError ("matrix dimension mismatch in '" ++ opName ++ "'")
              else EvList <$> mapM (`dotFrozen` ys) rowsA
        (False, True) -> do
          rowsB <- mapM unwrapRow ys
          if any ((/= length (head rowsB)) . length) rowsB
            then evalError ("irregular matrix in '" ++ opName ++ "'")
            else if length xs /= length rowsB
              then evalError ("matrix dimension mismatch in '" ++ opName ++ "'")
              else do
                let colsB = transposeRows rowsB
                EvList <$> mapM (dotFrozen xs) colsB
  where
    isEvList (EvList _) = True
    isEvList _          = False
    unwrapRow (EvList r) | not (null r) = return r
    unwrapRow _ = evalError ("invalid matrix row in '" ++ opName ++ "'")
    transposeRows [] = []
    transposeRows rs
      | any null rs = []
      | otherwise   = map head rs : transposeRows (map tail rs)
matMulFrozen opName _ _ =
  evalError ("operator '" ++ opName ++ "' requires list/matrix operands")

dotFrozen :: [EvaluatorType] -> [EvaluatorType] -> Eval EvaluatorType
dotFrozen xs ys = do
  pairs <- mapM mulPair (zip xs ys)
  foldlMNum pairs
  where
    mulPair (EvInt u, EvInt v)     = EvInt <$> checkIntRange "dot/matmul" (toInteger u * toInteger v)
    mulPair (EvInt u, EvFloat v)   = EvFloat <$> checkFloatFinite "dot/matmul" (coerceIntToFloat u * v)
    mulPair (EvFloat u, EvInt v)   = EvFloat <$> checkFloatFinite "dot/matmul" (u * coerceIntToFloat v)
    mulPair (EvFloat u, EvFloat v) = EvFloat <$> checkFloatFinite "dot/matmul" (u * v)
    mulPair _                      = evalError "matrix elements must be numeric"
    addNum (EvInt u) (EvInt v)     = EvInt <$> checkIntRange "dot/matmul" (toInteger u + toInteger v)
    addNum (EvInt u) (EvFloat v)   = EvFloat <$> checkFloatFinite "dot/matmul" (coerceIntToFloat u + v)
    addNum (EvFloat u) (EvInt v)   = EvFloat <$> checkFloatFinite "dot/matmul" (u + coerceIntToFloat v)
    addNum (EvFloat u) (EvFloat v) = EvFloat <$> checkFloatFinite "dot/matmul" (u + v)
    addNum u _                     = return u
    foldlMNum []       = return (EvInt 0)
    foldlMNum [z]      = return z
    foldlMNum (z:w:zs) = do
      s <- addNum z w
      foldlMNum (s:zs)

-- =========================================================================
-- Chamadas de funcao e funcoes built-in
-- =========================================================================

evalFuncCall :: [ScopeFrame] -> FuncCall -> Eval RtVal
evalFuncCall frames (CallFunc fnName argExprs) = do
  argVals <- mapM (evalExprVal frames) argExprs
  found <- lookupBinding fnName frames
  case found of
    Just (_, FuncBind params body closureFrames) -> do
      if length params /= length argVals
        then evalError ("function '" ++ fnName ++ "' expects " ++ show (length params) ++ " argument(s), got " ++ show (length argVals))
        else do
          callFrames <- newFrame closureFrames
          mapM_ (\(p, v) -> defineInCurrentFrame p (VarBind v False) callFrames) (zip params argVals)
          flow <- execStmts callFrames body
          case flow of
            Next       -> return RtVoid
            Returned v -> return v
    Just (_, VarBind _ _) ->
      evalError ("'" ++ fnName ++ "' is a variable, not a function")
    Nothing -> evalBuiltIn fnName argVals

evalBuiltIn :: String -> [RtVal] -> Eval RtVal
evalBuiltIn "input" args = do
  case args of
    []    -> return ()
    [msg] -> do
      s <- expectString "input prompt" msg
      liftIO (putStr s >> hFlush stdout)
    _     -> evalError "'input' expects 0 or 1 argument"
  eof <- liftIO isEOF
  if eof
    then evalError "'input' reached end of input"
    else RtString <$> liftIO getLine

evalBuiltIn "len" [arg] =
  case arg of
    RtList ref -> RtInt . length <$> liftIO (readIORef ref)
    RtString s -> return (RtInt (length s))
    RtDict ref -> RtInt . length <$> liftIO (readIORef ref)
    _          -> evalError ("'len' requires iterable argument, got " ++ rtTypeName arg)

evalBuiltIn "split" [sVal, sepVal] = do
  s <- expectString "split string" sVal
  sep <- expectString "split separator" sepVal
  let parts = splitString s sep
  RtList <$> liftIO (newIORef (map RtString parts))

evalBuiltIn "zeros" args = buildFilledTensor 0 args
evalBuiltIn "ones" args  = buildFilledTensor 1 args

evalBuiltIn "reshape" [mVal, shapeVal] = do
  dims <- extractShapeList shapeVal
  flat <- flattenRtVal mVal
  if length flat /= product dims
    then evalError ("cannot reshape matrix of size " ++ show (length flat) ++ " into shape " ++ show dims)
    else buildReshaped dims flat

evalBuiltIn "dot" [a, b] = evalMatMulVal "dot" a b

evalBuiltIn fn [v]
  | fn `elem` ["to_int", "int"] = toIntVal v
  | fn `elem` ["to_float", "float"] = toFloatVal v
  | fn `elem` ["to_string", "str"] = RtString . renderEvaluatorValue <$> freezeVal v
  | fn `elem` ["to_bool", "bool"] = toBoolVal v

evalBuiltIn fnName _ = evalError ("undeclared function '" ++ fnName ++ "'")

splitString :: String -> String -> [String]
splitString "" _   = []
splitString s " "  = words s
splitString s ""   = [[c] | c <- s]
splitString s sep  = go s ""
  where
    sepLen = length sep
    go [] acc = [reverse acc]
    go str@(c : cs) acc
      | sep `isPrefixOf` str = reverse acc : go (drop sepLen str) ""
      | otherwise            = go cs (c : acc)

buildFilledTensor :: Int -> [RtVal] -> Eval RtVal
buildFilledTensor _ [] = evalError "zeros/ones expects at least 1 dimension"
buildFilledTensor fillVal dimVals = do
  dims <- mapM (expectPositiveInt "matrix dimension") dimVals
  build dims
  where
    build [n] = RtList <$> liftIO (newIORef (replicate n (RtInt fillVal)))
    build (n : rest) = do
      rows <- mapM (\_ -> build rest) [1 .. n]
      RtList <$> liftIO (newIORef rows)
    build [] = return (RtInt fillVal)

extractShapeList :: RtVal -> Eval [Int]
extractShapeList (RtList ref) = do
  elems <- liftIO (readIORef ref)
  if null elems
    then evalError "reshape target shape cannot be empty"
    else mapM (expectPositiveInt "reshape dimension") elems
extractShapeList v = evalError ("reshape shape must be list, got " ++ rtTypeName v)

flattenRtVal :: RtVal -> Eval [RtVal]
flattenRtVal (RtList ref) = do
  elems <- liftIO (readIORef ref)
  concat <$> mapM flattenRtVal elems
flattenRtVal v = return [v]

buildReshaped :: [Int] -> [RtVal] -> Eval RtVal
buildReshaped [n] xs = RtList <$> liftIO (newIORef (take n xs))
buildReshaped (n : rest) xs = do
  let chunkSize = product rest
      chunks    = splitEvery chunkSize xs
  rows <- mapM (buildReshaped rest) (take n chunks)
  RtList <$> liftIO (newIORef rows)
buildReshaped [] (x : _) = return x
buildReshaped [] []      = evalError "invalid empty reshape"

splitEvery :: Int -> [a] -> [[a]]
splitEvery _ [] = []
splitEvery k xs = take k xs : splitEvery k (drop k xs)

toIntVal :: RtVal -> Eval RtVal
toIntVal (RtInt n)    = return (RtInt n)
toIntVal (RtFloat d)  = do
  d' <- checkFloatFinite "'to_int'" d
  RtInt <$> checkIntRange "'to_int'" (truncate d' :: Integer)
toIntVal (RtBool b)   = return (RtInt (if b then 1 else 0))
toIntVal (RtString s) =
  let trimmed = dropWhile (== ' ') (reverse (dropWhile (== ' ') (reverse s)))
  in case readMaybe trimmed :: Maybe Integer of
       Just n  -> RtInt <$> checkIntRange "'to_int'" n
       Nothing -> case readMaybe trimmed :: Maybe Double of
         Just d  -> do
           d' <- checkFloatFinite "'to_int'" d
           RtInt <$> checkIntRange "'to_int'" (truncate d' :: Integer)
         Nothing -> evalError ("cannot convert string " ++ show s ++ " to int")
toIntVal v = evalError ("cannot convert " ++ rtTypeName v ++ " to int")

toFloatVal :: RtVal -> Eval RtVal
toFloatVal (RtInt n)    = return (RtFloat (coerceIntToFloat n))
toFloatVal (RtFloat d)  = RtFloat <$> checkFloatFinite "'to_float'" d
toFloatVal (RtBool b)   = return (RtFloat (if b then 1.0 else 0.0))
toFloatVal (RtString s) =
  let trimmed = dropWhile (== ' ') (reverse (dropWhile (== ' ') (reverse s)))
  in case readMaybe trimmed :: Maybe Double of
       Just d  -> RtFloat <$> checkFloatFinite "'to_float'" d
       Nothing -> case readMaybe trimmed :: Maybe Integer of
         Just n  -> RtFloat <$> checkFloatFinite "'to_float'" (fromInteger n)
         Nothing -> evalError ("cannot convert string " ++ show s ++ " to float")
toFloatVal v = evalError ("cannot convert " ++ rtTypeName v ++ " to float")

toBoolVal :: RtVal -> Eval RtVal
toBoolVal (RtBool b)   = return (RtBool b)
toBoolVal (RtInt n)    = return (RtBool (n /= 0))
toBoolVal (RtFloat d)  = return (RtBool (d /= 0.0))
toBoolVal (RtString s) = return (RtBool (not (null s)))
toBoolVal (RtList ref) = RtBool . not . null <$> liftIO (readIORef ref)
toBoolVal (RtDict ref) = RtBool . not . null <$> liftIO (readIORef ref)
toBoolVal RtVoid       = return (RtBool False)

-- =========================================================================
-- Helpers de validacao de tipo em tempo de execucao
-- =========================================================================

expectInt :: String -> RtVal -> Eval Int
expectInt _ (RtInt n) = return n
expectInt ctx v       = evalError (ctx ++ " must be int, got " ++ rtTypeName v)

expectPositiveInt :: String -> RtVal -> Eval Int
expectPositiveInt ctx v = do
  n <- expectInt ctx v
  if n > 0
    then return n
    else evalError (ctx ++ " must be positive, got " ++ show n)

expectBool :: String -> RtVal -> Eval Bool
expectBool _ (RtBool b) = return b
expectBool ctx v        = evalError (ctx ++ " must be bool, got " ++ rtTypeName v)

expectString :: String -> RtVal -> Eval String
expectString _ (RtString s) = return s
expectString ctx v          = evalError (ctx ++ " must be string, got " ++ rtTypeName v)
