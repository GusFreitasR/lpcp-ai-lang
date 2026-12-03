module Parser.Types where

import Scanner
import Text.Parsec (ParsecT)

-- | Tabela de simbolos: (Token chave escopo#nome, Token valor, flag isConst).
type SymbolTable = [(Token, Token, Bool)]

-- | Tupla de aridade de funcao: (minimo de argumentos, maximo opcional).
type FuncArity = (Int, Maybe Int)

data ListShape
  = ShapeKnown [Int]
  | ShapeNonNumeric [Int]
  | ShapeUnknown
  | ShapeIrregular
  deriving (Eq, Show)

data EvaluatorType
  = EvInt Int
  | EvFloat Double
  | EvBool Bool
  | EvString String
  | EvList [EvaluatorType]
  | EvDict [(String, EvaluatorType)]
  | EvVoid
  deriving (Eq, Show)

type RuntimeEnv = [(String, EvaluatorType)]

data CorbieType
  = TInt
  | TFloat
  | TBool
  | TString
  | TList ListShape
  | TDict
  | TModel String
  | TEnum String
  | TVoid
  | TDynamic
  deriving (Eq, Show)

data ParserState = ParserState
  { symTable     :: SymbolTable
  , scopeStack   :: [String]
  , scopeCounter :: Int
  , varTypes     :: [(String, CorbieType)]
  , funcSigs     :: [(String, (FuncArity, CorbieType))]
  , funcReturn   :: Maybe (Maybe CorbieType)
  } deriving (Eq, Show)

type Parser a = ParsecT [Token] ParserState IO a

data Program = Program [Stmt] deriving (Eq, Show)

data Stmt
  = FuncDefStmt String [String] [Stmt]
  | ModelDefStmt String [Stmt]
  | EnumDefStmt String [String]
  | ConstDeclStmt String Expr
  | AssignStmt Assign
  | FuncCallStmt FuncCall
  | IfStmt Expr [Stmt] (Maybe [Stmt])
  | WhileStmt Expr [Stmt]
  | ForStmt Assign Expr Assign [Stmt]
  | ForInStmt String Expr [Stmt]
  | ReturnStmt (Maybe Expr)
  | PrintStmt Expr
  deriving (Eq, Show)

data Assign = AssignNode Var AssignOp Expr deriving (Eq, Show)

data AssignOp = OpAssign | OpPlusAssign | OpMinusAssign | OpMultAssign | OpDivAssign
  deriving (Eq, Show)

data Var = SimpleVar Token | IndexVar Var [Slice] deriving (Eq, Show)

data Slice = SliceSingle Expr | SliceFromTo (Maybe Expr) (Maybe Expr)
  deriving (Eq, Show)

data FuncCall = CallFunc String [Expr] deriving (Eq, Show)

data Expr
  = LitExpr Literal
  | VarExpr Var
  | FuncCallExpr FuncCall
  | ListExpr [Expr]
  | ListCompExpr Expr Token Expr (Maybe Expr)
  | DictExpr [(String, Expr)]
  | BinaryExpr BinOp Expr Expr
  | UnaryExpr UnOp Expr
  deriving (Eq, Show)

data BinOp
  = OpOr | OpAnd
  | OpEqual | OpNotEqual | OpLess | OpLessEqual | OpGreater | OpGreaterEqual | OpIn
  | OpAdd | OpSub | OpCat | OpMatAdd
  | OpMul | OpDiv | OpMod | OpMatMul
  | OpPow
  deriving (Eq, Show)

data UnOp = OpNot | OpNeg | OpPos deriving (Eq, Show)

data Literal = IntLit Int | FloatLit Double | StringLit String | BoolLit Bool
  deriving (Eq, Show)
