module ImiData where
--THis file exists to ensure that main and Parser work together properly. It was a pain to ensure everything was working.
import Data.Data (Data)

newtype Loc = Loc Integer
  deriving (Eq, Show,
            Data -- enables printTree
           )

type Number = Integer

data Value -- output tool
    = IntVal Integer
    | BoolVal Bool
    | ListVal [Value]
    
instance Show Value where
  show (IntVal n) = show n
  show (BoolVal b) = show b
  show (ListVal xs) = show xs
  

data Type -- pp is post-parse
    = IntPP
    | BoolPP
    | ListPP
    deriving (Eq,Show, Data)

data Expr
    = Var String
    | AExpNode AExp
    | BExpNode BExp
    | LExpNode LExp
    | HeadExpr LExp
    deriving (Eq, Show, Data)

data AExp =
    ANum Number
  | ALoc Loc
  | AVar String
  | APlus AExp AExp
  | ASub AExp AExp
  | AMult AExp AExp
  | Length LExp
  deriving (Eq, Show, Data)

data BExp =
    BTrue
  | BFalse
  | BVar String
  | BEq AExp AExp
  | BLeq AExp AExp
  | BGeq AExp AExp
  | BNot BExp
  | BAnd BExp BExp
  | BOr BExp BExp
  deriving (Eq, Show, Data)

data Com =
    CSkip
  | CAssign Loc AExp
  | CAssignS Type String Expr
  | CSeq Com Com
  | CIf BExp Com Com
  | CWhile BExp Com
  deriving (Eq, Show, Data)

data LExp
    = ListLit [Expr]
    | LVar String
    | Tail LExp
    | Cons Expr Expr
    | Concat Expr Expr
    deriving (Eq, Show, Data)

{-data Tuple = 
  (AExp, Tuple)
  (BExp, Tuple)
  (Empty)
-}
infixr 1 `CSeq`

{-
data Statement
    = Declaration Type String Expr
    | Assignment String Expr
    | Skip
    | IfStatement BExp [Statement] [Statement]
    | WhileStatement BExp [Statement]
    deriving Show
    -}
