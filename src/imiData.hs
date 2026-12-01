module ImiData where
--THis file exists to ensure that main and Parser work together properly. It was a pain to ensure everything was working.
import Data.Data (Data)

newtype Loc = Loc Integer
  deriving (Eq, Show,
            Data -- enables printTree
           )

type Number = Integer

data Type -- pp is post-parse
    = IntPP
    | BoolPP
    | ListPP
    deriving Show

data Expr
    = Var String
    | AExpNode AExp
    | BExpNode BExp
    | LExpNode LExp
    deriving Show

data AExp =
    ANum Number
  | ALoc Loc
  | APlus AExp AExp
  | ASub AExp AExp
  | AMult AExp AExp
  deriving (Eq, Show, Data)

data BExp =
    BTrue
  | BFalse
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
  | CSeq Com Com
  | CIf BExp Com Com
  | CWhile BExp Com
  deriving (Eq, Show, Data)

data LExp
    = ListLit [Expr]
    | ListVar String
    | Head Expr
    | Tail Expr
    | Length Expr
    | Cons Expr Expr
    | Concat Expr Expr
    deriving Show

{-data Tuple = 
  (AExp, Tuple)
  (BExp, Tuple)
  (Empty)
-}
infixr 1 `CSeq`
