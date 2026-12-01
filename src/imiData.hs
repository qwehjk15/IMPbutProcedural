import Data.Data (Data)

newtype Loc = Loc Integer
  deriving (Eq, Show,
            Data -- enables printTree
           )

type Number = Integer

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
