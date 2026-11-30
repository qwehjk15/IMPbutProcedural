-- For printing
{-# LANGUAGE DeriveDataTypeable #-}
import Data.Data (Data)
import TreeShow (printTree)

-- Syntax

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

data Tuple = 
    (AExp, Tuple)
  | (BExp, Tuple)
  | (Empty)

infixr 1 `CSeq`

--- Examples

exAExp1 :: AExp
exAExp1 = ALoc (Loc 0)

exAExp2 :: AExp
exAExp2 = APlus (AMult (ALoc (Loc 0)) (ALoc (Loc 0))) (AMult (ALoc (Loc 1)) (ALoc (Loc 1)))

exAExp3 :: AExp
exAExp3 =
  let
    (.*.) = AMult
    (.+.) = APlus
    x = (ALoc (Loc 0))
    y = (ALoc (Loc 1))
  in
    (x .*. x) .+. (y .*. y)

exBExp1 :: BExp
exBExp1 = BEq (ALoc (Loc 0)) (ANum 0)

exBExp2 :: BExp
exBExp2 = BLeq (ALoc (Loc 0)) (ALoc (Loc 1))

exBExp3 :: BExp
exBExp3 =
  let
    x = ALoc (Loc 0)
    (.<=.) = BLeq
    num = ANum
  in
    BNot (x .<=. (num 0))
    `BAnd`
    (x .<=. (num 10))

exBExp4 :: BExp
exBExp4 =
  let
    (.=.) = BEq
    num = ANum
    x = ALoc (Loc 0)
    y = ALoc (Loc 1)
  in
    (x .=. num 0)
    `BOr`
    (y .=. num 0)


exCom1 :: Com
exCom1 =
  CAssign (Loc 0) (ASub (ALoc (Loc 0)) (ALoc (Loc 1))) `CSeq`
  CAssign (Loc 1) (APlus (ALoc (Loc 1)) (ALoc (Loc 0))) `CSeq`
  CAssign (Loc 0) (ASub (ALoc (Loc 1)) (ALoc (Loc 0)))

exCom2 :: Com
exCom2 =
  let
    val = ALoc
    x = Loc 0 -- NB not ALoc as above
    y = Loc 1 -- ditto
    num = ANum
    (.<=.) = BLeq
    (.:=.) = CAssign
  in
  CIf
    (val x .<=. val y)
    (x .:=. val y)
    CSkip

-- Semantics

type State = Loc -> Number

initialState :: State
initialState _ = 0

update :: State -> Loc -> Number -> State
update s l n l' = if l == l' then n else s l'

evalAExp :: State -> AExp -> Number
evalAExp s (ANum n) = n
evalAExp s (ALoc l) = s l
evalAExp s (APlus a b) = evalAExp s a + evalAExp s b
evalAExp s (ASub a b) = evalAExp s a - evalAExp s b
evalAExp s (AMult a b) = evalAExp s a * evalAExp s b

evalBExp :: State -> BExp -> Bool
evalBExp s BTrue = True
evalBExp s BFalse = False
evalBExp s (BEq a b) = evalAExp s a == evalAExp s b
evalBExp s (BLeq a b) = evalAExp s a <= evalAExp s b
evalBExp s (BNot b) = not (evalBExp s b)
evalBExp s (BAnd b1 b2) = evalBExp s b1 && evalBExp s b2
evalBExp s (BOr b1 b2) = evalBExp s b1 || evalBExp s b2

execCom :: Com -> State -> State
execCom CSkip s = s
execCom (CAssign l a) s = update s l (evalAExp s a)
execCom (CSeq c1 c2) s = execCom c2 (execCom c1 s)
execCom (CIf b c1 c2) s = if evalBExp s b then execCom c1 s else execCom c2 s
execCom (CWhile b c) s = if evalBExp s b then execCom (CWhile b c) (execCom c s) else s

-- Helpers/conventions

initFromArgs :: [Number] -> State
initFromArgs args = foldl (\ s (i,n) -> update s (Loc i) n) initialState $ zip [0..] args

showLoc :: State -> Loc -> String
showLoc s l = show l ++ ": " ++ show (s l)

showStateUpTo :: Integer -> State -> String
showStateUpTo n s = concatMap (\ i -> showLoc s (Loc i) ++ ", ") [0..n] ++ "[...]"

result :: State -> Number
result s = s (Loc 0)

-- Examples

prog1 = CWhile BTrue CSkip

prog2 =
  CAssign (Loc 1) (ANum 1) `CSeq`

  CWhile (BNot (BEq (ALoc (Loc 0)) (ANum 0)))
  (
    CAssign (Loc 1) (AMult (ALoc (Loc 1)) (ALoc (Loc 0))) `CSeq`

    CAssign (Loc 0) (ASub (ALoc (Loc 0)) (ANum 1))
  ) `CSeq`

  CAssign (Loc 0) (ALoc (Loc 1))

prog3 =
  CIf (BEq (ALoc (Loc 1)) (ANum 0))
  (
    CAssign (Loc 0) (ANum 1)
  )
  (
    CAssign (Loc 2) (ALoc (Loc 0)) `CSeq`

    CWhile (BNot (BEq (ALoc (Loc 1)) (ANum 1)))
    (
      CAssign (Loc 0) (AMult (ALoc (Loc 0)) (ALoc (Loc 2))) `CSeq`

      CAssign (Loc 1) (ASub (ALoc (Loc 1)) (ANum 1))
    )
  )

prog4 =
  CWhile (BNot (BEq (ALoc (Loc 0)) (ALoc (Loc 1)))) $
  CIf (BLeq (ALoc (Loc 0)) (ALoc (Loc 1)))
  (CAssign (Loc 1) (ASub (ALoc (Loc 1)) (ALoc (Loc 0))))
  (CAssign (Loc 0) (ASub (ALoc (Loc 0)) (ALoc (Loc 1))))


