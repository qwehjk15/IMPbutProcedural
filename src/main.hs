-- For printing
{-# LANGUAGE DeriveDataTypeable #-}
import Data.Data (Data)
import TreeShow (printTree)
import Parser
import ImiData

-- Syntax moved to ImiData.hs

--- Examples

exAExp1 :: AExp
exAExp1 = ALoc (Loc 0)


exAExp2 :: AExp --x^2+y^2
exAExp2 = APlus 
    (AMult (ALoc (Loc 0)) (ALoc (Loc 0)))
    (AMult (ALoc (Loc 1)) (ALoc (Loc 1)))

exAExp22 :: AExp --x^2+y^2
exAExp22 = APlus 
    (AMult (AVar "x") (AVar "x"))
    (AMult (AVar "y") (AVar "y"))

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

--type State = Loc -> Number
type State = String -> Expr

initialState :: State
initialState _ = AExpNode (ANum 0)

{-}
update :: State -> Loc -> Number -> State
update s l n l' = if l == l' then n else s l'
-}
update :: State -> String -> Expr -> State
update s name value name' =
    if name == name'
       then value
       else s name'


evalAExp :: State -> AExp -> Number
evalAExp s (ANum n) = n
evalAExp s (AVar name) =
    case s name of
        AExpNode a -> evalAExp s a
        _          -> error (name ++ " is not an integer")
--evalAExp s (ALoc l) = s l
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

evalLExp :: State -> LExp -> [Expr]
evalLExp s (ListLit xs) = xs
evalLExp s (LVar name) =
    case s name of
        LExpNode l -> evalLExp s l
        _ -> error (name ++ " is not a list")
evalLExp s (Tail e) =
    case evalLExp s e of
        []     -> error "tail of empty list"
        (_:xs) -> xs
evalLExp s (Cons x xs) =
    x : evalExprToList s xs
evalLExp s (Concat a b) =
  evalExprToList s a ++ evalExprToList s b

evalHead :: State -> LExp -> Expr
evalHead s e =
    case evalLExp s e of
        []    -> error "head of empty list"
        (x:_) -> x

execCom :: Com -> State -> State
execCom CSkip s = s
execCom (CAssignS _ name expr) s = update s name expr
--execCom (CAssign l a) s = update s l (evalAExp s a)
execCom (CSeq c1 c2) s = execCom c2 (execCom c1 s)
execCom (CIf b c1 c2) s = if evalBExp s b then execCom c1 s else execCom c2 s
execCom (CWhile b c) s = if evalBExp s b then execCom (CWhile b c) (execCom c s) else s



-- Helpers/conventions

{-initFromArgs :: [Number] -> State
initFromArgs args = foldl (\ s (i,n) -> update s (Loc i) n) initialState $ zip [0..] args-}
initFromArgs :: [(String, Expr)] -> State
initFromArgs args =
    foldl (\s (name,n) -> update s name n)
          initialState
          args

{-showLoc :: State -> Loc -> String
showLoc s l = show l ++ ": " ++ show (s l)-}
showVar :: State -> String -> String
showVar s name = name ++ ": " ++ show (s name)

{-showStateUpTo :: Integer -> State -> String
showStateUpTo n s = concatMap (\ i -> showLoc s (Loc i) ++ ", ") [0..n] ++ "[...]"-}
showState :: [String] -> State -> String
showState vars s =
    concatMap (\v -> showVar s v ++ ", ") vars

result :: State -> Expr
result s = s "result" --(Loc 0)

evalExpr :: State -> Expr -> Expr
evalExpr s (Var name) = s name
evalExpr _ e = e

evalExprToList :: State -> Expr -> [Expr]
evalExprToList s (LExpNode l) = evalLExp s l
evalExprToList s (Var name) =
    case s name of
        LExpNode l -> evalLExp s l
        _ -> error (name ++ " is not a list")
evalExprToList _ _ =
    error "Expected list expression"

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

prog22 =
    CAssignS IntPP "result"
      (AExpNode (ANum 1))
    `CSeq`
    CWhile
      (BNot (BEq (AVar "n") (ANum 0)))
      (
        CAssignS IntPP "result"
        (AExpNode
          (AMult
            (AVar "result")
            (AVar "n")))
      `CSeq`
      CAssignS IntPP "n"
        (AExpNode
          (ASub
            (AVar "n")
            (ANum 1)))
        )

prog23 =
  CAssignS IntPP "n" (AExpNode (ANum 5))
  `CSeq`
  CAssignS IntPP "result" (AExpNode (ANum 1))
  `CSeq`
  CWhile (BNot (BEq (AVar "n") (ANum 0)))
  (
    CAssignS IntPP "result"
      (AExpNode
        (AMult (AVar "result")
               (AVar "n")))
    `CSeq`
    CAssignS IntPP "n"
      (AExpNode
        (ASub (AVar "n")
              (ANum 1)))
  )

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
