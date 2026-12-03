-- For printing
{-# LANGUAGE DeriveDataTypeable #-}
import Data.Data (Data)
import TreeShow (printTree)
import Parser
import ImiData
import TypeChecker
import SamplePrograms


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

lookupExpr :: Context -> State -> String -> Expr
lookupExpr ctx s name =
    case lookupType name ctx of
        Just _  -> s name
        Nothing -> error ("Unknown variable: " ++ name)


evalAExp :: Context -> State -> AExp -> Number
evalAExp _ s (ANum n) = n
evalAExp ctx s (AVar name) =
    case lookupExpr ctx s name of
        AExpNode a ->
            evalAExp ctx s a
        other ->
            error ("Expected integer variable, got " ++ show other)
evalAExp ctx s (APlus a b) = evalAExp ctx s a + evalAExp ctx s b
evalAExp ctx s (ASub a b) = evalAExp ctx s a - evalAExp ctx s b
evalAExp ctx s (AMult a b) = evalAExp ctx s a * evalAExp ctx s b
evalAExp ctx s (Length l) = toInteger (length (evalLExp ctx s l))

evalBExp :: Context -> State -> BExp -> Bool
evalBExp _ _ BTrue = True
evalBExp _ _ BFalse = False
evalBExp ctx s (BVar name) =
    case lookupExpr ctx s name of
        BExpNode b ->
            evalBExp ctx s b
        other ->
            error ("Expected boolean variable, got " ++ show other)
evalBExp ctx s (BEq a b) = evalAExp ctx s a == evalAExp ctx s b
evalBExp ctx s (BLeq a b) = evalAExp ctx s a <= evalAExp ctx s b
evalBExp ctx s (BGeq a b) = evalAExp ctx s a >= evalAExp ctx s b
evalBExp ctx s (BNot b) = not (evalBExp ctx s b)
evalBExp ctx s (BAnd b1 b2) = evalBExp ctx s b1 && evalBExp ctx s b2
evalBExp ctx s (BOr b1 b2) = evalBExp ctx s b1 || evalBExp ctx s b2

evalLExp :: Context -> State -> LExp -> [Expr]
--evalLExp _ _ (ListLit xs) = xs
evalLExp ctx s (ListLit xs) =
    map (evalExpr ctx s) xs
evalLExp ctx s (LVar name) =
    case lookupExpr ctx s name of
        LExpNode l ->
            evalLExp ctx s l
        other ->
            error ("Expected list variable, got " ++ show other)
evalLExp ctx s (Tail e) =
    case evalLExp ctx s e of
        []     -> error "tail of empty list"
        (_:xs) -> xs
evalLExp ctx s (Cons x xs) =
    x : evalExprToList ctx s xs
evalLExp ctx s (Concat a b) =
    evalExprToList ctx s a ++
    evalExprToList ctx s b

evalHead :: Context -> State -> LExp -> Expr
evalHead ctx s e =
    case evalLExp ctx s e of
        []    -> error "head of empty list"
        (x:_) -> x

execCom :: Context -> Com -> State -> State
execCom _ CSkip s = s
execCom ctx (CAssignS _ name expr) s =
    update s name (evalExpr ctx s expr)
execCom ctx (CSeq c1 c2) s =
    execCom ctx c2 (execCom ctx c1 s)
execCom ctx (CIf b c1 c2) s =
    if evalBExp ctx s b
       then execCom ctx c1 s
       else execCom ctx c2 s
execCom ctx (CWhile b c) s =
    if evalBExp ctx s b
       then execCom ctx (CWhile b c) (execCom ctx c s)
       else s

       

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

evalExpr :: Context -> State -> Expr -> Expr
evalExpr ctx s (Var name) =
  lookupExpr ctx s name
evalExpr ctx s (HeadExpr l) =
    evalHead ctx s l
evalExpr ctx s (AExpNode a) =
  AExpNode (ANum (evalAExp ctx s a))
evalExpr ctx s (LExpNode l) =
  LExpNode (ListLit (evalLExp ctx s l))
evalExpr ctx s (BExpNode b) =
  BExpNode $
    if evalBExp ctx s b
      then BTrue
      else BFalse

evalExprToList :: Context -> State -> Expr -> [Expr]
evalExprToList ctx s (LExpNode l) =
    evalLExp ctx s l
evalExprToList ctx s (Var name) =
    case lookupExpr ctx s name of
        LExpNode l ->
            evalLExp ctx s l
        other ->
            error ("Expected list variable, got " ++ show other)
evalExprToList _ _ _ =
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


-- run the program -- 

runProgram :: String -> State
runProgram source =
    case runParser program source of
        Just (cs, "") ->
            let ctx      = buildContext cs
                resolved = resolveProgram ctx cs
            in execCom ctx (toCom resolved) initialState
        _ ->
            error "Parse error"

programVal1 = "int num1 := 1; int num2 := 13; if (num1 == num2) {int result := 5;} else {int result := 6;};"
programVal2 = "int num1 := 1; int num2 := 1; int result := (num1+num2);"
programVal3 = "int num1 := 1; int num2 := 1; bool result := false;"

testRegularStuff = "int n := 5; int result := 1;  while (NOT (n == 0)) { int result := result * n; int n := n - 1; };"

parseAndRun :: String -> IO()
parseAndRun s = print $ exprToValue $ result $ runProgram s

main :: IO ()
main = print $ exprToValue $ result $ runProgram programVal1

-- clean the output

exprToValue :: Expr -> Value
exprToValue (AExpNode (ANum n)) =
    IntVal n
exprToValue (BExpNode BTrue) =
    BoolVal True
exprToValue (BExpNode BFalse) =
    BoolVal False
exprToValue (LExpNode (ListLit xs)) =
    ListVal (map exprToValue xs)
exprToValue e =
    error ("Cannot convert expression to value: " ++ show e)
