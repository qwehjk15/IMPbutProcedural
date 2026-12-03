module TypeChecker where
import ImiData

--almost entirely AI generated

------------------------------------------------------------------
-- Context
------------------------------------------------------------------

type Context = [(String, Type)]

------------------------------------------------------------------
-- Lookup
------------------------------------------------------------------

lookupType :: String -> Context -> Maybe Type
lookupType _ [] = Nothing
lookupType name ((x,t):xs)
    | name == x = Just t
    | otherwise = lookupType name xs

------------------------------------------------------------------
-- Insert / Update
------------------------------------------------------------------

addBinding :: String -> Type -> Context -> Context
addBinding name t ctx =
    (name,t) : filter (\(n,_) -> n /= name) ctx

------------------------------------------------------------------
-- Build Context
------------------------------------------------------------------

buildContext :: [Com] -> Context
buildContext = foldl collect []

------------------------------------------------------------------
-- Collect declarations
------------------------------------------------------------------

collect :: Context -> Com -> Context

collect ctx CSkip =
    ctx

collect ctx (CAssignS t name _) =
    addBinding name t ctx

collect ctx (CSeq c1 c2) =
    collect (collect ctx c1) c2

collect ctx (CIf _ c1 c2) =
    collect (collect ctx c1) c2

collect ctx (CWhile _ c) =
    collect ctx c

collect ctx _ =
    ctx

------------------------------------------------------------------
-- Context Queries
------------------------------------------------------------------

isIntVar :: String -> Context -> Bool
isIntVar name ctx =
    lookupType name ctx == Just IntPP

isBoolVar :: String -> Context -> Bool
isBoolVar name ctx =
    lookupType name ctx == Just BoolPP

isListVar :: String -> Context -> Bool
isListVar name ctx =
    lookupType name ctx == Just ListPP

------------------------------------------------------------------
-- Pretty Printing
------------------------------------------------------------------

showContext :: Context -> String
showContext [] = ""
showContext ((name,t):xs) =
    name ++ " : " ++ show t ++ "\n"
    ++ showContext xs

------------------------------------------------------------------
-- resolution pass
------------------------------------------------------------------

resolveProgram :: Context -> [Com] -> [Com]
resolveProgram ctx =
    map (resolveCom ctx)

resolveCom :: Context -> Com -> Com
resolveCom _ CSkip = CSkip
resolveCom ctx (CAssignS t name expr) =
    CAssignS t name (resolveExpr ctx expr)
resolveCom ctx (CSeq c1 c2) =
    CSeq (resolveCom ctx c1)
         (resolveCom ctx c2)
resolveCom ctx (CIf b c1 c2) =
    CIf (resolveBExp ctx b)
        (resolveCom ctx c1)
        (resolveCom ctx c2)
resolveCom ctx (CWhile b c) =
    CWhile (resolveBExp ctx b)
           (resolveCom ctx c)

resolveExpr :: Context -> Expr -> Expr
resolveExpr ctx (Var name) =
    case lookupType name ctx of
        Just IntPP ->
            AExpNode (AVar name)
        Just BoolPP ->
            BExpNode (BVar name)
        Just ListPP ->
            LExpNode (LVar name)
        Nothing ->
            error ("Unknown variable: " ++ name)
resolveExpr ctx (HeadExpr l) =
    HeadExpr (resolveLExp ctx l)
resolveExpr ctx (AExpNode a) =
    AExpNode (resolveAExp ctx a)
resolveExpr ctx (BExpNode b) =
    BExpNode (resolveBExp ctx b)
resolveExpr ctx (LExpNode l) =
    LExpNode (resolveLExp ctx l)

resolveAExp :: Context -> AExp -> AExp
resolveAExp _ (ANum n) = ANum n
resolveAExp _ (AVar x) = AVar x
resolveAExp ctx (APlus a b) =
    APlus (resolveAExp ctx a)
          (resolveAExp ctx b)
resolveAExp ctx (ASub a b) =
    ASub (resolveAExp ctx a)
         (resolveAExp ctx b)
resolveAExp ctx (AMult a b) =
    AMult (resolveAExp ctx a)
          (resolveAExp ctx b)
resolveAExp ctx (Length l) =
    Length (resolveLExp ctx l)

resolveBExp :: Context -> BExp -> BExp
resolveBExp _ BTrue =
    BTrue
resolveBExp _ BFalse =
    BFalse
resolveBExp _ (BVar x) =
    BVar x
resolveBExp ctx (BEq a b) =
    BEq (resolveAExp ctx a)
        (resolveAExp ctx b)
resolveBExp ctx (BLeq a b) =
    BLeq (resolveAExp ctx a)
         (resolveAExp ctx b)
resolveBExp ctx (BGeq a b) =
    BGeq (resolveAExp ctx a)
         (resolveAExp ctx b)
resolveBExp ctx (BNot b) =
    BNot (resolveBExp ctx b)
resolveBExp ctx (BAnd a b) =
    BAnd (resolveBExp ctx a)
         (resolveBExp ctx b)
resolveBExp ctx (BOr a b) =
    BOr (resolveBExp ctx a)
        (resolveBExp ctx b)

resolveLExp :: Context -> LExp -> LExp
resolveLExp _ (ListLit xs) =
    ListLit xs
resolveLExp _ (LVar name) =
    LVar name
resolveLExp ctx (Tail l) =
    Tail (resolveLExp ctx l)
resolveLExp ctx (Cons a b) =
    Cons (resolveExpr ctx a)
         (resolveExpr ctx b)
resolveLExp ctx (Concat a b) =
    Concat (resolveExpr ctx a)
           (resolveExpr ctx b)
