module Parser where
import Control.Applicative
import Data.Char
import ImiData


{-Taken from https://www.youtube.com/watch?v=LeoDCiu_GB0 -}
newtype Parser a = Parser { runParser :: String -> Maybe (a, String) }

instance Functor Parser where
  fmap f (Parser x) = Parser $ \s -> do
    (x',s') <- x s
    return (f x', s')
    
instance Applicative Parser where
  pure x = Parser $ \s -> Just (x,s)

  (Parser f) <*> (Parser x) = Parser $ \s -> do
        (f', s1) <- f s
        (x', s2) <- x s1
        return (f' x', s2)

instance Monad Parser where
    (Parser x) >>= f = Parser $ \s -> do
        (x', s') <- x s
        runParser (f x') s'

instance MonadFail Parser where
    fail _ = Parser $ \_ -> Nothing

instance Alternative Parser where
    empty = Parser $ \_ -> Nothing

    (Parser p1) <|> (Parser p2) = Parser $ \s ->
        case p1 s of
            Nothing -> p2 s
            result  -> result



    
-- Used AI for this 

{-parses individual charactrers
These are the basics for parsers-}
item :: Parser Char
item = Parser $ \s ->
    case s of
        []     -> Nothing
        (x:xs) -> Just (x, xs)

satisfy :: (Char -> Bool) -> Parser Char
satisfy p = do
    c <- item
    if p c
        then return c
        else fail ""

char :: Char -> Parser Char
char c = satisfy (== c)

string :: String -> Parser String
string [] = pure []
string (x:xs) = (:) <$> char x <*> string xs

space :: Parser Char
space = satisfy isSpace

spaces :: Parser String
spaces = many space

token :: Parser a -> Parser a
token p = do
    spaces
    x <- p
    spaces
    return x
--identifier for the name, also made by AI*/
identifier :: Parser String
identifier = token $ do
    first <- satisfy isAlpha --we can have alphanumerical names, so long as the first character is an integer. Works for all variables, including ones we have not made
    rest <- many (satisfy isAlphaNum)
    return (first : rest)

integer :: Parser Number --sorts out actual integers
integer = token $ do
    digits <- some (satisfy isDigit)
    return (read digits)

keyword :: String -> Parser String
keyword = token . string

symbol :: String -> Parser String --use for '(', ']', etc. 
symbol = token . string

boolLiteral :: Parser BExp
boolLiteral =
        (keyword "true"  >> pure (BTrue))
    <|> (keyword "false" >> pure (BFalse))

intLiteral :: Parser AExp
intLiteral = ANum <$> integer

listLiteral :: Parser LExp
listLiteral = do
    symbol "["
    elements <-
            (do
                first <- expr
                rest <- many $ do
                    symbol ","
                    expr

                return (first : rest))
        <|> pure []
    symbol "]"

    return (ListLit elements)


variable :: Parser Expr
variable = Var <$> identifier

expr :: Parser Expr
expr =
        (LExpNode <$> lExpr)
    <|> (BExpNode <$> bExpr)
    <|> (AExpNode <$> aExpr)
    <|> (Var <$> identifier)


aAtom :: Parser AExp
aAtom =
        intLiteral
    <|> (ALoc <$> identifier)
    <|> do
            symbol "("
            e <- aExpr
            symbol ")"
            return e

aExpr :: Parser AExp
aExpr = do
    lhs <- mulExpr
    (do
        symbol "+"
        rhs <- aExpr
        return (APlus lhs rhs))
      <|>
      (do
        symbol "-"
        rhs <- aExpr
        return (ASub lhs rhs))
      <|>
      pure lhs

mulExpr :: Parser AExp
mulExpr = do
    lhs <- aAtom
    (do
        symbol "*"
        rhs <- mulExpr
        return (AMult lhs rhs))
        <|> pure lhs

bAtom :: Parser BExp
bAtom =
        boolLiteral
    <|> boolVariable
    <|> comparison
    <|> do
            symbol "("
            e <- bExpr
            symbol ")"
            return e

bExpr :: Parser BExp
bExpr = orExpr

notExpr :: Parser BExp --hierarchical
notExpr =  (do
            keyword "NOT"
            e <- notExpr
            return (BNot e)
        )
    <|> bAtom

andExpr :: Parser BExp
andExpr = do
    lhs <- notExpr
    (do
        keyword "AND"
        rhs <- andExpr
        return (BAnd lhs rhs))
      <|> pure lhs

orExpr :: Parser BExp
orExpr = do
    lhs <- andExpr
    (do
        keyword "OR"
        rhs <- orExpr
        return (BOr lhs rhs))
      <|> pure lhs

comparison :: Parser BExp
comparison =
        greaterExpr
    <|> lessExpr
    <|> equalExpr

greaterExpr :: Parser BExp
greaterExpr = do
    lhs <- aExpr
    symbol ">="
    rhs <- aExpr
    return (BGeq lhs rhs)

lessExpr :: Parser BExp
lessExpr = do
    lhs <- aExpr
    symbol "<="
    rhs <- aExpr
    return (BLeq lhs rhs)

equalExpr :: Parser BExp
equalExpr = do
    lhs <- aExpr
    symbol "=="
    rhs <- aExpr
    return (BEq lhs rhs)

boolVariable :: Parser BExp
boolVariable = Loc <$> identifier

listVar :: Parser LExp
listVar = ListVar <$> identifier

headExpr :: Parser LExp
headExpr = do
    keyword "head"
    symbol "("
    x <- expr
    symbol ")"
    return (Head x)

tailExpr :: Parser LExp
tailExpr = do
    keyword "tail"
    symbol "("
    x <- expr
    symbol ")"
    return (Tail x)

lengthExpr :: Parser LExp
lengthExpr = do
    keyword "length"
    symbol "("
    x <- expr
    symbol ")"
    return (Length x)

consExpr :: Parser LExp
consExpr = do
    keyword "cons"
    symbol "("
    x <- expr
    symbol ","
    xs <- expr
    symbol ")"
    return (Cons x xs)

lAtom :: Parser LExp
lAtom =
        headExpr
    <|> tailExpr
    <|> lengthExpr
    <|> consExpr
    <|> listLiteral
    <|> listVar

concatExpr :: Parser LExp
concatExpr = do
    lhs <- lAtom

    (do
        symbol "++"
        rhs <- lExpr
        return (Concat (LExpNode lhs)
                        (LExpNode rhs)))
      <|> pure lhs

lExpr :: Parser LExp
lExpr = concatExpr


data Statement
    = Declaration Type String Expr
    | Assignment String Expr
    | Skip
    | IfStatement BExp [Statement] [Statement]
    | WhileStatement BExp [Statement]
    deriving Show


    

statement :: Parser Statement
statement =
    ifStatement <|>
    declaration <|>
    whileStatement <|> 
    assignment <|>
    skipStatement

exprAtom :: Parser Expr
exprAtom =
        (LExpNode <$> lExpr)
    <|> (AExpNode <$> intLiteral)
    <|> (BExpNode <$> boolLiteral)
    <|> (Var <$> identifier)

statementSemi :: Parser Statement
statementSemi = do
    s <- statement
    symbol ";"
    return s

comma :: Parser String
comma = symbol ","
    
program :: Parser [Statement]
program = some statementSemi
        
typeParser =
        (keyword "int"  >> pure IntPP)
    <|> (keyword "bool" >> pure BoolPP)
    <|> (keyword "list" >> pure ListPP) --AI gave IntType, I renamed it PP for post-parse. Better futureproofing


declaration :: Parser Statement --declaration symbol. I decided to use ':=' because it is less ambiguous
declaration = do
    t <- typeParser
    name <- identifier
    symbol ":="
    value <- expr
    return (Declaration t name value)

assignment :: Parser Statement --I decided to use ':=' because it is less ambiguous
assignment = do
    name <- identifier
    symbol ":="
    value <- expr
    return (Assignment name value)

ifStatement :: Parser Statement
ifStatement = do
    keyword "if"
    symbol "("
    condition <- bExpr
    symbol ")"
    symbol "{"
    instructions <- many statementSemi
    symbol "}"
    keyword "else"
    symbol "{"
    elseInstructions <- many statementSemi
    symbol "}"
    return (IfStatement condition instructions elseInstructions )

whileStatement :: Parser Statement
whileStatement = do
    keyword "while"
    symbol "("
    condition <- bExpr
    symbol ")"
    symbol "{"
    instructions <- many statementSemi
    symbol "}"
    return (WhileStatement condition instructions )

skipStatement :: Parser Statement
skipStatement = do
    keyword "skip"
    return (Skip)

listExpr :: Parser LExp
listExpr = do
    symbol "["
    elements <- --recursive parsing
            (do
                x <- expr
                xs <- many $ do
                    comma
                    expr
                return (x:xs))
        <|> pure []

    symbol "]"

    return (ListLit elements)



main :: IO ()
main = do
    print $ runParser program "list testL := [1, true, false, [1,2,3]];"
--int test := 5; if (true) {test := 10;} else {skip;};
--int num1 := 5003;int num2 := 3005;
