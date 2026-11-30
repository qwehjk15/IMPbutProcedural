module Parser where

type Parse a = Parse { runParser :: String -> Maybe (a, String) }

instance Functor Parse where
  fmap f (Parse x) = Parse $ \s -> do
    (x',s') <- x s
    return (f x', s')
    
instance Applicative Parser where
  pure x = Parse $ \s -> Just (x,s)

  (Parser f) <*> (Parse x) = Parse $ \s -> do
    (f', s1) <- 
