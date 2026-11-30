module Parser where

type Parse a = Parse { runParser :: String -> Maybe (a, String) }

instance Functor Parse where
  fmap f (Parse x) = Parse $ \s -> do
    (x',s') <- x s
    return (f x', s')
    
