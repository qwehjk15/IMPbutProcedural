module Parser where
/* Taken from https://www.youtube.com/watch?v=LeoDCiu_GB0 */
type Parse a = Parse { runParser :: String -> Maybe (a, String) }

instance Functor Parse where
  fmap f (Parse x) = Parse $ \s -> do
    (x',s') <- x s
    return (f x', s')
    
instance Applicative Parser where
  pure x = Parse $ \s -> Just (x,s)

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
/* Used AI for this */
