module Part7.Parser where
import Control.Applicative (Alternative(..))
-- import Util (notImplementedYet)

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
  fmap f p = Parser $ \s -> do
    (rest, x) <- runParser p s
    return (rest, f x)

instance Applicative Parser where
  pure x = Parser $ \s -> Right (s, x)
  pf <*> px = Parser $ \s -> do
    (s1, f) <- runParser pf s
    (s2, x) <- runParser px s1
    return (s2, f x)

instance Alternative Parser where
  empty = Parser $ \_ -> Left ""
  p <|> q = Parser $ \s ->
    case runParser p s of
      Right x -> Right x
      Left msg -> case runParser q s of
        Left "" -> Left msg
        result -> result

instance Monad Parser where
  p >>= f = Parser $ \s -> do
    (rest, x) <- runParser p s
    runParser (f x) rest

instance MonadFail Parser where
  fail msg = Parser $ \_ -> Left msg

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser $ \s ->
  case s of
    [] -> Right ("", ())
    x:_ -> Left ("Unexpected character: " ++ show x)

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c = do
  x <- anyCharP
  if x == c then return () else fail ("Expected " ++ show c)

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser $ \s ->
  case s of
    [] -> Left "Unexpected end of input"
    x:xs -> Right (xs, x)

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP [] = return ()
stringP (x:xs) = do
  charP x
  stringP xs

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = optional [] (sepBy1 p sepP)

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = do
  x <- p
  xs <- many (sepP *> p)
  return (x:xs)

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def p = p <|> pure def
