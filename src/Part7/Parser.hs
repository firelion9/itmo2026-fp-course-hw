module Part7.Parser where
import Control.Applicative (Alternative(..))
import Util (notImplementedYet)

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
  fmap f p = Parser $ \s -> do 
    (tail, res) <- runParser p s
    return (tail, f res)

instance Applicative Parser where
  pure x = Parser $ \s -> Right (s, x)
  (<*>) pf pa = Parser $ \s -> do 
    (s, f) <- runParser pf s
    (s, a) <- runParser pa s
    return (s, f a)

instance Alternative Parser where
  (<|>) pa pb = Parser $ \s ->
    case (runParser pa s, runParser pb s) of
    (a@(Right _), _) -> a
    (Left _, b) -> b

  empty = Parser $ const $ Left "empty"

instance Monad Parser where
  (>>=) a f = Parser $ \s -> case runParser a s of 
    Left s -> Left s
    Right (s, x) -> runParser (f x) s

instance MonadFail Parser where
  fail = Parser . const . Left

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP = Parser $ \s -> case s of
  "" -> Right ("", ())
  s  -> Left $ "expected EOF, but got `" ++ s ++ "`"

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c = Parser $ \s -> case s of
  (x:tail) | x == c -> Right (tail, ()) 
  s                 -> Left $ "expected " ++ [c] ++ ", but got `" ++ s ++ "`"

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP = Parser $ \s -> case s of
  (x:tail) -> Right (tail, x) 
  s        -> Left $ "expected a char, but got EOF"

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP s = (fmap (const ()) $ traverse charP s) <|>
              (Parser $ \str -> Left $ "Expected `" ++ s ++ "`, but got `" ++ str ++ "`")

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = sepBy1 p sepP <|> pure []

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = do
  a <- p
  tail <- (sepP >> sepBy p sepP) <|> pure []
  return $ a:tail

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def p = p <|> return def
