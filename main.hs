module Main where

import Control.Applicative (Alternative (..))
import Control.Monad (guard, replicateM)
import Data.Char (chr, digitToInt, isDigit, isHexDigit)
import Data.List (intercalate)
import Numeric (showHex)


data JsonValue
  = JsonNull
  | JsonBool Bool
  | JsonInt Integer
  | JsonDouble Double
  | JsonString String
  | JsonArray [JsonValue]
  | JsonObject [(String, JsonValue)]
  deriving (Show, Eq)


newtype Parser a = Parser
  { runParser :: String -> Maybe (String, a)
  }

instance Functor Parser where
  fmap f (Parser p) = Parser $ \input -> do
    (rest, value) <- p input
    Just (rest, f value)

instance Applicative Parser where
  pure value = Parser $ \input -> Just (input, value)

  Parser p1 <*> Parser p2 = Parser $ \input -> do
    (rest, f) <- p1 input
    (finalRest, value) <- p2 rest
    Just (finalRest, f value)

instance Monad Parser where
  Parser p >>= f = Parser $ \input -> do
    (rest, value) <- p input
    runParser (f value) rest

instance Alternative Parser where
  empty = Parser $ const Nothing

  Parser p1 <|> Parser p2 = Parser $ \input ->
    p1 input <|> p2 input

charP :: Char -> Parser Char
charP expected = satisfyP (== expected)

stringP :: String -> Parser String
stringP = traverse charP

satisfyP :: (Char -> Bool) -> Parser Char
satisfyP predicate = Parser $ \input ->
  case input of
    c : rest | predicate c -> Just (rest, c)
    _ -> Nothing

spanP :: (Char -> Bool) -> Parser String
spanP predicate = Parser $ \input ->
  let (matched, rest) = span predicate input
   in Just (rest, matched)

manyP :: Parser a -> Parser [a]
manyP parser = someP parser <|> pure []

someP :: Parser a -> Parser [a]
someP parser = (:) <$> parser <*> manyP parser

ws :: Parser ()
ws = () <$ spanP (`elem` " \t\n\r")

sepBy :: Parser a -> Parser sep -> Parser [a]
sepBy element separator =
  ((:) <$> element <*> manyP (separator *> element))
    <|> pure []


jsonNull :: Parser JsonValue
jsonNull = JsonNull <$ stringP "null"

jsonBool :: Parser JsonValue
jsonBool =
  (JsonBool True <$ stringP "true")
    <|> (JsonBool False <$ stringP "false")


jsonNumber :: Parser JsonValue
jsonNumber = do
  sign <- optionalP (charP '-')
  int <- integerDigits
  frac <- optionalP fraction
  expo <- optionalP exponentPart
  let intText = maybe "" (: []) sign ++ int
  pure $ case (frac, expo) of
    (Nothing, Nothing) -> JsonInt (read intText)
    _ ->
      JsonDouble . read $
        intText ++ maybe "" id frac ++ maybe "" id expo
  where
    integerDigits =
      ((: []) <$> charP '0')
        <|> ((:) <$> satisfyP (\c -> isDigit c && c /= '0')
                 <*> manyP (satisfyP isDigit))

    fraction = (:) <$> charP '.' <*> someP (satisfyP isDigit)

    exponentPart = do
      e <- satisfyP (`elem` "eE")
      s <- optionalP (satisfyP (`elem` "+-"))
      ds <- someP (satisfyP isDigit)
      -- normalise to something Haskell's `read` accepts
      pure (e : maybe "" (: []) s ++ ds)

optionalP :: Parser a -> Parser (Maybe a)
optionalP p = (Just <$> p) <|> pure Nothing


stringLiteral :: Parser String
stringLiteral =
  charP '"' *> manyP stringChar <* charP '"'

stringChar :: Parser Char
stringChar = normalChar <|> escape
  where
    normalChar = satisfyP (\c -> c /= '"' && c /= '\\' && c >= ' ')

escape :: Parser Char
escape = charP '\\' *> (simpleEscape <|> unicodeEscape)
  where
    simpleEscape =
          ('"'  <$ charP '"')
      <|> ('\\' <$ charP '\\')
      <|> ('/'  <$ charP '/')
      <|> ('\b' <$ charP 'b')
      <|> ('\f' <$ charP 'f')
      <|> ('\n' <$ charP 'n')
      <|> ('\r' <$ charP 'r')
      <|> ('\t' <$ charP 't')

unicodeEscape :: Parser Char
unicodeEscape = do
  _ <- charP 'u'
  hi <- hex4
  if hi >= 0xD800 && hi <= 0xDBFF
    then do
      -- high surrogate: must be followed by \uDC00..\uDFFF
      _ <- stringP "\\u"
      lo <- hex4
      guard (lo >= 0xDC00 && lo <= 0xDFFF)
      pure . chr $ 0x10000 + (hi - 0xD800) * 0x400 + (lo - 0xDC00)
    else do
      guard (hi < 0xDC00 || hi > 0xDFFF) -- lone low surrogate is invalid
      pure (chr hi)

hex4 :: Parser Int
hex4 = foldl (\acc d -> acc * 16 + digitToInt d) 0
         <$> replicateM 4 (satisfyP isHexDigit)

jsonString :: Parser JsonValue
jsonString = JsonString <$> stringLiteral


jsonArray :: Parser JsonValue
jsonArray =
  JsonArray <$> (charP '[' *> ws *> values <* ws <* charP ']')
  where
    values = sepBy jsonValue (ws *> charP ',' <* ws)

jsonObject :: Parser JsonValue
jsonObject =
  JsonObject <$> (charP '{' *> ws *> pairs <* ws <* charP '}')
  where
    pair = do
      key <- stringLiteral
      ws *> charP ':' *> ws
      value <- jsonValue
      pure (key, value)

    pairs = sepBy pair (ws *> charP ',' <* ws)

jsonValue :: Parser JsonValue
jsonValue =
      jsonNull
  <|> jsonBool
  <|> jsonNumber
  <|> jsonString
  <|> jsonArray
  <|> jsonObject

parseJson :: String -> Maybe JsonValue
parseJson input = do
  (rest, value) <- runParser (ws *> jsonValue <* ws) input
  if null rest then Just value else Nothing


renderString :: String -> String
renderString s = "\"" ++ concatMap esc s ++ "\""
  where
    esc '"'  = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc '\b' = "\\b"
    esc '\f' = "\\f"
    esc c
      | c < ' ' = "\\u" ++ replicate (4 - length h) '0' ++ h
      | otherwise = [c]
      where h = showHex (fromEnum c) ""

render :: JsonValue -> String
render JsonNull = "null"
render (JsonBool b) = if b then "true" else "false"
render (JsonInt n) = show n
render (JsonDouble d) = show d
render (JsonString s) = renderString s
render (JsonArray xs) = "[" ++ intercalate "," (map render xs) ++ "]"
render (JsonObject kvs) =
  "{" ++ intercalate "," [renderString k ++ ":" ++ render v | (k, v) <- kvs] ++ "}"

pretty :: JsonValue -> String
pretty = go 0
  where
    ind n = replicate (2 * n) ' '
    go _ (JsonArray []) = "[]"
    go _ (JsonObject []) = "{}"
    go n (JsonArray xs) =
      "[\n" ++ intercalate ",\n" [ind (n + 1) ++ go (n + 1) x | x <- xs]
        ++ "\n" ++ ind n ++ "]"
    go n (JsonObject kvs) =
      "{\n"
        ++ intercalate ",\n"
             [ind (n + 1) ++ renderString k ++ ": " ++ go (n + 1) v | (k, v) <- kvs]
        ++ "\n" ++ ind n ++ "}"
    go _ v = render v

demo :: String -> IO ()
demo input = case parseJson input of
  Just v -> putStrLn (pretty v)
  Nothing -> putStrLn "Invalid JSON"

main :: IO ()
main = do
  input <- getContents
  case parseJson input of
    Just value -> putStrLn (pretty value)
    Nothing -> putStrLn "Invalid JSON"
