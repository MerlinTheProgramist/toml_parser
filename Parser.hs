{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use replicateM" #-}
-- {-# LANGUAGE ViewPatterns #-}
module Parser where
import Data.Char hiding (Space)

import Data.Map (Map)
import qualified Data.Map as Map

import Data.List (intersperse, intercalate, stripPrefix)

import Control.Applicative (Alternative, empty, (<|>), many, Applicative (liftA2), some)

import Control.Monad (void, liftM2)

import Numeric (readHex)

data TomlValue = TomlString String 
               | TomlInteger Int
               | TomlFloat Float 
               | TomlBoolean Bool
               | TomlArray [TomlValue]
               | TomlTable (Map String TomlValue)
               | TomlInlineTable (Map String TomlValue)
              deriving (Eq{- , Show -})

type TomlNamedValue = (String, TomlValue)

-- {- 
instance Show TomlValue where 
  show (TomlString str) = "\"" ++ str ++ "\""
  show (TomlInteger x) = show x
  show (TomlFloat x) = show x
  show (TomlBoolean x) = show x
  show (TomlArray arr) = if all (\case TomlTable _ -> True; _->False;) arr then 
      "[" 
    else 
      "[" ++ intercalate ", " (map show arr) ++ "]"
  show (TomlTable m) = intercalate "\n" (map showTomlNamedValue (Map.toList m)) 
  show (TomlInlineTable m) = "{" ++ intercalate ", " (map (\(k,v) -> k ++ " = " ++ show v ) (Map.toList m)) ++ "}\n" 
-- -}

showTomlNamedValue (name, TomlTable m) = "["++name++"]\n\t"++ intercalate "\n\t" (map showTomlNamedValue (Map.toList m))
showTomlNamedValue (name, TomlArray arr) = 
    if all (\case TomlTable _ -> True; _->False;) arr then 
      "[["++name++"]]\n" ++ intercalate ("\n[["++name++"]]\n") (map show arr)
    else 
      name ++ " = [" ++ intercalate ", " (map show arr) ++ "]"
showTomlNamedValue (name, value) = name ++ " = " ++ show value

data ParserError = ParserError {parserErrorLineNum :: Int, message :: String} 
                 | ParserNothingError 
                 deriving (Show)

newtype Parser a = Parser { 
  runParser :: String -> Either ParserError (String, a)
}

instance Functor Parser where 
  fmap f (Parser p) = Parser $ \input -> do
                                (input,x) <- p input
                                Right (input, f x) 

instance Applicative Parser where 
  pure a = Parser $ \input -> Right (input, a)
  -- parser chainning 
  (Parser p1) <*> (Parser p2) = Parser $ \input -> do
                                  (input', f) <- p1 input 
                                  (input'', a) <- p2 input'
                                  Right (input'', f a)

instance Alternative Parser where 
  empty = Parser $ \_ -> Left ParserNothingError
  (Parser p1) <|> (Parser p2) = 
    Parser $ \input -> p1 input <> p2 input

-- instance Concatable Parser where
-- (++) :: Parser [a] -> Parser [a] -> Parser [a]
-- (++) (Parser p1) (Parser p2) = Parser $ \input -> do
--                                (input', xs) <- p1 input
--                                (input'', xs') <- p2 input'
--                                (input'', xs ++ xs')
-- instance Semigroup Parser where 
  -- (Parser p1) <> (Parser p2) = Parser $ \input -> Right _a

-- parse single Char x
charP :: Char -> Parser Char 
charP x = Parser f 
  where 
    f input = 
      case input of
        y:ys | y==x -> Right (ys, x)
        _ -> Left ParserNothingError

stringP :: String -> Parser String
stringP = traverse charP -- sequenceA . map charP

-- spanP :: (Char -> Bool) -> Parser String
-- spanP f = Parser $ \input -> 
--   let (token, rest) = span f input
--   in Right (rest, token)
spanP :: (Char -> Bool) -> Parser String 
spanP = many . parseIf

parseIf :: (Char -> Bool) -> Parser Char
parseIf f = 
  Parser $ \case 
    y:ys
      | f y -> Right (ys, y)
    _ -> Left ParserNothingError
  
notNullP :: Parser [a] -> Parser [a]
notNullP (Parser p) = Parser $ \input -> do
                      (input', xs) <- p input
                      if null xs then
                        Left ParserNothingError
                      else
                        Right (input', xs)

wsP :: Parser String
wsP = spanP isSpace <|> (charP '#' *> spanP (/='\n'))

sepBy :: Parser a -> Parser b -> Parser [b]
sepBy sep element = ((:) <$> element <*> many (sep *> element)) <|> pure []


tomlValueCombine :: TomlValue -> TomlValue -> TomlValue
tomlValueCombine (TomlArray a) (TomlArray b) = TomlArray (a++b)
tomlValueCombine (TomlTable a) (TomlTable b) = TomlTable (Map.unionWith tomlValueCombine a b)
-- tomlValueCombine _ _ = 
------------------------
{- Toml Types Parsers -}
------------------------

tomlBool :: Parser TomlValue
tomlBool = f <$> (stringP "true" <|> stringP "false")
  where 
    f "true"  = TomlBoolean True 
    f "false" = TomlBoolean False
    f _       = undefined -- this should never happen

tomlInteger :: Parser TomlValue 
  -- let (minus, rest) = charP "-"
tomlInteger = f <$> notNullP (spanP isDigit)
  where 
    f ds = TomlInteger $ read ds

escapeUnicodeP :: Int -> Parser Char
escapeUnicodeP n = chr . fst . head . readHex <$> sequenceA (replicate n (parseIf isHexDigit))

escapeCharP :: Parser Char 
escapeCharP = ('\b' <$ stringP "\\b") <|>
              ('\n' <$ stringP "\\n") <|>
              ('\t' <$ stringP "\\t") <|>
              ('\f' <$ stringP "\\f") <|>
              ('\r' <$ stringP "\\r") <|>
              ('\"' <$ stringP "\\\"") <|>
              ('\\' <$ stringP "\\\\") <|>
              (stringP "\\u" *> escapeUnicodeP 4) <|>
              (stringP "\\U" *> escapeUnicodeP 8)

normalCharP :: Parser Char
normalCharP = parseIf ((&&) <$> (/= '"') <*> (/= '\\'))

identityParser :: a -> Parser a
identityParser i = Parser (\s-> Right (s, i))
-- identityChrParser :: Parser Char
-- identityChrParser = Parser (\s-> Right (s,'\0'))

optionalP :: Parser () -> Parser ()
optionalP par = par <|> identityParser () -- (<|>) (spanP (const False))

escapeWhite :: Parser ()
escapeWhite = void (charP '\\' *> spanP ((&&) <$> isSpace <*> (/='\n')) *> charP '\n' *> spanP isSpace)

-- escapeChar = (<$>) replace 
--   where replace ('\\':'b':str) = '\b':replace str
--         replace ('\\':'n':str) = '\n':replace str
--         replace ('\\':'t':str) = '\t':replace str
--         replace ('\\':'f':str) = '\f':replace str
--         replace ('\\':'r':str) = '\r':replace str
--         replace ('\\':'"':str) = '"' :replace str
--         replace ('\\':'\\':str) = '\\' :replace str
--         replace ('\\':'u':a:b:c:d:str) = chr (read [a,b,c,d]) :replace str
--         replace ('\\':'U':a:b:c:d:e:f:g:h:str) = chr (read [a,b,c,d,e,f,g,h]) :replace str

stringLiteral :: Parser String 
stringLiteral = charP '"' *> many(normalCharP <|> escapeCharP) <* charP '"'

-- literalUntil :: String -> Parser String 
-- literalUntil end =  end

tomlString :: Parser TomlValue
tomlString = TomlString <$> (
                        -- multiline string
                        (stringP ['"','"','"'] *> many ((normalCharP <|> escapeCharP) <* optionalP escapeWhite) <* stringP ['"','"','"']) <|>

                        -- normal string
                        stringLiteral 
                       )
tomlArray :: Parser TomlValue
tomlArray = TomlArray <$> (charP '[' *> wsP *> elements <* wsP <* charP ']') 
  where elements = sepBy sep tomlValue
        sep = wsP *> charP ',' <* wsP

tomlInlineTable :: Parser TomlValue
tomlInlineTable = TomlInlineTable <$> (Map.fromListWith tomlValueCombine <$> 
  (charP '{' *> wsP *> sepBy (wsP *> charP ',' <* wsP) pair <* wsP <* charP '}'))
  where pair = liftA2 (,) (spanP ((&&) <$> not.isSpace <*> (/='=')) <* wsP <* charP '=' <* wsP) tomlValue 

tomlValue :: Parser TomlValue
tomlValue = foldl (<|>) empty [tomlBool,tomlInteger,tomlString,tomlArray, tomlInlineTable]

tomlNamedValue :: Parser String -> Parser TomlValue -> Parser TomlNamedValue
tomlNamedValue = liftA2 (,)

-- tomlNestedName :: Parser TomlValue

tomlArrayOfTables :: Parser TomlNamedValue
tomlArrayOfTables = tomlNamedValue 
                      (wsP *> stringP "[[" *> wsP *> spanP (liftM2 (&&) (/=']') (not.isSpace)) <* wsP <* stringP "]]" <* wsP) 
                      (TomlArray <$> ((:[]) <$> tomlTableValues)) -- tomlTableValues
                     -- (TomlTable <$> (Map.fromList <$>
                     --  sepBy (wsP *> charP ',' <* wsP)))

tomlPair :: Parser TomlNamedValue
tomlPair = tomlNamedValue (wsP *> (stringLiteral <|> spanP (liftM2 (&&) (/='=') (not.isSpace))) <* wsP <* charP '=' <* wsP) (tomlValue <* wsP)

tomlTableValues :: Parser TomlValue
tomlTableValues = TomlTable . Map.fromListWith tomlValueCombine <$> many tomlPair

-- master will be always a Table
tomlParser :: Parser TomlValue
tomlParser = TomlTable <$> (Map.fromListWith tomlValueCombine <$> many tomlLine)
  where tomlLine = 
              -- [[arrayOfTables]]
              tomlArrayOfTables <|>
              -- [table]
              liftA2 (,) (wsP *> charP '[' *> wsP *> spanP (liftM2 (&&) (/=']') (not.isSpace) ) <* wsP <* charP ']' <* wsP) tomlTableValues <|>
              -- name = value
              tomlPair


parseFile :: FilePath -> Parser a -> IO (Either ParserError a)
parseFile fileName parser = do
  input <- readFile fileName
  return (snd <$> runParser parser input)
