{-# LANGUAGE ViewPatterns #-}

module RegExpParser (RegExp (..), parseRegExp) where

import Control.Applicative

data Input = Input
    { loc :: Int
    , str :: String
    }
    deriving (Show, Eq)

inputUncons :: Input -> Maybe (Char, Input)
inputUncons (Input _ []) = Nothing
inputUncons (Input loc (x : xs)) = Just (x, Input (loc + 1) xs)

inputLookup :: Input -> Maybe Char
inputLookup (Input _ []) = Nothing
inputLookup (Input _ (x : _)) = Just x

inputNull :: Input -> Bool
inputNull (Input _ xs) = null xs

data RegExp
    = -- | A character that is not in "()*|."
      Normal Char
    | -- | Any character
      Any
    | -- | Zero or more occurrences of the same regexp
      ZeroOrMore RegExp
    | -- | A choice between 2 regexps
      Or RegExp RegExp
    | -- | A sequence of regexps.
      Str [RegExp]
    deriving (Show, Eq)

newtype RegexParser a = RegexParser
    {runParser :: Input -> Maybe (Input, a)}

instance Functor RegexParser where
    fmap f (RegexParser p) =
        RegexParser $ \input -> do
            (input', x) <- p input
            return (input', f x)

instance Applicative RegexParser where
    pure x = RegexParser $ \input -> Just (input, x)
    (RegexParser p1) <*> (RegexParser p2) =
        RegexParser $ \input -> do
            (input', f) <- p1 input
            (input'', a) <- p2 input'
            return (input'', f a)

instance Alternative RegexParser where
    empty = RegexParser $ const Nothing
    (RegexParser p1) <|> (RegexParser p2) =
        RegexParser $ \input -> p1 input <|> p2 input

-- parsers
newCharParser :: Char -> RegexParser Char
newCharParser ch = RegexParser f
  where
    f input@(inputUncons -> Just (y, ys))
        | y == ch = Just (ys, ch)
        | otherwise = Nothing
    f _ = Nothing

normalCharParser :: RegexParser RegExp
normalCharParser = RegexParser f
  where
    forbidden :: String
    forbidden = "()*|."
    f input@(inputUncons -> Just (y, ys))
        | y `notElem` forbidden = Just (ys, Normal y)
        | otherwise = Nothing
    f _ = Nothing

anyCharParser :: RegexParser RegExp
anyCharParser = Any <$ newCharParser '.'

atomParser :: RegexParser RegExp
atomParser = groupParser <|> normalCharParser <|> anyCharParser

zeroOrManyParser :: RegexParser RegExp
zeroOrManyParser = RegexParser $ \input -> do
    (rest, re) <- runParser atomParser input
    case inputLookup rest of
        Just '*' -> do
            (rest', _) <- runParser (newCharParser '*') rest
            Just (rest', ZeroOrMore re)
        _ -> Just (rest, re)

stringParser :: RegexParser RegExp
stringParser = collapse <$> some zeroOrManyParser
  where
    collapse :: [RegExp] -> RegExp
    collapse [x] = x
    collapse xs = Str xs

orParser :: RegexParser RegExp
orParser = RegexParser $ \input -> do
    (rest, re) <- runParser stringParser input
    parseOrTail rest re
  where
    parseOrTail :: Input -> RegExp -> Maybe (Input, RegExp)
    parseOrTail rest acc =
        case inputLookup rest of
            Just '|' -> do
                (rest', _) <- runParser (newCharParser '|') rest
                (rest'', re') <- runParser stringParser rest'
                parseOrTail rest'' (Or acc re')
            _ -> Just (rest, acc)

groupParser :: RegexParser RegExp
groupParser = newCharParser '(' *> orParser <* newCharParser ')'

regexParser :: RegexParser RegExp
regexParser = orParser

parseRegExp :: String -> Maybe RegExp
parseRegExp str =
    case runParser regexParser (Input 0 str) of
        Just (rest, re) | inputNull rest -> Just re
        _ -> Nothing
