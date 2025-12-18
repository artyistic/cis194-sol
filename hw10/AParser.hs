{- CIS 194 HW 10
   due Monday, 1 April
-}
{-# OPTIONS_GHC -Wall #-}
module AParser where

import Control.Applicative
import Data.Char

-- A parser for a value of type a is a function which takes a String
-- represnting the input to be parsed, and succeeds or fails; if it
-- succeeds, it returns the parsed value along with the remainder of
-- the input.
newtype Parser a = Parser {runParser :: String -> Maybe (a, String)}

-- For example, 'satisfy' takes a predicate on Char, and constructs a
-- parser which succeeds only if it sees a Char that satisfies the
-- predicate (which it then returns).  If it encounters a Char that
-- does not satisfy the predicate (or an empty input), it fails.
satisfy :: (Char -> Bool) -> Parser Char
satisfy p = Parser f
  where
    f [] = Nothing -- fail on the empty input
    f (x : xs) -- check if x satisfies the predicate
    -- if so, return x along with the remainder
    -- of the input (that is, xs)
      | p x = Just (x, xs)
      | otherwise = Nothing -- otherwise, fail

-- Using satisfy, we can define the parser 'char c' which expects to
-- see exactly the character c, and fails otherwise.
char :: Char -> Parser Char
char c = satisfy (== c)

{- For example:

\*Parser> runParser (satisfy isUpper) "ABC"
Just ('A',"BC")
\*Parser> runParser (satisfy isUpper) "abc"
Nothing
\*Parser> runParser (char 'x') "xyz"
Just ('x',"yz")

-}

-- For convenience, we've also provided a parser for positive
-- integers.
posInt :: Parser Integer
posInt = Parser f
  where
    f xs
      | null ns = Nothing
      | otherwise = Just (read ns, rest)
      where
        (ns, rest) = span isDigit xs

------------------------------------------------------------
-- Your code goes below here
------------------------------------------------------------

-- ex1
first :: (a -> b) -> (a, c) -> (b, c)
first f (a, c) = (f a, c)

instance Functor Parser where
  -- first g :: (a, c) -> (b, c)
  -- pure (first g) :: Maybe ((a, c) -> (b, c))
  -- pure (first g) <*> :: Maybe (a, c) -> Maybe (b, c)

  -- runParser (fmap (\x -> toUpper x) (satisfy isLower)) "aBC"
  -- this evaluates to Just ('A', "BC"), a simple example on fmapping Parsers
  -- fmap g (Parser f) = Parser ((.) (pure (first g) <*>) f)
  fmap g (Parser f) = Parser (test . f)
    where
      test = (first g `fmap`)

-- another version of the same function, this time we are fmapping the function first g
-- , which transform the first element of a tuple on the "result" of f with the help of
-- (.), function composition

-- ex2
instance Applicative Parser where
  pure a = Parser f
    where
      f str = Just (a, str)

  -- i wrote this
  -- (<*>) (Parser f) pa = Parser (pipe pa . f)
  --   where
  --     pipe :: Parser a -> Maybe (a -> b, String) -> Maybe (b, String)
  --     pipe _ Nothing = Nothing
  --     pipe (Parser g) (Just (h, str)) = first h <$> g str
  -- OR
  p1 <*> p2 = Parser p
    where
      p str = case runParser p1 str of
        Nothing -> Nothing
        Just (f, s) -> runParser (fmap f p2) s

-- ex3
abParser :: Parser (Char, Char)
abParser = combine <$> aParser <*> bParser
  where
    combine = (,)
    aParser = char 'a'
    bParser = char 'b'

abParser_ :: Parser ()
abParser_ = combine <$> aParser <*> bParser
  where
    combine _ _ = ()
    aParser = char 'a'
    bParser = char 'b'

intPair :: Parser [Integer]
intPair = combine <$> posInt <*> space <*> posInt
  where
    combine a _ c = [a, c]
    space = char ' '

instance Alternative Parser where
  empty = Parser (const Nothing)

  p1 <|> p2 = Parser p
    where
      p str = runParser p1 str <|> runParser p2 str

intOrUppercase :: Parser ()
-- since alternative only works with Parsers of the same type
intOrUppercase = (combine <$> posInt) <|> (combine <$> satisfy isUpper)
  where
    combine _ = ()