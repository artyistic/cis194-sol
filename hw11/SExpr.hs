{- CIS 194 HW 11
   due Monday, 8 April
-}
{-# OPTIONS_GHC -Wall #-}
module SExpr where

import AParser
import Control.Applicative
import Data.Char (isSpace, isAlphaNum, isAlpha)

------------------------------------------------------------
--  1. Parsing repetitions
------------------------------------------------------------

zeroOrMore :: Parser a -> Parser [a]
zeroOrMore p = oneOrMore p <|> pure []

oneOrMore :: Parser a -> Parser [a]
oneOrMore p = liftA2 (:) p (zeroOrMore p)

------------------------------------------------------------
--  2. Utilities
------------------------------------------------------------

spaces :: Parser String
spaces = zeroOrMore $ satisfy isSpace

ident :: Parser String
ident = liftA2 (:) (satisfy isAlpha) (zeroOrMore $ satisfy isAlphaNum)

------------------------------------------------------------
--  3. Parsing S-expressions
------------------------------------------------------------

-- An "identifier" is represented as just a String; however, only
-- those Strings consisting of a letter followed by any number of
-- letters and digits are valid identifiers.
type Ident = String

-- An "atom" is either an integer value or an identifier.
data Atom = N Integer | I Ident
  deriving Show

-- An S-expression is either an atom, or a list of S-expressions.
data SExpr = A Atom
           | Comb [SExpr]
  deriving Show

parseAtom :: Parser Atom
parseAtom = N <$> posInt <|> I <$> ident

parseSExpr :: Parser SExpr
parseSExpr = spaces *> ((A <$> parseAtom) <|>
                (Comb <$> listParseSExpr)) <* spaces
                  where listParseSExpr = char '(' *> oneOrMore parseSExpr <* char ')'
                  -- important part is the need to nest oneOrMore inside of the parens

testCases :: [String]
testCases = ["5", "foo3", "(bar (foo) 3 5 874)", "(((lambda x (lambda y (plus x y))) 3) 5)", "( lots of ( spaces in ) this ( one ) )"]

{- 
putStr $ unlines [show $ runParser parseSExpr str | str <- test]
prints the results in new lines, (putStr required only ghci)
my results

Just (A (N 5),"")
Just (A (I "foo3"),"")
Just (Comb [A (I "bar"),Comb [A (I "foo")],A (N 3),A (N 5),A (N 874)],"")
Just (Comb [Comb [Comb [A (I "lambda"),A (I "x"),Comb [A (I "lambda"),A (I "y"),Comb [A (I "plus"),A (I "x"),A (I "y")]]],A (N 3)],A (N 5)],"")
Just (Comb [A (I "lots"),A (I "of"),Comb [A (I "spaces"),A (I "in")],A (I "this"),Comb [A (I "one")]],"")
-}