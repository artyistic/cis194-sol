{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- ex3
module Scrabble where

import Data.Array
import Data.Char (GeneralCategory (UppercaseLetter), generalCategory, ord, toUpper)
import Data.Monoid

newtype Score = Score Int
  deriving (Eq, Ord, Show, Num)

getSize :: Score -> Int
getSize (Score i) = i

instance Semigroup Score where
  (<>) = (+)

instance Monoid Score where
  mempty = Score 0


score :: Char -> Score
score c = case generalCategory upC of
  UppercaseLetter -> Score $ scrabbleScores ! (ord upC - unicodeA)
  _ -> 0
  where
    upC = toUpper c
    unicodeA = ord 'A'

scoreString :: String -> Score
scoreString = foldr ((+) . score) mempty

scrabbleScores = array (0, 25) $ zip [0 .. 25] pts
  where
    pts = [1, 3, 3, 2, 1, 4, 2, 4, 1, 8, 5, 1, 3, 1, 1, 3, 10, 1, 1, 1, 1, 4, 4, 8, 4, 10] -- scrabble points for each letter
