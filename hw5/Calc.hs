{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# OPTIONS_GHC -Wall #-}

module Calc where

import Data.Map qualified as M
import ExprT
import Parser (parseExp)
import StackVM qualified as S
import VarExprT qualified as V

-- ex1
eval :: ExprT -> Integer
eval expr = case expr of
  Lit x -> x
  Add e1 e2 -> eval e1 + eval e2
  Mul e1 e2 -> eval e1 * eval e2

-- ex2
evalStr :: String -> Maybe Integer
evalStr str = case parseExp Lit Add Mul str of
  Just x -> Just $ eval x
  Nothing -> Nothing

-- ex3
class Expr a where
  lit :: Integer -> a
  add, mul :: a -> a -> a

instance Expr ExprT where
  lit = Lit
  add = Add
  mul = Mul

-- ex4
newtype MinMax = MinMax Integer deriving (Eq, Show)

newtype Mod7 = Mod7 Integer deriving (Eq, Show)

extractMM :: MinMax -> Integer
extractMM (MinMax i) = i

extractSat :: Mod7 -> Integer
extractSat (Mod7 i) = i

instance Expr Integer where
  lit = id
  add = (+)
  mul = (*)

instance Expr Bool where
  lit = (> 0)
  add = (||)
  mul = (&&)

instance Expr MinMax where
  lit = MinMax
  add a b = lit $ min (extractMM a) (extractMM b)
  mul a b = lit $ max (extractMM a) (extractMM b)

instance Expr Mod7 where
  lit = Mod7 . (`mod` 7)
  add a b = lit $ mod (extractSat a + extractSat b) 7
  mul a b = lit $ mod (extractSat a * extractSat b) 7

testExp :: (Expr a) => Maybe a
testExp = parseExp lit add mul "(3 * -4) + 5"

testInteger :: Maybe Integer
testInteger = testExp :: Maybe Integer

testBool :: Maybe Bool
testBool = testExp :: Maybe Bool

testMM :: Maybe MinMax
testMM = testExp :: Maybe MinMax

testSat :: Maybe Mod7
testSat = testExp :: Maybe Mod7

-- ex5

instance Expr S.Program where
  lit i = [S.PushI i]
  add a b = a ++ b ++ [S.Add]
  mul a b = a ++ b ++ [S.Mul]

compile :: String -> Maybe S.Program
compile = parseExp lit add mul

-- tester using stackVM and compile
testCpu :: String -> Either String S.StackVal
testCpu str = case compile str of
  Just p -> S.stackVM p
  Nothing -> S.stackVM []

-- ex6
class HasVars a where
  var :: String -> a

instance Expr V.VarExprT where
  lit = V.Lit
  add = V.Add
  mul = V.Mul

instance HasVars V.VarExprT where
  var = V.Var

instance HasVars (M.Map String Integer -> Maybe Integer) where
  var = M.lookup

-- the do block is used in mul; it is the same as doing the nested cases
instance Expr (M.Map String Integer -> Maybe Integer) where
  lit a _ = Just a
  add a b m = case a m of
    Just x -> case b m of
      Just y -> Just (x + y)
      Nothing -> Nothing
    Nothing -> Nothing

  mul a b m = do
    x <- a m
    y <- b m
    Just (x + y)

withVars ::
  [(String, Integer)] ->
  (M.Map String Integer -> Maybe Integer) ->
  Maybe Integer
withVars vs expr = expr $ M.fromList vs