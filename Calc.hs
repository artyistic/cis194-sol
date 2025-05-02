{-# OPTIONS_GHC -Wall #-}
module Calc where

import ExprT
import Parser (parseExp)

eval :: ExprT -> Integer
eval expr = case expr of
  Lit x -> x
  Add e1 e2 -> eval e1 + eval e2
  Mul e1 e2 -> eval e1 * eval e2

evalStr :: String -> Maybe Integer
evalStr str = case parseExp Lit Add Mul str of
  Just x -> Just $ eval x
  Nothing -> Nothing

class Expr a where
  lit :: Integer -> a
  add, mul :: a -> a -> a

instance Expr ExprT where
  lit = Lit
  add = Add
  mul = Mul
