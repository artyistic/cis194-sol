{-# OPTIONS_GHC -Wall #-}
module Calc where

import ExprT
eval :: ExprT -> Integer
eval expr = case expr of
  Lit x -> x
  Add e1 e2 -> eval e1 + eval e2
  Mul e1 e2 -> eval e1 * eval e2
