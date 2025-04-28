{-# OPTIONS_GHC -Wall #-}

module Excercises where

-- ex.1 Turning functions into wholemeal programming

fun1 :: [Integer] -> Integer
fun1 [] = 1
fun1 (x:xs)
  | even x = (x - 2) * fun1 xs
  | otherwise = fun1 xs

-- filter for evens, then apply minus 2 and multiply with foldr, where initial value is 1 so fun1' [] = 1
fun1' :: [Integer] -> Integer
fun1' = foldr ((*) . subtract 2) 1 . filter even

-- collatz sum of evens
fun2 :: Integer -> Integer
fun2 1 = 0
fun2 n
  | even n = n + fun2 (n `div` 2)
  | otherwise = fun2 (3 * n + 1)

-- iterate applies collatz rule on initial value till inf
-- takeWhile ends the seq, and we get the whole sequence of collatz except 1
-- filter even and sum it up
-- and [and [fun2 n == fun2' n | n <- [1..100000]] checker, tried up to 100000
fun2' :: Integer -> Integer
fun2' num = sum $ filter even (takeWhile (>1) $ iterate (\n -> if even n then n `div` 2 else 3 * n + 1) num)