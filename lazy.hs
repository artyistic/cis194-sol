{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -fno-warn-missing-methods #-}

module Lazy where

-- ex1

fib :: Integer -> Integer
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

fibs1 :: [Integer]
fibs1 = [fib n | n <- [0 ..]]

-- ex2

fibs2 :: [Integer]
fibs2 = [0, 1] ++ zipWith (+) fibs2 (tail fibs2)

-- ex3
-- Stream type

data Stream a = Cons a (Stream a)

streamToList :: Stream a -> [a]
streamToList (Cons elem s) = elem : streamToList s

-- show of Stream a only shows first 20 elems
instance (Show a) => Show (Stream a) where
  show s = show $ take 20 $ streamToList s

-- ex4

streamRepeat :: a -> Stream a
streamRepeat x = Cons x (streamRepeat x)

streamMap :: (a -> b) -> Stream a -> Stream b
streamMap f (Cons x xs) = Cons (f x) (streamMap f xs)

streamFromSeed :: (a -> a) -> a -> Stream a
streamFromSeed rule a = Cons a (streamFromSeed rule (rule a))

-- ex5
nats :: Stream Integer
nats = streamFromSeed (+ 1) 1

interleaveStream :: Stream a -> Stream a -> Stream a
interleaveStream (Cons x xs) (Cons y ys) = Cons x (Cons y (interleaveStream xs ys))

-- ruler(n) = 0 if n is odd
--          | ruler(n/2) + 1 otherwise
-- 0 is the start
-- interleaving map +1 ruler and 0 means we get 0 for odd numbers
-- for evens n, they are n / 2 + 1 since there are zeros in between
ruler :: Stream Integer
ruler = Cons 0 (interleaveStream (streamMap (+ 1) ruler) (streamRepeat 0))

-- ex6
x :: Stream Integer
x = Cons 0 (Cons 1 (streamRepeat 0))

instance Num (Stream Integer) where
  fromInteger i = Cons i (streamRepeat 0)
  negate = streamMap (* (-1))
  (+) (Cons x xs) (Cons y ys) = Cons (x + y) ((+) xs ys)
  (*) (Cons x xs) b@(Cons y ys) = Cons (x * y) (streamMap (* x) ys + xs * b)

instance Fractional (Stream Integer) where
  (/) a@(Cons x xs) b@(Cons y ys) = Cons (x `div` y) ((1 / b) * (xs - (a / b) * ys))

fib3 :: Stream Integer
fib3 = x / (1 - x - x^2)

-- ex7
-- 2x2 matrix of Integers
-- []
data Matrix = Mat Integer Integer Integer Integer deriving Show

instance Num Matrix where
  (*) (Mat a11 a12 a21 a22) (Mat b11 b12 b21 b22) = Mat (a11 * b11 + a12 * b21) (a11 * b12 + a12 * b22) (a21 * b11 + a22 * b21) (a21 * b12 + a22 * b22)

getSec :: Matrix -> Integer
getSec (Mat _ a _ _ ) = a

fib4 :: Integer -> Integer
fib4 0 = 0
fib4 n = getSec $ Mat 1 1 1 0 ^ n