module Lazy where

-- ex1

fib :: Integer -> Integer
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

fibs1 :: [Integer]
fibs1 = [fib n | n <- [0..]]

-- ex2

fibs2 :: [Integer]
fibs2 = [0, 1] ++ zipWith (+) fibs2 (tail fibs2)

-- ex3
-- Stream type

data Stream a = Cons a (Stream a)

streamToList :: Stream a -> [a]
streamToList (Cons elem s) = elem : streamToList s

-- show of Stream a only shows first 20 elems
instance Show a => Show (Stream a) where
  show s = show $ take 100 $ streamToList s

-- ex4

streamRepeat :: a -> Stream a
streamRepeat x = Cons x (streamRepeat x)

streamMap :: (a -> b) -> Stream a -> Stream b
streamMap f (Cons x xs) = Cons (f x) (streamMap f xs)

streamFromSeed :: (a -> a) -> a -> Stream a
streamFromSeed rule a = Cons a (streamFromSeed rule (rule a))

-- ex5
nats :: Stream Integer
nats = streamFromSeed (+1) 1

interleaveStream :: Stream a -> Stream a -> Stream a
interleaveStream (Cons x xs) (Cons y ys) = Cons x (Cons y (interleaveStream xs ys))

-- ruler(n) = 0 if n is odd
--          | ruler(n/2) + 1 otherwise
ruler :: Stream Integer
ruler = Cons 0 (interleaveStream (streamMap (+1) ruler) (streamRepeat 0))