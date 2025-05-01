{-# OPTIONS_GHC -Wall #-}

module Excercises where
import Data.List
-- ex.1 Turning functions into wholemeal programming

fun1 :: [Integer] -> Integer
fun1 [] = 1
fun1 (x : xs)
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
fun2' num = sum $ filter even (takeWhile (> 1) $ iterate (\n -> if even n then n `div` 2 else 3 * n + 1) num)

-- ex.2 tree
data Tree a
  = Leaf
  | Node Integer (Tree a) a (Tree a)
  deriving (Show, Eq)

foldTree :: [a] -> Tree a
foldTree = foldr insertNode Leaf

insertNode :: a -> Tree a -> Tree a
insertNode new Leaf = Node 0 Leaf new Leaf
insertNode new (Node h l n r)
  | height l > height r = Node h l n (insertNode new r)
  | height r > height l = Node h (insertNode new l) n r
  | otherwise = Node (height (insertNode new l) + 1) (insertNode new l) n r

height :: Tree a -> Integer
height Leaf = -1 -- -1 so Leaf get chosen first
height (Node h _ _ _) = h

-- ex.3
xor :: [Bool] -> Bool
xor = foldr (\a b -> not (a && b) && (a || b)) False

map' :: (a -> b) -> [a] -> [b]
-- map' f = foldr (\x y -> f x : y) []
map' f = foldr ((:) . f) []

-- ex.4
-- sieve of Sundaram
-- really really naive approach
-- n can be sqrt n really
-- and the culling part is inefficient, but expressive!
culled :: Integer -> [Integer]
culled n = [i + j + 2 * i * j | i <- [1..n], j <- [1..n] , i <= j, i + j + 2 * i * j <= n]
primes :: Integer -> [Integer]
primes = map (\i -> 2 * i + 1) . (\n -> [1..n] \\ culled n)

