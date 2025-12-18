{-# OPTIONS_GHC -Wall #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Party where

import Employee
import Data.Tree
import Data.List ( sort )

-- ex1
{- 
glCons should simply add the new Employee and add their fun
score without doing any kind of checks. -}
glCons :: Employee -> GuestList -> GuestList
glCons e (GL empL f) =  GL (e:empL) (f + empFun e)

-- To make GuestList a monoid
instance Semigroup GuestList where
  (<>) (GL l1 f1) (GL l2 f2) = GL (l1 ++ l2) (f1 + f2)

instance Monoid GuestList where
  mempty = GL [] 0

moreFun :: GuestList -> GuestList -> GuestList
moreFun = max

-- ex2
treeFold :: (a -> [b] -> b) -> Tree a -> b
treeFold f (Node a al) = f a (map (treeFold f) al)

-- ex3 only immediate bosses causes troubles
nextLevel :: Employee -> [(GuestList, GuestList)] -> (GuestList, GuestList)
nextLevel boss gls = (glCons boss (foldMap snd gls), foldMap fst gls)

-- ex4
maxFun :: Tree Employee -> GuestList
maxFun = uncurry moreFun . treeFold nextLevel

-- ex5
formatGL :: GuestList -> String
formatGL (GL emps funV) = "Total fun: " ++ show funV ++ "\n" ++ unlines (sort (map empName emps))

main :: IO()
main = readFile "./company.txt" >>= putStr . formatGL . maxFun . read