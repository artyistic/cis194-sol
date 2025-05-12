{-# OPTIONS_GHC -Wall #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Party where

import Employee

-- ex1
{- 
glCons should simply add the new Employee and add their fun
score without doing any kind of checks. -}
glCons :: Employee -> GuestList -> GuestList
glCons e (GL empL f) =  GL (e:empL) (f + empFun e)

-- To make GuestList a monoid
instance Semigroup GuestList where
  (<>) a (GL empL _) = foldr glCons a empL -- fold the second GL into a for a combined GL

instance Monoid GuestList where
  mempty = GL [] 0

moreFun :: GuestList -> GuestList -> GuestList
moreFun = max