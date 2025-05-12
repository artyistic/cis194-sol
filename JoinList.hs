{-# OPTIONS_GHC -Wall #-}
{-# LANGUAGE FlexibleInstances, TypeSynonymInstances #-}
module JoinList where

import Sized
import Scrabble
import Editor (runEditor, editor)
import Buffer

data JoinList m a
  = Empty
  | Single m a
  | Append m (JoinList m a) (JoinList m a)
  deriving (Eq, Show)

jlFold :: b -> (m -> a -> b) -> (m -> b -> b -> b) -> JoinList m a -> b
jlFold e _ _ Empty = e
jlFold _ f _ (Single m a) = f m a
jlFold e f g (Append m l r) = g m (jlFold e f g l) (jlFold e f g r)

-- ex1
tag :: (Monoid m) => JoinList m a -> m
tag Empty = mempty
tag (Single m _) = m
tag (Append m _ _) = m

(+++) :: (Monoid m) => JoinList m a -> JoinList m a -> JoinList m a
a +++ b = Append (tag a <> tag b) a b

-- ex2
{-
just practicing fold
should be same as
jlToList :: JoinList m a -> [a]
jlToList Empty = []
jlToList (Single _ a) = [a]
jlToList (Append _ l1 l2) = jlToList l1 ++ jlToList l2
 -}

jlToList :: JoinList m a -> [a]
jlToList = jlFold [] (\_ a -> [a]) (\_ l r -> l ++ r)

(!!?) :: [a] -> Int -> Maybe a
[] !!? _ = Nothing
_ !!? i | i < 0 = Nothing
(x : _) !!? 0 = Just x
(_ : xs) !!? i = xs !!? (i - 1)

-- test case
-- Append (Size 4)
--   (Append (Size 3)
--     (Single (Size 1) 'y')
--     (Append (Size 2)
--       (Single (Size 1) 'e')
--       (Single (Size 1) 'a')))
--   (Single (Size 1) 'h')
yeah :: JoinList Size Char
yeah = Append (Size 4) (Append (Size 3) (Single (Size 1) 'y') (Append (Size 2) (Single (Size 1) 'e') (Single (Size 1) 'a'))) (Single (Size 1) 'h')

-- ex2.1
indexJ :: (Sized b, Monoid b) => Int -> JoinList b a -> Maybe a
indexJ i jl
  -- index i bound matching
  | i < 0 = Nothing 
  | i >= getSize (size $ tag jl) = Nothing
  -- recursive defn
  | otherwise = case jl of
      Single _ a -> if i == 0 then Just a else Nothing
      Append _ l r ->
        let leftTreeSize = getSize (size $ tag l)
          in if i < leftTreeSize
            then indexJ i l
            else indexJ (i - leftTreeSize) r -- index is now the index relative to the subtree
      Empty -> Nothing

-- ex2.2
dropJ :: (Sized b, Monoid b) => Int -> JoinList b a -> JoinList b a
dropJ n jl
  | n <= 0 = jl
  | n >= getSize (size $ tag jl) = Empty  
  | otherwise = case jl of
      Single _ _ -> Empty
      Append _ l r ->
        let leftTreeSize = getSize (size $ tag l)
          in if n < leftTreeSize
            then dropJ n l +++ r
            else dropJ n l +++ dropJ (n - leftTreeSize) r -- n is relative to the subtree
      Empty -> Empty

takeJ :: (Sized b, Monoid b) => Int -> JoinList b a -> JoinList b a
takeJ n jl
  | n <= 0 = Empty
  | n >= getSize (size $ tag jl) = jl  
  | otherwise = case jl of
      Single b a -> Single b a
      Append _ l r ->
        let leftTreeSize = getSize (size $ tag l)
          in if n < leftTreeSize
            then takeJ n l
            else takeJ n l +++ takeJ (n - leftTreeSize) r -- n is relative to the subtree
      Empty -> Empty

-- ex3
scoreLine :: String -> JoinList Score String
scoreLine str = Single (scoreString str) str

transformLine :: String -> JoinList (Score, Size) String
transformLine str = Single (scoreString str, 1) str

-- jlToData :: JoinList b a -> a
-- tajlToDatag Empty = mempty
-- jlToData (Single _ a) = a
-- jlToData (Append _ l r) = jlToData l <> jlToData r

instance Buffer (JoinList (Score, Size) String) where
  toString = jlFold "" (\_ a -> a) (\_ l r -> l ++ r)
  fromString str = foldr ((+++) . transformLine) Empty $ lines str
  line = indexJ
  replaceLine n l b = if n >= getSize (size $ snd $ tag b) && n < 0 then b else takeJ n b +++ transformLine l +++ dropJ (n+1) b
  numLines     = getSize . size . snd . tag
  value        = getScore . fst . tag

initBuf :: (JoinList (Score, Size) String) 
initBuf = Single (scoreString "haskell", 1) "haskell"

main :: IO ()
main = runEditor editor initBuf