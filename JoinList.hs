module JoinList where

import Sized
import qualified Scrabble as Scbl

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
(x : xs) !!? 0 = Just x
(x : xs) !!? i = xs !!? (i - 1)

-- test case
-- Append (Size 4)
--   (Append (Size 3)
--     (Single (Size 1) 'y')
--     (Append (Size 2)
--       (Single (Size 1) 'e')
--       (Single (Size 1) 'a')))
--   (Single (Size 1) 'h')
yeah = Append (Size 4) (Append (Size 3) (Single (Size 1) 'y') (Append (Size 2) (Single (Size 1) 'e') (Single (Size 1) 'a'))) (Single (Size 1) 'h')

-- ex2.1
indexJ :: (Sized b, Monoid b) => Int -> JoinList b a -> Maybe a
indexJ i jl
  -- index i bound matching
  | i < 0 = Nothing 
  | i >= getSize (size $ tag jl) = Nothing
  -- recursive defn
  | otherwise = case jl of
      Single b a -> Just a
      Append b l r ->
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
      Single b a -> Empty
      Append b l r ->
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
      Append b l r ->
        let leftTreeSize = getSize (size $ tag l)
          in if n < leftTreeSize
            then takeJ n l
            else takeJ n l +++ takeJ (n - leftTreeSize) r -- n is relative to the subtree
      Empty -> Empty

-- ex3
scoreLine :: String -> JoinList Scbl.Score String
scoreLine str = Single (Scbl.scoreString str) str