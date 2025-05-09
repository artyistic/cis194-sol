module JoinList where
import Data.Monoid (Product(Product))

data JoinList m a = Empty
                  | Single m a
                  | Append m (JoinList m a) (JoinList m a)
  deriving (Eq, Show)


-- jlFold :: (Monoid  m) => b -> (m -> a -> b) -> (m -> b -> b -> b) -> JoinList m a -> b
-- jlFold e _ _ Empty = e
-- jlFold _ f _ (Single m a) = f m a
-- jlFold e f g (Append m l r) = g m (jlFold e f g l) (jlFold e f g r)

-- ex1
tag :: Monoid m => JoinList m a -> m
tag Empty = mempty
tag (Single m _) = m
tag (Append m _ _) = m

(+++) :: Monoid m => JoinList m a -> JoinList m a -> JoinList m a
(+++) a b = Append (tag a <> tag b) a b