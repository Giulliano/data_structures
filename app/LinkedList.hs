module LinkedList where

import GHC.Exts (IsList(..), Item)
import Control.Applicative (Alternative(..))

data LinkedList a 
    = ListNode a (LinkedList a)
    | ListEnd
    deriving (Eq)

instance IsList (LinkedList a) where 
  type Item(LinkedList a) = a

  fromList :: [Item (LinkedList a)] -> LinkedList a
  fromList [] = ListEnd
  fromList (x:xs) = ListNode x (fromList xs)
  
  toList :: LinkedList a -> [Item (LinkedList a)]
  toList ListEnd = []
  toList (ListNode x xs) = x : toList xs

instance Show a => Show (LinkedList a) where
  show :: Show a => LinkedList a -> String
  show = (show . toList)

instance Semigroup (LinkedList a) where
  (<>) :: LinkedList a -> LinkedList a -> LinkedList a
  xs <> ListEnd = xs
  ListEnd <> ys = ys
  ListNode x xs <> ys = ListNode x (xs <> ys)

instance Monoid (LinkedList a) where  
  mempty :: LinkedList a
  mempty = ListEnd

  mappend :: LinkedList a -> LinkedList a -> LinkedList a
  mappend = (<>)

instance Functor LinkedList where
  fmap :: (a -> b) -> LinkedList a -> LinkedList b
  fmap _ ListEnd = ListEnd
  fmap f (ListNode x xs) = ListNode (f x) (fmap f xs)

instance Foldable LinkedList where
  foldMap :: Monoid m => (a -> m) -> LinkedList a -> m
  foldMap _ ListEnd = mempty
  foldMap f (ListNode x xs) = f x <> foldMap f xs

instance Traversable LinkedList where
  traverse :: Applicative f => (a -> f b) -> LinkedList a -> f (LinkedList b)
  traverse _ ListEnd = pure ListEnd
  traverse f (ListNode x xs) = ListNode <$> f x <*> traverse f xs

instance Alternative LinkedList where
  empty :: LinkedList a
  empty = ListEnd

  (<|>) :: LinkedList a -> LinkedList a -> LinkedList a
  (<|>) = (<>)

instance Applicative LinkedList where
  pure :: a -> LinkedList a
  pure a = ListNode a ListEnd

  (<*>) :: LinkedList (a -> b) -> LinkedList a -> LinkedList b
  _ <*> ListEnd = ListEnd
  ListEnd <*> _ = ListEnd
  ListNode f fs <*> xs = (fmap f xs) <> (fs <*> xs)

instance Monad LinkedList where
  (>>=) :: LinkedList a -> (a -> LinkedList b) -> LinkedList b
  ListEnd >>= _ = ListEnd
  (ListNode x xs) >>= f = f x <> (xs >>= f)