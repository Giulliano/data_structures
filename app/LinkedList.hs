module LinkedList where
import GHC.Exts (IsList(..), Item)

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

instance Semigroup a => Semigroup (LinkedList a) where
  (<>) :: Semigroup a => LinkedList a -> LinkedList a -> LinkedList a
  _ <> ListEnd = ListEnd
  ListEnd <> _ = ListEnd
  ListNode x xs <> ys = ListNode x (xs <> ys)

instance Semigroup a => Monoid (LinkedList a) where
  mempty :: Semigroup a => LinkedList a
  mempty = ListEnd

  mappend :: Semigroup a => LinkedList a -> LinkedList a -> LinkedList a
  mappend = (<>)

instance Functor LinkedList where
  fmap :: (a -> b) -> LinkedList a -> LinkedList b
  fmap _ ListEnd = ListEnd
  fmap f (ListNode x xs) = ListNode (f x) (fmap f xs)

instance Foldable LinkedList where
  foldMap :: Monoid m => (a -> m) -> LinkedList a -> m
  foldMap _ ListEnd = mempty
  foldMap f (ListNode x xs) = f x <> foldMap f xs