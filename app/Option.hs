module Option where

data Option a 
    = Some a 
    | None
    deriving (Eq, Show)

instance Semigroup a => Semigroup (Option a) where
  (<>) :: Option a -> Option a -> Option a
  _ <> None = None
  None <> _ = None
  Some a <> Some b = Some (a <> b)

instance Monoid a => Monoid (Option a) where
  mempty :: Monoid a => Option a
  mempty = None

  mappend :: Monoid a => Option a -> Option a -> Option a
  mappend = (<>)
  
instance Foldable Option where
  foldMap :: Monoid m => (a -> m) -> Option a -> m
  foldMap _ None = mempty
  foldMap f (Some a) = f a

instance Functor Option where
  fmap :: (a -> b) -> Option a -> Option b
  fmap _ None = None
  fmap f (Some a) = Some (f a)

instance Applicative Option where
  pure :: a -> Option a
  pure = Some
  
  (<*>) :: Option (a -> b) -> Option a -> Option b
  None <*> _ = None
  _ <*> None = None
  Some f <*> Some a = Some (f a)

instance Monad Option where
  (>>=) :: Option a -> (a -> Option b) -> Option b
  None >>= _ = None
  (Some a) >>= f = f a

instance Traversable Option where
  traverse :: Applicative f => (a -> f b) -> Option a -> f (Option b)
  traverse _ None = pure None
  traverse f (Some x) = Some <$> f x