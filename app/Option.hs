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