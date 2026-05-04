module Result where

data Result a b 
    = Error a
    | Ok b
    deriving (Eq, Show)

instance Functor (Result a) where
  fmap :: (b -> c) -> Result a b -> Result a c
  fmap _ (Error a) = Error a
  fmap f (Ok b) = Ok (f b)