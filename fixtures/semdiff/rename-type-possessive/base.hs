module A where

data Foo = Foo Int Int String

-- | Shows a Foo's first number.
instance Show Foo where
  show (Foo a _ _) = show a
