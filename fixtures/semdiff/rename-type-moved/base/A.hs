module A where

data Foo = Foo Int Int String
  deriving (Eq)

instance Show Foo where
  show (Foo a b _) = show (a, b)
