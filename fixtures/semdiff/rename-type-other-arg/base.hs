module A where

data Foo = Foo Int Int String

newtype Box a = Box a

instance Show (Box Foo) where
  show (Box (Foo a _ _)) = show a

instance Show (Box [Maybe Foo]) where
  show (Box xs) = show (length xs)
