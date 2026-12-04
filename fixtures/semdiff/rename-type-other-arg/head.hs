module A where

data Bar = Bar Int Int String

newtype Box a = Box a

instance Show (Box Bar) where
  show (Box (Bar a _ _)) = show a

instance Show (Box [Maybe Bar]) where
  show (Box xs) = show (length xs)
