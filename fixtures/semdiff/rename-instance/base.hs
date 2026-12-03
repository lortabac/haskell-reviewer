module A where

data Foo = Foo Int Int
data Bar = Bar Int Int

instance Show Foo where
  show (Foo a b) = "pair " ++ show a ++ " and " ++ show b
