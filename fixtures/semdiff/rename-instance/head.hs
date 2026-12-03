module A where

data Foo = Foo Int Int
data Bar = Bar Int Int

instance Show Bar where
  show (Bar a b) = "pair " ++ show a ++ " and " ++ show b
