module A where

data Foo = Foo Int Int String

instance Show Foo where
  show (Foo a b s) = "Foo " ++ show a ++ " " ++ show b ++ s
