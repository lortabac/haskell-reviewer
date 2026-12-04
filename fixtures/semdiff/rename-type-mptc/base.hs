{-# LANGUAGE MultiParamTypeClasses #-}
module A where

data Foo = Foo Int Int String

class Convert a b where
  convert :: a -> b

instance Convert Foo Int where
  convert (Foo a _ _) = a

instance Convert Int Foo where
  convert a = Foo a 0 ""
