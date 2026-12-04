{-# LANGUAGE MultiParamTypeClasses #-}
module A where

data Bar = Bar Int Int String

class Convert a b where
  convert :: a -> b

instance Convert Bar Int where
  convert (Bar a _ _) = a

instance Convert Int Bar where
  convert a = Bar a 0 ""
