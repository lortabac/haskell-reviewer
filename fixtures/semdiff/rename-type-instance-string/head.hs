module A where

data Bar = Bar Int Int String

instance Show Bar where
  show (Bar a b s) = "Bar " ++ show a ++ " " ++ show b ++ s
