module B where

data Bar = Bar Int Int String
  deriving (Eq)

instance Show Bar where
  show (Bar a b _) = show (a, b)
