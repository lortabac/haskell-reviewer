module A where

data Bar = Bar Int Int String
  deriving (Eq, Show)

instance Ord Bar where
  compare (Bar a b _) (Bar c d _) = compare (a, b) (c, d)
