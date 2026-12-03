module A where

data T = T Int
  deriving (Show)

instance Semigroup T where
  T a <> T b = T (a + b)

f :: T -> T
f t = t <> t
