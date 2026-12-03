module A where

data Foo = Foo Int Int String
  deriving (Eq)

-- | Order by the numbers. Foo's string doesn't count.
instance Ord Foo where
  compare (Foo a b _) (Foo c d _) = compare (a, b) (c, d)
