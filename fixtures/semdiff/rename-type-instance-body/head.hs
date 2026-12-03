module A where

data Bar = Bar Int Int String
  deriving (Eq)

-- | Order by the numbers. Bar's string doesn't count.
instance Ord Bar where
  compare (Bar a b _) (Bar c d _) = compare (b, a) (d, c)
