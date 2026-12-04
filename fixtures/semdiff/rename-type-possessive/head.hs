module A where

data Bar = Bar Int Int String

-- | Shows a Bar's first number.
instance Show Bar where
  show (Bar a _ _) = show a
