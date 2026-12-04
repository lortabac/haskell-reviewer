module A where

data Bar = Bar Int Int String

-- | Things that print.
class Render a where
  pretty :: a -> String

instance Render Bar where
  pretty (Bar a _ _) = show a
