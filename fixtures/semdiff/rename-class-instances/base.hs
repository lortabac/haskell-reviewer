module A where

-- | Things that print.
class Pretty a where
  pretty :: a -> String

instance Pretty Int where
  pretty = show

instance Pretty Bool where
  pretty b = if b then "yes" else "no"
