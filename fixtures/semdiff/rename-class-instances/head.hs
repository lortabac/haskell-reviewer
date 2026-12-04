module A where

-- | Things that print.
class Render a where
  pretty :: a -> String

instance Render Int where
  pretty = show

instance Render Bool where
  pretty b = if b then "yes" else "no"
