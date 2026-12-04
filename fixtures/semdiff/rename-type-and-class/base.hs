module A where

data Foo = Foo Int Int String

-- | Things that print.
class Pretty a where
  pretty :: a -> String

instance Pretty Foo where
  pretty (Foo a _ _) = show a
