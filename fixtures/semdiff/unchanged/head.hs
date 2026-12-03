{-# LANGUAGE PatternSynonyms #-}
-- | A module with one of each kind.
module A where

-- | A type.
data T a = T a | U
  deriving (Show, Eq)

class C a where
  -- | A method.
  c :: a -> Int
  c _ = 0

instance C (T a) where
  c _ = 1

pattern P :: T Int
pattern P = T 0

-- | A value.
f :: Int -> Int
f x = x + 1
{-# INLINE f #-}
