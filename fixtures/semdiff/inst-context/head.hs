module A where
data T a = T a
instance (Show a, Eq a) => Show (T a) where
  show (T x) = show x
