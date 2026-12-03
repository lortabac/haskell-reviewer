module A where
data T a = T a
instance Show b => Show (T b) where
  show (T x) = show x
