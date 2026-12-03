module A where
class C a where
  c :: a -> Int
  d :: a -> Int
  {-# MINIMAL c | d #-}
