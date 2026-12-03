{-# LANGUAGE TypeFamilies #-}
module A where
class C x where
  type F x
data T a = T a
instance C (T a) where
  type F (T a) = a
