{-# LANGUAGE TypeFamilies #-}
module A where
class C x where
  type F x
data T a = T a
instance C (T b) where
  type F (T b) = b
