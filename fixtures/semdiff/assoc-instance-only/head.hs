{-# LANGUAGE TypeFamilies #-}
module A where
class C a where
  type F a
  c :: a -> F a
instance C Int where
  type F Int = Char
  c = undefined
