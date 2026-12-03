{-# LANGUAGE TypeFamilies #-}
module A where
class C a where
  type F a
  type F a = Bool
  c :: a -> F a
