{-# LANGUAGE MultiParamTypeClasses #-}
module A where
class C a b where
  c :: a -> b
instance C Int Bool where
  c _ = False
