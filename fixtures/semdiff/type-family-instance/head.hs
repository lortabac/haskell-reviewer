{-# LANGUAGE TypeFamilies #-}
module A where
type family G a
type instance G Int = Char
