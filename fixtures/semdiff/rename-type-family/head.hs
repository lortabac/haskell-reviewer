{-# LANGUAGE TypeFamilies #-}
module A where

data Bar = Bar Int Int String

type family Elem a

type instance Elem Bar = Int

type family Width a

type instance Width Int = Int
