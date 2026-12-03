{-# LANGUAGE TypeFamilies #-}
module A where

data Foo = Foo Int Int String

type family Elem a

type instance Elem Foo = Int

type family Size a

type instance Size Int = Int
