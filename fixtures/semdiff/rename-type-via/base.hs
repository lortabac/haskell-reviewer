{-# LANGUAGE DerivingVia, StandaloneDeriving #-}
module A where

data Foo = Foo Int Int String

deriving via (Generically Foo) instance Semigroup Foo
