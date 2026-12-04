{-# LANGUAGE StandaloneDeriving #-}
module A where

data Foo = Foo Int Int String

deriving instance Eq Foo
deriving stock instance Show Foo
