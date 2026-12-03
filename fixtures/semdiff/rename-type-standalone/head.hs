{-# LANGUAGE StandaloneDeriving #-}
module A where

data Bar = Bar Int Int String

deriving instance Eq Bar
deriving stock instance Show Bar
