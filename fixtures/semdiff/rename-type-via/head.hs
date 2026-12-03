{-# LANGUAGE DerivingVia, StandaloneDeriving #-}
module A where

data Bar = Bar Int Int String

deriving via (Generically Bar) instance Semigroup Bar
