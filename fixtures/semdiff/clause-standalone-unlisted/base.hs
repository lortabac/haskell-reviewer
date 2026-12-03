{-# LANGUAGE StandaloneDeriving, DeriveAnyClass #-}
module A where
data P a b = P a b deriving (MyClass)
