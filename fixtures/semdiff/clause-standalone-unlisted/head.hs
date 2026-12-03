{-# LANGUAGE StandaloneDeriving, DeriveAnyClass #-}
module A where
data P a b = P a b
deriving instance MyClass (P a b)
