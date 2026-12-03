{-# LANGUAGE InstanceSigs #-}
module A where
data T a = T a
instance Show b => Show (T b) where
  show :: T b -> String
  show (T x) = show x
