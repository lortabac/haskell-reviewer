{-# LANGUAGE TypeOperators #-}
module A where

data a :+: b = L a | R b | Both a b a b

instance (Show a, Show b) => Show (a :+: b) where
  show _ = "x"
