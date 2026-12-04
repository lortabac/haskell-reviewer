{-# LANGUAGE TemplateHaskell #-}
module A where

makeLenses ''Int

f :: Int
f = 1

makeLenses ''Bool
