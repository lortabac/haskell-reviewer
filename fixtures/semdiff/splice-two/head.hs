{-# LANGUAGE TemplateHaskell #-}
module A where

makePrisms ''Int

f :: Int
f = 1

makePrisms ''Bool
