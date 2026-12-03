{-# LANGUAGE TemplateHaskell #-}
module A where
f :: Int
f = 1
makePrisms ''Int
