module Lib where

f :: Int -> Integer
f x = if x > 0 then f (x - 1) else 0

class C a where
  m :: a -> Int
  m _ = f 1
