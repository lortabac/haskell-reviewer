module Use where

import A

data Sq = Sq Int

instance Shape Sq where
  area (Sq n) = fromIntegral (n * n)

twice :: Shape a => a -> Integer
twice x = fromIntegral (area x) * 2
