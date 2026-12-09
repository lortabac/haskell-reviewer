module Use where

import A

mk :: Int -> Int
mk n = case T 1 of
  _ -> n

g :: T -> Int
g _ = 1
