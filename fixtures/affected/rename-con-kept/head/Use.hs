module Use where

import A

mk :: Int -> Int
mk n = case MkFoo n n "x" True of
  _ -> n

size :: Foo -> Int
size _ = 1
