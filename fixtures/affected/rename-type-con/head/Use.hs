module Use where

import A

mk :: Int -> Int
mk n = case Foo n n "x" True of
  _ -> n

size :: Foo -> Int
size _ = 1
