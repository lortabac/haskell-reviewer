module Use (g, f) where

import Lib (C (..), f)
import qualified Lib as L

data T = T

instance C T where
  m _ = fromIntegral (f 2)

g :: Int -> Integer
g = f

h :: Int
h = k
  where
    k = fromIntegral (L.f 3)
