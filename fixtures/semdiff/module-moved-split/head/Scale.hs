module Scale where

import New

scale :: Int -> T -> T
scale k (T a b) = T (k * a) (k * b)
