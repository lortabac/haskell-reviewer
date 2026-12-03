module A where

import C

instance Show T where
  show (T a) = "T " ++ show a
