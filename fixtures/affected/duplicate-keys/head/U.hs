module U where

import Lib

data T = T

instance Show T where
  show _ = show gone

instance Show T where
  show _ = "again"
