module A where

import qualified Data.OpenApi as O

data T = T

instance O.ToSchema T where
  declareNamedSchema _ = O.named "T"
