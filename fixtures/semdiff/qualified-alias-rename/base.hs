module A where

import qualified Data.OpenApi as S

data T = T

instance S.ToSchema T where
  declareNamedSchema _ = S.named "T"
