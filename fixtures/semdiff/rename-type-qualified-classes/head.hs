module A where

import qualified S
import qualified T

data Bar = Bar Int Int String

instance T.ToSchema Bar where
  declareNamedSchema _ = pure "foo"
