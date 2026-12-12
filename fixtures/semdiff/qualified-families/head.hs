module A where

import qualified Fam.One as F
import qualified Fam.Two as G

type instance F.Elem T = Int

type instance G.Elem T = Bool

data instance F.Key T = KeyOne
  deriving (Show)
