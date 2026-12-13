module A where

import qualified Old.Types as O
import qualified New.Types as N

instance Show O.T where
  show _ = "old"

instance Show N.T where
  show _ = "newer"
