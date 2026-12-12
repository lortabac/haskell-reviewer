module B where

import qualified Q

instance Eq Q.Quux where
  _ == _ = True
