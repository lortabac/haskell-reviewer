module B where

import qualified P

instance Eq P.Qux where
  _ == _ = True
