module B where

import qualified A as M

instance Show M.Bar where
  show (M.Bar a _ _) = show a
