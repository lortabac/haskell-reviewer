module B where

import qualified A as M

instance Show M.Foo where
  show (M.Foo a _ _) = show a
