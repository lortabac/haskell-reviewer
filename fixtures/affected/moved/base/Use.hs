module Use where

import qualified A

u :: [Int]
u = A.movedF [stayed]
  where
    stayed = A.stay
