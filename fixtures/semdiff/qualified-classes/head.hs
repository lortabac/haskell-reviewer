module A where
import qualified B as M
import qualified C as N
data T = T
instance M.ToSchema T
instance N.ToSchema T where
  schema = N.named "U"
