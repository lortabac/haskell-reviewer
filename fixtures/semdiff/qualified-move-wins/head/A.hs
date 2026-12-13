module A where

import Data.Schema (ToSchema)
import T (Foo)

instance ToSchema Foo
