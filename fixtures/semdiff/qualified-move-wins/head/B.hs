module B where

import qualified Data.OpenApi as S
import T (Foo)

instance S.ToSchema Foo
