module A where

import qualified S
import qualified T

data Foo = Foo Int Int String

instance S.ToSchema Foo

instance T.ToSchema Foo where
  declareNamedSchema _ = pure "foo"
