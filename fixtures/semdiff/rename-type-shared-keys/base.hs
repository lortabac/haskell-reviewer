module A where

import Data.Kind (Type)

data Foo (a :: k) = Foo Int Int String

instance ToSchema (Foo @Bool a)

instance ToSchema (Foo @Type a) where
  declareNamedSchema _ = pure "foo"
