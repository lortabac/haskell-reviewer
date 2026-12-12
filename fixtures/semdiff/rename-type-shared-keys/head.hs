module A where

import Data.Kind (Type)

data Bar (a :: k) = Bar Int Int String

instance ToSchema (Bar @Bool a)

instance ToSchema (Bar @Type a) where
  declareNamedSchema _ = pure "foo"
