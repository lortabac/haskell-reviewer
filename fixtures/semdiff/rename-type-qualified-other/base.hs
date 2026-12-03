module A where

import qualified Api

data Foo = Foo Int Int String

instance Conv Foo where
  conv (Foo a b c) = Api.Foo a b c
