module A where

import qualified Api

data Bar = Bar Int Int String

instance Conv Bar where
  conv (Bar a b c) = Api.Foo a b c
