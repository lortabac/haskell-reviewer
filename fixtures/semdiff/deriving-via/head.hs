{-# LANGUAGE DerivingVia #-}
module A where
import Data.Monoid (Product (..))
newtype N = N Int deriving (Semigroup) via (Product Int)
