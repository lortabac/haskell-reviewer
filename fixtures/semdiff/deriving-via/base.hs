{-# LANGUAGE DerivingVia #-}
module A where
import Data.Monoid (Sum (..))
newtype N = N Int deriving (Semigroup) via (Sum Int)
