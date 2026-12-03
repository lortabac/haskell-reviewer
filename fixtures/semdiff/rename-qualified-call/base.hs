module A where

import qualified Data.Map as Map

lookup :: Int -> Map.Map Int Int -> Maybe Int
lookup k m = Map.lookup k m
