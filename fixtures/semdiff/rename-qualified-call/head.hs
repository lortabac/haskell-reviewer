module A where

import qualified Data.Map as Map

find :: Int -> Map.Map Int Int -> Maybe Int
find k m = Map.lookup k m
