{-# LANGUAGE GADTs #-}
module A where
data E a where
  I :: Int -> E Int
