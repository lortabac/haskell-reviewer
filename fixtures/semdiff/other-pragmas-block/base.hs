module A where

f :: Int -> Int
f x = x
{-# NOINLINE f #-}

{-# RULES "f/id" forall x. f x = x #-}
