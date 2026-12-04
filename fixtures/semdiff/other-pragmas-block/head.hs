module A where

f :: Int -> Int
f x = x
{-# NOINLINE f #-}

{-# RULES "f/self" forall x. f x = x #-}
