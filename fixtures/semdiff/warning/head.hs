module A where
{-# DEPRECATED f "use g" #-}
f :: Int -> Int
f x = x + 1
