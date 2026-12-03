{-# LANGUAGE CPP #-}
module A where
f :: Int -> Int
#if 0
f x = x - 1
#else
f x = x + 1
#endif
