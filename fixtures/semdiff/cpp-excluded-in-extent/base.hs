{-# LANGUAGE CPP #-}
module A where
data T
  = A
#if 0
  | B Int
#endif
  | C
