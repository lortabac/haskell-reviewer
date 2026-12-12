{-# LANGUAGE TypeFamilies #-}
module A where
data family F a
data instance F Int = FI
