{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving #-}
module A where
newtype N = N Int deriving newtype (Eq)
