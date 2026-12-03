{-# LANGUAGE DerivingVia #-}
module A where
newtype W a b = W a
newtype N a b = N a deriving (Show) via (W a b)
