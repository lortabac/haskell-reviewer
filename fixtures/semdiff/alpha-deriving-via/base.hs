{-# LANGUAGE DerivingVia #-}
module A where
newtype Wrap a = Wrap a
newtype N a = N a
deriving via (Wrap a) instance Show a => Show (N a)
