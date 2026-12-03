{-# LANGUAGE DerivingVia #-}
module A where
newtype Wrap a = Wrap a
newtype N a = N a
deriving via (Wrap b) instance Show b => Show (N b)
