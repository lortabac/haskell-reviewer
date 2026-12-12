module A where
import Data.Proxy
instance ToSchema (Proxy @Bool a)
instance ToSchema (Proxy @Int a) where
  schema = named "T"
