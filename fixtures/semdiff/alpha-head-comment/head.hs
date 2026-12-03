module A where
data T a = T a
instance Show b => {- any b -} Show (T b) where
  show (T x) = show x
