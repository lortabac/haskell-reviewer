module New where

-- | A pair.
data T = T Int Int
  deriving (Eq)

instance Show T where
  show (T a b) = "T " ++ show a ++ " " ++ show b

-- | Sum both.
total :: T -> Int
total (T a b) = a + b + 0

scale :: Int -> T -> T
scale k (T a b) = T (k * a) (k * b)
