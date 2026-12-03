module A where

infixl 6 <++>

-- | 'a <++> b' adds the squares; see '<++>'.
(<++>) :: Int -> Int -> Int
a <++> b = a * a + b * b + (a - b) * 2

(<+>>) :: Int -> Int -> Int
a <+>> b = a <++> b <++> 1
