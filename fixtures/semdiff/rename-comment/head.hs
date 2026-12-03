module A where

handle :: [Int] -> Int
handle xs =
  -- handle: keep the even ones, then sum (see handle below).
  sum (map (\x -> x * 2 + 1) (filter even xs)) + length xs * 3
