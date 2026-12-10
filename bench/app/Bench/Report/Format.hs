-- | Number formatting for the table, shared by "Bench.Report" and
-- "Bench.Report.Changes".
module Bench.Report.Format
  ( summaryUs,
    latencyUs,
    shortLatency,
    latencyText,
    fmt1,
    fmtMs,
    fmtKiB,
    fmtMiB,
    fmtDouble,
    maxOf,
    plural,
    showT,
  )
where

import Bench.Stats (Latency (..), Summary (..), latency, summarize)
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as Text
import Text.Printf (printf)

-- | Median, min and max; 'Nothing' if empty.
summaryUs :: [Integer] -> Maybe Summary
summaryUs xs = summarize . NE.map fromInteger <$> NE.nonEmpty xs

-- | Count, median, p95 and max; 'Nothing' if empty.
latencyUs :: [Integer] -> Maybe Latency
latencyUs xs = latency . NE.map fromInteger <$> NE.nonEmpty xs

-- | Median, p95 and max, no count.
shortLatency :: Latency -> Text
shortLatency l =
  "median " <> fmtMs l.median <> ", p95 " <> fmtMs l.p95 <> ", max " <> fmtMs l.max

-- | Median, p95, max and the count.
latencyText :: Latency -> Text
latencyText l =
  "median "
    <> fmtMs l.median
    <> ", p95 "
    <> fmtMs l.p95
    <> ", max "
    <> fmtMs l.max
    <> " ("
    <> showT l.count
    <> ")"

-- | @median [min-max]@, one decimal place.
fmt1 :: Summary -> Text
fmt1 s = fmtDouble s.median <> " [" <> fmtDouble s.min <> "-" <> fmtDouble s.max <> "]"

-- | Microseconds as ms, one decimal.
fmtMs :: Double -> Text
fmtMs us = fmtDouble (us / 1000)

-- | Bytes as KiB, one decimal.
fmtKiB :: Int -> Text
fmtKiB b = fmtDouble (fromIntegral b / 1024)

-- | Bytes as MiB, one decimal.
fmtMiB :: Integer -> Text
fmtMiB b = fmtDouble (fromInteger b / (1024 * 1024))

-- | One decimal.
fmtDouble :: Double -> Text
fmtDouble x = Text.pack (printf "%.1f" x)

-- | The max; 'Nothing' if empty.
maxOf :: (Ord a) => [a] -> Maybe a
maxOf [] = Nothing
maxOf xs = Just (maximum xs)

-- | "1 run", "3 runs".
plural :: Int -> Text -> Text
plural n word = showT n <> " " <> word <> (if n == 1 then "" else "s")

-- | For messages.
showT :: (Show a) => a -> Text
showT = Text.pack . show
