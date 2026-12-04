-- | Line diffs with a time limit: the diff route and the Changes view
-- run them. See Note [Diff time limit].
module HaskellReviewer.Effects.DiffLimit
  ( -- * Line diff
    GuardedDiff (..),
    guardedLineDiff,
    diffTimeLimit,
    changesDiffBudget,
  )
where

import Control.Exception (evaluate)
import Data.Text (Text)
import HaskellReviewer.Core.LineDiff (LineDiff (..), Run (..), Whitespace, lineDiff)
import HaskellReviewer.Core.Sides (Pair)
import HaskellReviewer.Effects.Clock (Microseconds (..), Nanoseconds (..))
import System.Timeout (timeout)

{- Note [Diff time limit]

A line diff that takes over 2 s ('diffTimeLimit') gives up: the answer
is "too-slow". Normal files take a few ms. Hostile input is slow: 1 MiB
of 500k lines of 8 letters takes 13.9 s (git: 2.2 s, D-321).

System.Timeout throws an async exception at the next heap check. The
line diff allocates in its loops, so it stops soon after the limit; a
test checks that on the hostile input. The result is forced inside the
limit. A stopped diff leaves only its own thunks: nothing else holds
them.

The Changes view diffs every changed module, one after the other, each
with the same 2 s limit, and 20 s for all of them
('changesDiffBudget'): past that the rest are too slow (D-386).
-}

-- | A line diff with a time limit.
data GuardedDiff
  = DiffDone LineDiff
  | DiffTimedOut

-- | 2 s. See Note [Diff time limit].
diffTimeLimit :: Microseconds
diffTimeLimit = Microseconds 2_000_000

-- | 20 s: all the line diffs of the Changes view, measured with the
-- monotonic clock. See Note [Diff time limit].
changesDiffBudget :: Nanoseconds
changesDiffBudget = Nanoseconds 20_000_000_000

-- | 'lineDiff', forced, within this time. Exceptions go through. See
-- Note [Diff time limit].
guardedLineDiff :: Microseconds -> Whitespace -> Pair Text -> IO GuardedDiff
guardedLineDiff (Microseconds limit) ws p =
  maybe DiffTimedOut DiffDone <$> timeout limit run
  where
    run = do
      let d = lineDiff ws p
      _ <- evaluate (forceLineDiff d)
      pure d

-- * Internal

-- | Forces the whole diff.
forceLineDiff :: LineDiff -> Int
forceLineDiff d =
  foldl' (\n r -> n + r.count) 0 d.runs + d.crlfLines + maybe 0 (const 1) d.bom
