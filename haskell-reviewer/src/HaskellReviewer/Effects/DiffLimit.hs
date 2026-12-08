-- | Line diffs with a time limit: the diff route, the Changes view and
-- its declaration diffs run them. See Note [Diff time limit].
module HaskellReviewer.Effects.DiffLimit
  ( -- * Line diff
    GuardedDiff (..),
    guardedLineDiff,
    diffTimeLimit,
    changesDiffBudget,

    -- * Declaration diff
    GuardedDeclDiff (..),
    guardedDeclDiff,
  )
where

import Control.Exception (evaluate)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.LineDiff (LineDiff (..), Run (..), Whitespace, lineDiff)
import HaskellReviewer.Core.SemanticDiff.DeclDiff
  ( CodeLineAt (..),
    ColRange (..),
    DeclDiff (..),
    DeclLine (..),
    ElidedLines (..),
    LineMarks,
    declDiff,
    lineMarks,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Col (..))
import HaskellReviewer.Core.Tokens (Tokens)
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

A declaration's diff (api/changes/decl, D-387) has the same 2 s limit:
'guardedDeclDiff'. It first forces both sides' lines (the file is cut
in lines there), then the diff and its line marks (Note [Line marks]
in "HaskellReviewer.Core.SemanticDiff.DeclDiff"). Past the limit it
gives the lines if they were done, so the answer never cuts them
outside the limit.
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

-- | A declaration's diff with a time limit. Both carry the lines,
-- forced.
data GuardedDeclDiff
  = -- | The diff and each side's line marks.
    DeclDiffDone DeclDiff (Pair LineMarks)
  | -- | The lines, if they were done in time.
    DeclDiffTimedOut (Maybe (Pair [DeclLine]))

-- | The lines, then 'declDiff' and 'lineMarks' (each side's lines
-- with its file's tokens), forced, within this time. Exceptions go
-- through. See Note [Diff time limit].
guardedDeclDiff ::
  Microseconds -> Whitespace -> Pair Tokens -> Pair [DeclLine] -> IO GuardedDeclDiff
guardedDeclDiff (Microseconds limit) ws toks p = do
  cut <- newIORef Nothing
  let run = do
        _ <- evaluate (forceLines p.base + forceLines p.head)
        writeIORef cut (Just p)
        let d = declDiff ws p
        _ <- evaluate (foldl' (\n r -> n + r.count) 0 d.runs)
        let m = lineMarks toks d.lines d.runs
        _ <- evaluate (forceMarks m.base + forceMarks m.head)
        pure (d, m)
  timeout limit run >>= \case
    Just (d, m) -> pure (DeclDiffDone d m)
    Nothing -> DeclDiffTimedOut <$> readIORef cut

-- * Internal

-- | Forces a side's lines.
forceLines :: [DeclLine] -> Int
forceLines = foldl' (\n l -> n + size l) 0
  where
    size = \case
      CodeLine c -> Text.length c.text
      Elided (ElidedLines k) -> k

-- | Forces a side's marks.
forceMarks :: LineMarks -> Int
forceMarks = IntMap.foldl' (foldl' (\n r -> n + col r.start + col r.end)) 0
  where
    col (Col c) = fromIntegral c

-- | Forces the whole diff.
forceLineDiff :: LineDiff -> Int
forceLineDiff d =
  foldl' (\n r -> n + r.count) 0 d.runs + d.crlfLines + maybe 0 (const 1) d.bom
