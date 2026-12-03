-- | G2 (extent text) against the line rule (SPEC §4.6 today: a line
-- of the extent is in a hunk). Throwaway spike code.
module LineRule
  ( LineRow (..),
    lineRule,
  )
where

import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector qualified as Vector
import HaskellReviewer.Core.LineDiff (LineDiff (..), Op (..), Run (..), Whitespace (..), lineDiff)
import HaskellReviewer.Core.Modules (renderModuleId)
import HaskellReviewer.Core.Sides (Pair (..))
import Match (ModPair (..), SideMod (..))
import Units

-- | One matched unit.
data LineRow = LineRow
  { moduleText :: Text,
    idText :: Text,
    g2 :: Bool,
    line :: Bool,
    cause :: Text,
    baseLines :: (Int, Int),
    headLines :: (Int, Int)
  }

-- | The rows of one module pair, both sides parsed.
lineRule :: ModPair -> [LineRow]
lineRule p = case (p.base, p.head) of
  (Just b, Just h)
    | Just (_, bu) <- b.parsed,
      Just (_, hu) <- h.parsed ->
        rows b h bu hu
  _ -> []
  where
    rows b h bu hu =
      [ LineRow
          { moduleText = renderModuleId p.mid,
            idText = renderId x.declId,
            g2 = g,
            line = l,
            cause = if g == l then "" else causeOf g x y,
            baseLines = (x.firstLine, x.lastLine),
            headLines = (y.firstLine, y.lastLine)
          }
      | (x, y) <- matched,
        let g = x.streams.text /= y.streams.text || x.form /= y.form
            l = touches delB x || touches insH y
      ]
      where
        d = lineDiff KeepWhitespace Pair {head = h.text, base = b.text}
        (delB, insH) = changedLines d.runs
        group mu = Map.fromListWith (flip (<>)) [(u.declId, [u]) | u <- mu.units]
        gb = group bu
        gh = group hu
        matched =
          [ (x, y)
          | (k, xs) <- Map.toList gb,
            Just ys <- [Map.lookup k gh],
            (x, y) <- zip xs ys
          ]
        touchedKeys =
          Set.fromList
            [x.declId | (x, y) <- matched, x.streams.text /= y.streams.text]
            <> Set.fromList [k | k <- Map.keys gb, not (Map.member k gh)]
            <> Set.fromList [k | k <- Map.keys gh, not (Map.member k gb)]
        linesOf u = IntSet.fromList (concatMap (spanLines . fst) u.spans)
        touches set u = not (IntSet.null (IntSet.intersection set (linesOf u)))
        -- Lines held by another touched unit, per side.
        busy mu =
          IntSet.unions [linesOf u | u <- mu.units, u.declId `Set.member` touchedKeys]
        busyB = busy bu
        busyH = busy hu
        causeOf g x y
          | g = "text-differs-lines-equal"
          | isJust d.bom && (1 `IntSet.member` linesOf x || 1 `IntSet.member` linesOf y) = "crlf-bom"
          | fullLines bLines x == fullLines hLines y = "moved-in-file"
          | sharedWith busyB delB x || sharedWith busyH insH y = "shared-line"
          | otherwise = "outside-span-on-extent-line"
        bLines = Vector.fromList (Text.splitOn "\n" b.text)
        hLines = Vector.fromList (Text.splitOn "\n" h.text)
        fullLines v u = [v Vector.!? (l - 1) | l <- IntSet.toList (linesOf u)]
        sharedWith bz set u =
          let hit = IntSet.intersection set (linesOf u)
           in not (IntSet.null (IntSet.intersection hit bz))

-- | Deleted base lines and inserted head lines (1-based).
changedLines :: [Run] -> (IntSet.IntSet, IntSet.IntSet)
changedLines = go 1 1 IntSet.empty IntSet.empty
  where
    go _ _ db ih [] = (db, ih)
    go bl hl db ih (r : rs) = case r.op of
      Equal -> go (bl + r.count) (hl + r.count) db ih rs
      Delete -> go (bl + r.count) hl (db <> IntSet.fromList [bl .. bl + r.count - 1]) ih rs
      Insert -> go bl (hl + r.count) db (ih <> IntSet.fromList [hl .. hl + r.count - 1]) rs
