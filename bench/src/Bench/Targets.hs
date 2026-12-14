-- | The SPEC §10.1 targets (and D-208's search, D-303's refs, D-308's
-- text search, D-358's diff targets and D-399's changes targets), the
-- §10.2 memory budget (D-395), and whether a run met them.
-- Missing one never fails the bench (§10.3): the table says MISS and
-- the human decides.
module Bench.Targets
  ( -- * Types
    Stat (..),
    Bound (..),
    Unit (..),
    Target (..),
    Verdict (..),

    -- * The targets
    urlAndAccepting,
    uiUsable,
    onDemandModule,
    navigation,
    navigationIdle,
    navigationSource,
    navigationSourceIdle,
    searchAfterMedian,
    searchAfterP95,
    refsAfterP95,
    textSearchAfterMedian,
    textSearchAfterP95,
    diffAfterP95,
    changesAfterP95,
    changesDeclAfterP95,
    memoryBudget,

    -- * Verdicts
    verdict,
    verdictOf,
    sideVerdicts,
    uiUsableBySide,
    renderVerdict,
    statText,
  )
where

import Bench.Mode (Side, diffSide)
import Bench.Projects (Role (..))
import Bench.Stats (Latency (..), Summary (..), latency, summarize)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as Text
import Text.Printf (printf)

-- * Types

-- | Which number of the samples is checked.
data Stat = Median | P95 | Max
  deriving (Eq, Show)

-- | "< limit" (SPEC §10.1) or "≤ limit" (D-208).
data Bound = Below | AtMost
  deriving (Eq, Show)

-- | What a target's numbers are.
data Unit = Micros | Bytes
  deriving (Eq, Show)

-- | A §10.1 (or D-208) target: which statistic, under what limit.
data Target = Target
  { -- | For the JSON report.
    key :: Text,
    -- | For the table, e.g. "§10.1 UI usable < 1 s".
    label :: Text,
    stat :: Stat,
    bound :: Bound,
    unit :: Unit,
    limit :: Integer
  }
  deriving (Eq, Show)

-- | A target, the value we got, and whether it's met.
data Verdict = Verdict
  { target :: Target,
    -- | Which side the samples are from, in diff mode. 'Nothing' in
    -- browse mode, and for the start-up targets.
    side :: Maybe Side,
    -- | In the target's unit.
    value :: Double,
    -- | The worst sample, shown next to the value. 'Nothing' if the
    -- value is already the max.
    worst :: Maybe Double,
    met :: Bool
  }
  deriving (Eq, Show)

-- * The targets

-- | URL printed and the server answering.
urlAndAccepting :: Target
urlAndAccepting =
  Target
    { key = "url_and_accepting",
      label = "§10.1 URL + accepting < 300 ms",
      stat = Median,
      bound = Below,
      unit = Micros,
      limit = 300_000
    }

-- | 10 s for the large project, else 1 s. The small project is under
-- 300 modules, so the typical limit is the one that applies.
uiUsable :: Role -> Target
uiUsable role =
  Target
    { key = "ui_usable",
      label = "§10.1 UI usable < " <> (if large then "10 s" else "1 s"),
      stat = Median,
      bound = Below,
      unit = Micros,
      limit = if large then 10_000_000 else 1_000_000
    }
  where
    large = role == Large

-- | A module page asked for while indexing (it jumps the queue).
onDemandModule :: Target
onDemandModule =
  Target
    { key = "on_demand_module",
      label = "§10.1 on-demand module < 300 ms",
      stat = P95,
      bound = Below,
      unit = Micros,
      limit = 300_000
    }

-- | Every module once, back to back, after indexing.
navigation :: Target
navigation =
  Target
    { key = "navigation",
      label = "§10.1 navigation < 100 ms (back to back)",
      stat = P95,
      bound = Below,
      unit = Micros,
      limit = 100_000
    }

-- | Pages with 0.2–1 s gaps, so idle and major GCs can get in the way.
navigationIdle :: Target
navigationIdle =
  Target
    { key = "navigation_idle",
      label = "§10.1 navigation < 100 ms (idle gaps)",
      stat = P95,
      bound = Below,
      unit = Micros,
      limit = 100_000
    }

-- | Every source page once, back to back, after indexing. Apart from
-- 'navigation', so the module pages stay comparable with M1.
navigationSource :: Target
navigationSource =
  Target
    { key = "navigation_source",
      label = "§10.1 navigation < 100 ms (source, back to back)",
      stat = P95,
      bound = Below,
      unit = Micros,
      limit = 100_000
    }

-- | Source pages with the same gaps as 'navigationIdle'.
navigationSourceIdle :: Target
navigationSourceIdle =
  Target
    { key = "navigation_source_idle",
      label = "§10.1 navigation < 100 ms (source, idle gaps)",
      stat = P95,
      bound = Below,
      unit = Micros,
      limit = 100_000
    }

-- | Search after indexing, median.
searchAfterMedian :: Target
searchAfterMedian =
  Target
    { key = "search_after_median",
      label = "D-208 search after indexing ≤ 30 ms",
      stat = Median,
      bound = AtMost,
      unit = Micros,
      limit = 30_000
    }

-- | Search after indexing, p95.
searchAfterP95 :: Target
searchAfterP95 =
  Target
    { key = "search_after_p95",
      label = "D-208 search after indexing ≤ 100 ms",
      stat = P95,
      bound = AtMost,
      unit = Micros,
      limit = 100_000
    }

-- | Find references after indexing, pooled over the project's queries.
refsAfterP95 :: Target
refsAfterP95 =
  Target
    { key = "refs_after_p95",
      label = "D-303 find references after indexing < 300 ms",
      stat = P95,
      bound = Below,
      unit = Micros,
      limit = 300_000
    }

-- | Text search after indexing, the store loaded, limit 8 (the box),
-- median over the text queries.
textSearchAfterMedian :: Target
textSearchAfterMedian =
  Target
    { key = "text_search_after_median",
      label = "D-308 text search after load ≤ 50 ms",
      stat = Median,
      bound = AtMost,
      unit = Micros,
      limit = 50_000
    }

-- | The same, p95.
textSearchAfterP95 :: Target
textSearchAfterP95 =
  Target
    { key = "text_search_after_p95",
      label = "D-308 text search after load ≤ 150 ms",
      stat = P95,
      bound = AtMost,
      unit = Micros,
      limit = 150_000
    }

-- | A changed file's diff after indexing (D-358): opening it is
-- navigation, so the navigation bound. Over the bench's sample of the
-- largest changed files.
diffAfterP95 :: Target
diffAfterP95 =
  Target
    { key = "diff_after_p95",
      label = "§10.1 diff after indexing < 100 ms",
      stat = P95,
      bound = Below,
      unit = Micros,
      limit = 100_000
    }

-- | The Changes answer's request after the answer is there (D-399):
-- opening the view is navigation too.
changesAfterP95 :: Target
changesAfterP95 =
  Target
    { key = "changes_after_p95",
      label = "§10.1 changes after the answer < 100 ms",
      stat = P95,
      bound = Below,
      unit = Micros,
      limit = 100_000
    }

-- | One entry's diff, as the client asks it (D-399).
changesDeclAfterP95 :: Target
changesDeclAfterP95 =
  Target
    { key = "changes_decl_after_p95",
      label = "§10.1 changes/decl after the answer < 100 ms",
      stat = P95,
      bound = Below,
      unit = Micros,
      limit = 100_000
    }

-- | SPEC §10.2's budget (D-361, D-395), for the large project only: the
-- max of max_mem_in_use over the runs.
memoryBudget :: Role -> Maybe Target
memoryBudget Large =
  Just
    Target
      { key = "memory_budget",
        label = "§10.2 memory budget < 2 GiB (max_mem_in_use)",
        stat = Max,
        bound = Below,
        unit = Bytes,
        limit = 2 * 1024 * 1024 * 1024
      }
memoryBudget _ = Nothing

-- * Verdicts

-- | Check a value (and the worst sample, shown next to it).
verdict :: Target -> Double -> Maybe Double -> Verdict
verdict t value worst =
  Verdict {target = t, side = Nothing, value = value, worst = worst, met = ok}
  where
    limit = fromInteger t.limit
    ok = case t.bound of
      Below -> value < limit
      AtMost -> value <= limit

-- | The target's statistic over the samples (in its unit), with the
-- max ('Nothing' when the statistic is the max). 'Nothing' without
-- samples.
verdictOf :: Target -> [Integer] -> Maybe Verdict
verdictOf t xs = do
  ne <- NE.nonEmpty (map fromInteger xs)
  Just $ case t.stat of
    Median -> verdict t (summarize ne).median (Just (maximum ne))
    P95 -> verdict t (latency ne).p95 (Just (maximum ne))
    Max -> verdict t (maximum ne) Nothing

-- | One verdict per side, so a slow side can't hide behind the other
-- one (D-357). Sides without samples get none.
sideVerdicts :: Target -> [(Maybe Side, [Integer])] -> [Verdict]
sideVerdicts t perSide =
  [v {side = s} | (s, xs) <- perSide, Just v <- [verdictOf t xs]]

-- | UI usable in diff mode is over the runs whose first page is on the
-- first side (head), D-395: the samples of each side, head first. A
-- run with no page counts as the first side. Browse mode: one group,
-- side 'Nothing'.
uiUsableBySide :: NonEmpty Side -> [(Maybe Side, a)] -> [(Maybe Side, [a])]
uiUsableBySide sides runs =
  [ (diffSide s, [x | (rs, x) <- runs, maybe (s == first) (== s) rs])
  | s <- NE.toList sides
  ]
  where
    first = NE.head sides

-- | One line of the table, e.g.
--
-- > §10.1 UI usable < 1 s (median): pandoc: ok (312.4 ms; max 340.1)
renderVerdict :: Text -> Verdict -> Text
renderVerdict project v =
  v.target.label
    <> " ("
    <> statText v.target.stat
    <> "): "
    <> project
    <> ": "
    <> (if v.met then "ok" else "MISS")
    <> " ("
    <> num v.value
    <> unitText
    <> maybe "" (\m -> "; max " <> num m) v.worst
    <> ")"
    <> (if v.met then "" else " → §10.3: record, decide, log")
  where
    (scale, unitText) = case v.target.unit of
      Micros -> (1000, " ms")
      Bytes -> (1024 * 1024, " MiB")
    num x = Text.pack (printf "%.1f" (x / scale :: Double))

-- | The name in the table and the JSON.
statText :: Stat -> Text
statText Median = "median"
statText P95 = "p95"
statText Max = "max"
