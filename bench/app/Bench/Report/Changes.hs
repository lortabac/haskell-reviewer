-- | The table lines for the Changes view and Affected (D-395): the
-- start-up runs' wait for the answer, then the changes runs. Apart
-- from "Bench.Report", which is long enough. The api/changes and
-- changes/decl times are targets (D-399); the rest is report only.
module Bench.Report.Changes
  ( -- * Table
    startupChangesLines,
    changesRunLines,

    -- * For "Bench.Report.Json"
    DeclSummary (..),
    declAfter,
    declByEntry,
    changesAfter,
    affectedCachedAfter,
    changesRunGc,
    changesRunPhases,
  )
where

import Bench.Changes
  ( AffectedReady (..),
    ChangesPick (..),
    ChangesReady (..),
    DeclCandidate (..),
    Pending (..),
    RenamesSkipped (..),
    inferredCount,
    maxDeclLines,
    movedCount,
    renamedCount,
  )
import Bench.ChangesRun (AffectedCold (..), ChangesRun (..), DeclTime (..))
import Bench.DiffAnswer (DiffKind (..))
import Bench.GcLog
  ( GcRun (..),
    GcSummary (..),
    PhaseGc (..),
    phaseMajors,
    summarizeGc,
  )
import Bench.Report.Format
  ( fmt1,
    fmtKiB,
    fmtMs,
    latencyText,
    latencyUs,
    plural,
    shortLatency,
    showT,
    summaryUs,
  )
import Bench.Startup (ChangesSpans (..), StartupChanges (..), StartupRun (..))
import Bench.Stats (Latency, Summary (..), summarize)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

-- * Table

-- | The start-up runs' Changes lines; none in browse mode.
startupChangesLines :: NonEmpty StartupRun -> [Text]
startupChangesLines runs = case NE.nonEmpty (mapMaybe pair (NE.toList runs)) of
  Nothing -> []
  Just cs ->
    [ "  changes (report only): answer since start "
        <> ms (\(_, c) -> c.readyUs)
        <> ", from the URL "
        <> ms (\(r, c) -> c.readyUs - r.urlUs)
        <> ", after done "
        <> ms (\(r, c) -> c.readyUs - r.doneUs),
      "    line "
        <> med (\(_, c) -> Just c.lineUs)
        <> ", fetch "
        <> med (\(_, c) -> Just c.requestUs)
        <> " ("
        <> fmtKiB (snd (NE.head cs)).wireBytes
        <> " KiB on the wire); at the UI: "
        <> atUiText (snd (NE.head cs)).atUi
        <> " (first run)",
      "    server: waited "
        <> med (spanOf (.waited))
        <> ", compute "
        <> med (spanOf (.total))
        <> " (lines "
        <> med (spanOf (.lines))
        <> ", match "
        <> med (spanOf (.match))
        <> ", renames "
        <> med (spanOf (.renames))
        <> ", other "
        <> med (spanOf (.other))
        <> ", encode "
        <> med (spanOf (.encode))
        <> "), medians"
    ]
    where
      ms f = fmt1 (summarizeMs (NE.map f cs))
      med f = maybe "-" (fmtMs . (.median)) (summaryUs (mapMaybe f (NE.toList cs)))
      spanOf f (_, c) = f c.spans
      atUiText Nothing = "ready already"
      atUiText (Just p) = "pending " <> showT p.ready <> "/" <> showT p.total
  where
    pair r = (r,) <$> r.changes

-- | The list session's pick and the changes runs.
changesRunLines :: Maybe ChangesPick -> [ChangesRun] -> [Text]
changesRunLines Nothing _ = []
changesRunLines (Just pk) runs =
  [ "changes, "
      <> plural (length runs) "run"
      <> " after indexing, ms:",
    "  answer: "
      <> entriesText (length a.entries)
      <> " ("
      <> showT a.notices
      <> " notices, "
      <> showT a.others
      <> " other; "
      <> showT (renamedCount a)
      <> " renamed, "
      <> showT (movedCount a)
      <> " moved, "
      <> showT (inferredCount a)
      <> " inferred; "
      <> showT (length a.moveEntries)
      <> " in module moves), "
      <> fmtKiB pk.bodyBytes
      <> " KiB, "
      <> fmtKiB pk.wireBytes
      <> " KiB on the wire"
      <> skippedText,
    "  api/changes: " <> lat (changesAfter runs),
    "  changes/decl ("
      <> entriesText (length pk.picked)
      <> ", the largest with both sides of at most "
      <> showT maxDeclLines
      <> " lines and a line diff or too-slow; "
      <> showT pk.asked
      <> " asked of "
      <> showT pk.candidates
      <> "): "
      <> lat (map (.us) ds)
      <> tooSlowText
  ]
    <> map declLine (declByEntry (Just pk) runs)
    <> affectedLines
    <> gcLines
  where
    a = pk.answer
    ds = declAfter runs
    lat = maybe "-" latencyText . latencyUs
    skippedText = case a.renamesSkipped of
      [] -> ""
      ss ->
        "; renames skipped: "
          <> Text.intercalate
            ", "
            [s.unitKind <> " " <> showT s.base <> "x" <> showT s.head | s <- ss]
    tooSlowText = case length [() | d <- ds, d.kind == DiffTooSlow] of
      0 -> ""
      n -> "; " <> showT n <> " too-slow"
    declLine d =
      "    "
        <> d.candidate.moduleRef
        <> " "
        <> d.candidate.declId
        <> " ("
        <> showT d.candidate.baseLines
        <> " + "
        <> showT d.candidate.headLines
        <> " lines): "
        <> maybe "-" shortLatency d.latency
    colds = map (.affectedCold) runs
    affectedLines = case NE.nonEmpty colds of
      Nothing -> []
      Just cs ->
        [ "  affected (report only): cold "
            <> fmt1 (summarizeMs (NE.map (.us) cs))
            <> " (scan "
            <> spanMed (.spanUs)
            <> ", head "
            <> spanMed (.headSpanUs)
            <> ", base "
            <> spanMed (.baseSpanUs)
            <> "; request "
            <> spanMed (.requestSpanUs)
            <> ", encode "
            <> spanMed (.encodeSpanUs)
            <> "); cached "
            <> lat (affectedCachedAfter runs)
            <> "; "
            <> showT (NE.head cs).answer.total
            <> " users, "
            <> showT (NE.head cs).answer.shown
            <> " shown"
            <> partialText
        ]
        where
          spanMed f = maybe "-" (fmtMs . (.median)) (summaryUs (mapMaybe f colds))
          partialText = case length (NE.filter (.answer.partial) cs) of
            0 -> ""
            n -> "; partial in " <> plural n "run"
    gcLines =
      [ "  major GC by phase: "
          <> Text.intercalate ", " (map phaseText ps)
          <> maybe
            ""
            (\g -> "; max pause " <> fmtMs (fromInteger g.maxPauseUs))
            (changesRunGc runs)
      | let ps = poolPhases runs,
        not (null ps)
      ]
    phaseText p =
      p.name
        <> " "
        <> showT p.majors
        <> maybe "" (\m -> " (max " <> fmtMs (fromInteger m) <> ")") p.maxMajorUs

-- * For "Bench.Report.Json"

-- | Latency of one picked entry's diffs.
data DeclSummary = DeclSummary
  { candidate :: DeclCandidate,
    latency :: Maybe Latency,
    -- | Of the last answer.
    wireBytes :: Maybe Int
  }

-- | Every @api\/changes\/decl@ request of the changes runs.
declAfter :: [ChangesRun] -> [DeclTime]
declAfter = concatMap (.declTimes)

-- | One summary per picked entry, in pick order (largest first).
declByEntry :: Maybe ChangesPick -> [ChangesRun] -> [DeclSummary]
declByEntry Nothing _ = []
declByEntry (Just pk) runs = map one pk.picked
  where
    ds = declAfter runs
    one c =
      let mine = [d | d <- ds, d.candidate == c]
       in DeclSummary
            { candidate = c,
              latency = latencyUs (map (.us) mine),
              wireBytes = case reverse mine of
                d : _ -> Just d.wireBytes
                [] -> Nothing
            }

-- | @api\/changes@ request times of the changes runs.
changesAfter :: [ChangesRun] -> [Integer]
changesAfter = concatMap (.changesTimes)

-- | Affected request times after the cold one.
affectedCachedAfter :: [ChangesRun] -> [Integer]
affectedCachedAfter = concatMap (.affectedCached)

-- | GC over the changes runs whose @-S@ file had GC lines.
changesRunGc :: [ChangesRun] -> Maybe GcSummary
changesRunGc runs =
  summarizeGc [GcRun r.doneUs g | r <- runs, Just (Right g) <- [r.gc]]

-- | Major collections per phase of one run.
changesRunPhases :: ChangesRun -> [PhaseGc]
changesRunPhases r = case r.gc of
  Just (Right g) -> phaseMajors r.phases g
  _ -> []

-- * Internal

-- | Pooled over runs, in the first run's order.
poolPhases :: [ChangesRun] -> [PhaseGc]
poolPhases runs = case filter (not . null) (map changesRunPhases runs) of
  [] -> []
  firstRun : _ -> map (pool . (.name)) firstRun
  where
    every = concatMap changesRunPhases runs
    pool n =
      PhaseGc
        { name = n,
          majors = sum (map (.majors) same),
          maxMajorUs = case mapMaybe (.maxMajorUs) same of
            [] -> Nothing
            xs -> Just (maximum xs)
        }
      where
        same = [p | p <- every, p.name == n]

-- | "1 entry", "3 entries".
entriesText :: Int -> Text
entriesText 1 = "1 entry"
entriesText n = showT n <> " entries"

-- | In ms, for 'fmt1'.
summarizeMs :: NonEmpty Integer -> Summary
summarizeMs = summarize . NE.map ((/ 1000) . fromInteger)
