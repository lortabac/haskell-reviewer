-- | The benchmark's report, and the stdout table. The JSON is in
-- "Bench.Report.Json".
module Bench.Report
  ( -- * Types
    Report (..),
    Settings (..),
    ToolInfo (..),
    ProjectReport (..),
    SideCount (..),
    FallbackCheck (..),
    NavPattern (..),
    SideTimes (..),
    TextSummary (..),
    SlowPage (..),

    -- * Targets
    projectVerdicts,
    uiUsableGroups,
    budgetPeaks,

    -- * Rendering
    renderTable,

    -- * For "Bench.Report.Json"
    projectSideTimes,
    onDemandTimes,
    searchAfterTimes,
    refsAfter,
    textAfter,
    textFirsts,
    textPagesOf,
    textByQuery,
    diffAfter,
    diffFilesAfter,
    DiffFileSummary (..),
    diffByFile,
    refsDuringTimes,
    firstTimes,
    peakStartup,
    peakSteady,
    peakChanges,
    hwms,
    slowPages,
    idleSlowPages,
    navPatternText,
    routeText,
    gcSummary,
    runPhases,
    roleText,
  )
where

import Bench.Changes (ChangesPick)
import Bench.ChangesRun (ChangesRun (..), DeclTime (..))
import Bench.DiffAnswer (DiffKind (..))
import Bench.DiffFiles
  ( Candidate (..),
    ChangedFile (..),
    DiffFilesAnswer (..),
    DiffPick (..),
    StatusCounts (..),
    statusCounts,
  )
import Bench.Fallbacks
  ( Census,
    Diff (..),
    FallbackVerdict (..),
    Lookup (..),
    NotChecked (..),
    Strictness,
    categoryText,
    countCensus,
    failsBench,
    renderDiff,
  )
import Bench.GcLog
  ( GcRun (..),
    GcSummary (..),
    PhaseGc (..),
    phaseMajors,
    renderGcLogError,
    summarizeGc,
  )
import Bench.IndexLog
  ( ChangedLine (..),
    DiffLog (..),
    IndexDone (..),
    PairingLine (..),
    WorkTreeLine (..),
  )
import Bench.Machine (LoadAvg (..), MachineInfo (..))
import Bench.Mode (Mode (..), Side (..), diffSide, modeText, sideText)
import Bench.ModuleList (OnDemandStatus (..), Sample (..), sampleKindText)
import Bench.Projects (Project (..), Role (..))
import Bench.Queries (RefsQuery (..), textLimitBox, textLimitPage)
import Bench.Refs
  ( RefsSummary (..),
    RefsTime (..),
    byQuery,
    slowdownPercent,
    startedBefore,
  )
import Bench.RefsDuring (RefsDuringRun (..))
import Bench.Report.Changes
  ( changesAfter,
    changesRunLines,
    declAfter,
    startupChangesLines,
  )
import Bench.Report.Format
  ( fmt1,
    fmtDouble,
    fmtKiB,
    fmtMiB,
    fmtMs,
    latencyText,
    latencyUs,
    maxOf,
    plural,
    shortLatency,
    showT,
    summaryUs,
  )
import Bench.RtsStats (RtsStats (..))
import Bench.SearchDuring (QueryTime (..), SearchDuringRun (..))
import Bench.Startup
  ( OnDemand (..),
    StartupRun (..),
    UiParts (..),
  )
import Bench.Stats (Latency (..), Summary (..), latency, summarize)
import Bench.Steady
  ( DiffTime (..),
    PageTime (..),
    Route (..),
    SteadyRun (..),
    TextTime (..),
  )
import Bench.Targets
  ( Target (..),
    Verdict (..),
    changesAfterP95,
    changesDeclAfterP95,
    diffAfterP95,
    memoryBudget,
    navigation,
    navigationIdle,
    navigationSource,
    navigationSourceIdle,
    onDemandModule,
    refsAfterP95,
    renderVerdict,
    searchAfterMedian,
    searchAfterP95,
    sideVerdicts,
    textSearchAfterMedian,
    textSearchAfterP95,
    uiUsable,
    uiUsableBySide,
    urlAndAccepting,
    verdictOf,
  )
import Data.List (nub, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock (UTCTime)
import Text.Printf (printf)

-- * Types

-- | Everything one benchmark invocation produces.
data Report = Report
  { started :: UTCTime,
    label :: Maybe Text,
    settings :: Settings,
    tool :: ToolInfo,
    machine :: MachineInfo,
    loadAtStart :: Maybe LoadAvg,
    -- | One per project and mode, only those that ran to completion. A
    -- failed one (bad pin, a run that errored) is reported on stderr and
    -- left out here; see "Main".
    projects :: [ProjectReport],
    -- | Things to say once, e.g. a mode a project can't run. In the
    -- table and the JSON (@notes@).
    notes :: [Text]
  }

-- | The CLI settings that change the numbers.
data Settings = Settings
  { modes :: [Mode],
    runs :: Int,
    warmup :: Int,
    steadyRuns :: Int,
    searchRuns :: Int,
    refsRuns :: Int,
    -- | Diff mode only (D-395).
    changesRuns :: Int,
    navIdle :: Int,
    -- | @--rts@, split on spaces.
    rtsOpts :: [String],
    censusOnly :: Bool,
    -- | @--fallbacks@, for messages.
    fallbacksFile :: FilePath
  }

-- | What we know about the binary under test.
data ToolInfo = ToolInfo
  { exe :: FilePath,
    -- | First line of @--version@.
    version :: Text,
    gitSha :: Maybe Text,
    gitDirty :: Maybe Bool,
    ghc :: Maybe Text,
    rtsWay :: Maybe Text
  }

-- | One project's runs in one mode. Warm-up runs are already dropped.
-- Any list may be empty (@--runs 0@, @--census-only@, ...).
data ProjectReport = ProjectReport
  { project :: Project,
    mode :: Mode,
    -- | @--diff@'s argument; 'Nothing' in browse mode.
    diffSpec :: Maybe Text,
    -- | Per side, head first.
    sides :: NonEmpty SideCount,
    -- | Listed modules, and those we parse (with a slot), over all
    -- sides.
    modulesListed :: Int,
    modulesParsed :: Int,
    samples :: [Sample],
    -- | Diff mode only: the files the @diff@ phase asks for (D-358).
    diffPick :: Maybe DiffPick,
    -- | Diff mode only: the Changes answer and the entries the changes
    -- runs ask for (D-395).
    changesPick :: Maybe ChangesPick,
    startup :: [StartupRun],
    steady :: [SteadyRun],
    searchDuring :: [SearchDuringRun],
    -- | What the refs runs asked (none for an extra project).
    refsQueries :: [RefsQuery],
    refsDuring :: [RefsDuringRun],
    -- | Diff mode only (D-395).
    changesRuns :: [ChangesRun],
    -- | Browse mode only (D-357).
    fallbacks :: Maybe FallbackCheck,
    -- | Things the human should look at, e.g. a text-only count that
    -- isn't the expected one.
    warnings :: [Text]
  }

-- | One side's module tree.
data SideCount = SideCount
  { side :: Side,
    listed :: Int,
    parsed :: Int
  }

-- | The census against @bench\/fallbacks.txt@. See "Bench.Fallbacks".
data FallbackCheck = FallbackCheck
  { -- | 'Nothing' if no run did the census.
    got :: Maybe Census,
    expected :: Lookup,
    diffs :: [Diff],
    verdict :: FallbackVerdict,
    strictness :: Strictness
  }

-- | How the navigation pages were asked for.
data NavPattern = BackToBack | IdleGaps
  deriving (Eq, Show)

-- | One side's samples over all steady runs: the per-side split for the
-- targets, the table and the JSON, in one place. Times in microseconds.
data SideTimes = SideTimes
  { side :: Side,
    pages :: [Integer],
    idlePages :: [Integer],
    sources :: [Integer],
    idleSources :: [Integer],
    search :: [Integer],
    refs :: [RefsTime],
    -- | Text searches after the load, limit 8.
    text :: [TextTime],
    -- | The first text search of each run: it loads the store.
    textFirst :: [TextTime],
    -- | Text searches with the results page's limit.
    textPages :: [TextTime]
  }

-- | 'SideTimes' for each side of the project's mode, head first.
projectSideTimes :: ProjectReport -> [SideTimes]
projectSideTimes pr = map one (NE.toList (NE.map (.side) pr.sides))
  where
    one s =
      SideTimes
        { side = s,
          pages = pageUs s (.pages),
          idlePages = pageUs s (.idlePages),
          sources = pageUs s (.sources),
          idleSources = pageUs s (.idleSources),
          search = [q.us | r <- pr.steady, q <- r.searchTimes, q.side == s],
          refs = [t | t <- refsAfter pr, t.side == s],
          text = [t | t <- textAfter pr, t.side == s],
          textFirst = [t | t <- textFirsts pr, t.side == s],
          textPages = [t | t <- textPagesOf pr, t.side == s]
        }
    pageUs s field = [p.us | r <- pr.steady, p <- field r, p.side == s]

-- * Targets

-- | The targets this project's runs can say something about. The
-- start-up ones have no side (but UI usable in diff mode: head's runs,
-- D-395); the others one verdict per side (D-357).
projectVerdicts :: ProjectReport -> [Verdict]
projectVerdicts pr =
  catMaybes [verdictOf urlAndAccepting (map (.serveUs) pr.startup)]
    <> uiVerdict
    <> catMaybes [verdictOf onDemandModule (onDemandTimes pr)]
    <> bySide navigation (.pages)
    <> bySide navigationIdle (.idlePages)
    <> bySide navigationSource (.sources)
    <> bySide navigationSourceIdle (.idleSources)
    <> bySide searchAfterMedian (.search)
    <> bySide searchAfterP95 (.search)
    <> bySide refsAfterP95 (map (.us) . (.refs))
    <> bySide textSearchAfterMedian (map (.us) . (.text))
    <> bySide textSearchAfterP95 (map (.us) . (.text))
    -- A diff has both sides in it: no side.
    <> catMaybes [verdictOf diffAfterP95 (map (.us) (diffAfter pr))]
    -- The Changes view's requests, both sides in one answer (D-399).
    <> catMaybes [verdictOf changesAfterP95 (changesAfter pr.changesRuns)]
    <> catMaybes
      [verdictOf changesDeclAfterP95 (map (.us) (declAfter pr.changesRuns))]
    <> catMaybes [memoryBudget pr.project.role >>= (`verdictOf` budgetPeaks pr)]
  where
    uiVerdict = case uiUsableGroups pr of
      g : _ -> sideVerdicts (uiUsable pr.project.role) [g]
      [] -> []
    bySide t f = sideVerdicts t [(diffSide st.side, f st) | st <- projectSideTimes pr]

-- | UI usable per side of the first page, head first (D-395). Browse
-- mode: one group, no side.
uiUsableGroups :: ProjectReport -> [(Maybe Side, [Integer])]
uiUsableGroups pr =
  uiUsableBySide
    (NE.map (.side) pr.sides)
    [(r.parts.moduleSide, r.uiUsableUs) | r <- pr.startup]

-- | max_mem_in_use of every run: the §10.2 budget's samples (D-395).
budgetPeaks :: ProjectReport -> [Integer]
budgetPeaks pr =
  map (.rts.peakMemBytes) pr.startup
    <> map (.rts.peakMemBytes) pr.steady
    <> map (.rts.peakMemBytes) pr.changesRuns

onDemandTimes :: ProjectReport -> [Integer]
onDemandTimes pr = [o.us | r <- pr.startup, Just o <- [r.onDemand], o.status == Counted]

searchAfterTimes :: ProjectReport -> [Integer]
searchAfterTimes pr = map (.us) (concatMap (.searchTimes) pr.steady)

refsAfter :: ProjectReport -> [RefsTime]
refsAfter pr = concatMap (.refsTimes) pr.steady

-- | Text searches with the box's limit, after the first (the load).
textAfter :: ProjectReport -> [TextTime]
textAfter pr = concatMap (.textTimes) pr.steady

-- | The first text search of each run and side: it loads the store.
textFirsts :: ProjectReport -> [TextTime]
textFirsts pr = concatMap (.textFirst) pr.steady

-- | Text searches with the results page's limit.
textPagesOf :: ProjectReport -> [TextTime]
textPagesOf pr = concatMap (.textPages) pr.steady

-- | @api\/diff@ requests of the steady runs.
diffAfter :: ProjectReport -> [DiffTime]
diffAfter pr = concatMap (.diffTimes) pr.steady

-- | @api\/diff-files@ request times of the steady runs.
diffFilesAfter :: ProjectReport -> [Integer]
diffFilesAfter pr = concatMap (.diffFilesTimes) pr.steady

-- | Latency of one picked file's diffs, with its sizes.
data DiffFileSummary = DiffFileSummary
  { candidate :: Candidate,
    latency :: Maybe Latency,
    -- | Of the last answer.
    wireBytes :: Maybe Int
  }

-- | One summary per picked file, in pick order (largest first).
diffByFile :: ProjectReport -> [DiffFileSummary]
diffByFile pr = case pr.diffPick of
  Nothing -> []
  Just pk -> map one pk.picked
  where
    ds = diffAfter pr
    one c =
      let mine = [d | d <- ds, d.path == c.file.path]
       in DiffFileSummary
            { candidate = c,
              latency = latencyUs (map (.us) mine),
              wireBytes = case reverse mine of
                d : _ -> Just d.wireBytes
                [] -> Nothing
            }

-- | Latency over all samples of one query on one side; counts from the
-- last sample (they don't change after indexing).
data TextSummary = TextSummary
  { side :: Side,
    query :: Text,
    latency :: Latency,
    total :: Int,
    files :: Int,
    sent :: Int,
    wireBytes :: Int
  }

-- | One summary per side and query, in first-seen order.
textByQuery :: [TextTime] -> [TextSummary]
textByQuery ts = mapMaybe one (nub [(t.side, t.query) | t <- ts])
  where
    one (s, q) = do
      mine <- NE.nonEmpty [t | t <- ts, t.side == s, t.query == q]
      let lastOne = NE.last mine
      Just
        TextSummary
          { side = s,
            query = q,
            latency = latency (NE.map (fromInteger . (.us)) mine),
            total = lastOne.total,
            files = lastOne.files,
            sent = lastOne.sent,
            wireBytes = lastOne.wireBytes
          }

-- * Rendering: the table

-- | The table printed on stdout.
renderTable :: Report -> Text
renderTable report =
  Text.unlines $
    [heading, settingsLine, nofileLine, "load average at start: " <> loadText start]
      <> map ("note: " <>) report.notes
      <> concatMap (projectSection st.fallbacksFile) report.projects
      <> targetLines
      <> watchLines
      <> smallRunsNote
  where
    st = report.settings
    start = report.loadAtStart
    heading = "haskell-reviewer bench" <> maybe "" (" - " <>) report.label
    settingsLine
      | st.censusOnly = "census only"
      | otherwise =
          "modes: "
            <> Text.intercalate "," (map modeText st.modes)
            <> "; runs: "
            <> showT st.runs
            <> " start-up + "
            <> showT st.warmup
            <> " warm-up, "
            <> showT st.steadyRuns
            <> " steady, "
            <> showT st.searchRuns
            <> " search-during, "
            <> showT st.refsRuns
            <> " refs-during, "
            <> showT st.changesRuns
            <> " changes; RTS: "
            <> rtsText
    rtsText
      | null st.rtsOpts = "product defaults"
      | otherwise = Text.pack (unwords st.rtsOpts)
    -- A high RLIMIT_NOFILE makes every process spawn slower (D-85).
    nofileLine =
      "RLIMIT_NOFILE: soft="
        <> maybe "unlimited" showT report.machine.nofileSoft
        <> " hard="
        <> maybe "unlimited" showT report.machine.nofileHard
    targetLines = case concatMap verdictLines report.projects of
      [] -> []
      ls ->
        [ "",
          "Targets (SPEC §10.1, §10.2, D-208, D-303, D-308, D-357, D-358, D-395, D-399; \
          \a MISS never fails the bench, §10.3):"
        ]
          <> ls
    verdictLines pr =
      ["  " <> renderVerdict (verdictName pr v) v | v <- projectVerdicts pr]
    watchLines = case concatMap watchLine report.projects of
      [] -> []
      ls -> ["", "Watch (report only, D-395):"] <> ls
    watchLine pr = case summaryUs (map (.serveUs) pr.startup) of
      Nothing -> []
      Just s ->
        [ "  "
            <> runName pr
            <> ": URL + accepting median "
            <> fmtMs s.median
            <> " ms; idle-gap pages ≥ 100 ms: "
            <> showT (length idle)
            <> worstText
        ]
        where
          idle = idleSlowPages pr
          worstText = case take 3 idle of
            [] -> ""
            ws -> " (" <> Text.intercalate ", " (map slowText ws) <> ")"
          slowText p =
            routeText p.route
              <> " "
              <> sidePrefix p.side
              <> p.ref
              <> " "
              <> fmtMs (fromInteger p.us)
    smallRunsNote
      | not st.censusOnly && st.runs < 3 = ["", "with --runs < 3, medians mean little"]
      | otherwise = []

-- | A @--diff@ argument with short shas, for the table: the JSON has
-- them in full.
shortSpec :: Text -> Text
shortSpec = Text.intercalate ".." . map (Text.take 8) . Text.splitOn ".."

-- | "base:" before a ref in diff mode, nothing in browse mode.
sidePrefix :: Side -> Text
sidePrefix = maybe "" ((<> ":") . sideText) . diffSide

-- | "pandoc", "pandoc range", "pandoc range base": the project, its mode
-- if not browse, the side if any.
verdictName :: ProjectReport -> Verdict -> Text
verdictName pr v = Text.unwords ([runName pr] <> maybe [] (pure . sideText) v.side)

-- | "pandoc", "pandoc range": the project, its mode if not browse.
runName :: ProjectReport -> Text
runName pr = Text.unwords ([pr.project.name] <> [modeText pr.mode | pr.mode /= Browse])

projectSection :: FilePath -> ProjectReport -> [Text]
projectSection fallbacksFile pr =
  [ "",
    "== "
      <> pr.project.name
      <> " ("
      <> roleText pr.project.role
      <> ", "
      <> modeText pr.mode
      <> maybe "" (\d -> " --diff " <> shortSpec d) pr.diffSpec
      <> ", "
      <> showT pr.modulesListed
      <> " modules listed, "
      <> showT pr.modulesParsed
      <> " parsed"
      <> sidesText
      <> ")"
  ]
    <> startupLines pr
    <> steadyLines pr
    <> changesRunLines pr.changesPick pr.changesRuns
    <> searchDuringLines pr
    <> refsDuringLines pr
    <> maybe [] (fallbackLines fallbacksFile) pr.fallbacks
    <> memoryLines pr
    <> map ("warning: " <>) pr.warnings
  where
    sidesText = case pr.mode of
      Browse -> ""
      _ ->
        "; "
          <> Text.intercalate
            ", "
            [ sideText c.side <> " " <> showT c.listed <> "/" <> showT c.parsed
            | c <- NE.toList pr.sides
            ]

startupLines :: ProjectReport -> [Text]
startupLines pr = case NE.nonEmpty pr.startup of
  Nothing -> []
  Just runs ->
    [ "start-up, " <> plural (length runs) "run" <> ", ms, median [min-max]:",
      "  URL " <> ms1 (.urlUs) runs <> " | accepting " <> ms1 (.serveUs) runs,
      "  UI usable "
        <> ms1 (.uiUsableUs) runs
        -- The target is over head's runs (D-395): this line is not it.
        <> (if pr.mode == Browse then "" else " (all runs)")
        <> " ("
        <> fmtKiB (NE.head runs).uiWireBytes
        <> " KiB on the wire, first run)"
    ]
      <> baseUiLine
      <> [ "    shell "
             <> msMedian (.serveUs) runs
             <> ", assets "
             <> msMedian (.parts.assetsUs) runs
             <> ", prefs "
             <> msMedian (.parts.prefsUs) runs
             <> maybeMedian ", session " (.parts.sessionUs)
             <> ", modules "
             <> msMedian (.parts.modulesUs) runs
             <> ", search "
             <> msMedian (.parts.searchUs) runs
             <> maybe
               ""
               (\s -> ", module " <> fmtMs s.median)
               (summaryUs (mapMaybe (.parts.moduleUs) (NE.toList runs)))
             <> ", files "
             <> msMedian (.filesUs) runs
             <> maybeMedian ", diff-files (not in UI usable) " (.parts.diffFilesUs)
             <> " (first search partial in "
             <> showT (length (NE.filter (.searchPartial) runs))
             <> ")",
           "  on-demand module: " <> onDemandText,
           "  indexing done (harness) "
             <> ms1 (.doneUs) runs
             <> " | product "
             <> fmt1 (summarize (NE.map (fromInteger . (.done.ms)) runs))
             <> maybe
               ""
               (\s -> " | span " <> fmtMs s.median)
               (summaryUs (mapMaybe (.indexingSpanUs) (NE.toList runs))),
           "  done line: "
             <> showT d.modules
             <> " modules, "
             <> showT d.ready
             <> " ready, "
             <> showT d.failed
             <> " failed, "
             <> showT d.textOnly
             <> " text only (first run)",
           "  stop " <> ms1 (.stopUs) runs
         ]
      <> diffLogLines
      <> startupChangesLines runs
    where
      d = (NE.head runs).done
      -- Diff mode: UI usable's target is over head's runs (D-395).
      baseUiLine =
        [ "    base's page ("
            <> plural (length xs) "run"
            <> ", not a target): "
            <> fmt1 (summarize (NE.map ((/ 1000) . fromInteger) ne))
        | (Just Base, xs) <- uiUsableGroups pr,
          Just ne <- [NE.nonEmpty xs]
        ]
      -- The counts of the first run; the pairing time over all runs.
      -- No line if none came (the warnings say so).
      firstLog = (NE.head runs).diffLog
      diffLogLines = case catMaybes
        [ changedText <$> firstLog.changed,
          pairingText <$> firstLog.pairing,
          workTreeText <$> firstLog.workTree
        ] of
        [] -> []
        parts -> ["  diff (counts of the first run): " <> Text.intercalate "; " parts]
      changedText c =
        "changed " <> showT c.head <> " on head, " <> showT c.base <> " on base"
      pairingText p =
        "pairing "
          <> showT p.changed
          <> " changed, "
          <> showT p.renamed
          <> " renamed"
          <> maybe "" (", " <>) (Text.pack <$> p.limit)
          <> maybe
            ""
            (\x -> " in " <> fmtMs x.median <> " ms (median)")
            (summaryUs (mapMaybe (.pairingSpanUs) (NE.toList runs)))
      workTreeText w =
        "working tree "
          <> showT w.entries
          <> " entries, "
          <> showT w.hashed
          <> " hashed, "
          <> showT w.fromDisk
          <> " read from disk"
      onDemandText = case latencyUs (onDemandTimes pr) of
        Nothing -> "no sample (indexing always done first)" <> excluded
        Just l -> latencyText l <> excluded <> "; " <> sampleText
      excluded = case statusCount IndexedBefore of
        0 -> ""
        n -> " (" <> showT n <> " asked after indexing, left out)"
      statusCount st =
        length [() | r <- NE.toList runs, Just o <- [r.onDemand], o.status == st]
      sampleText =
        Text.intercalate
          ", "
          [sampleKindText s.kind <> " " <> sampleSide s <> s.ref | s <- pr.samples]
      sampleSide s = sidePrefix s.side
      maybeMedian label field =
        maybe
          ""
          (\x -> label <> fmtMs x.median)
          (summaryUs (mapMaybe field (NE.toList runs)))

steadyLines :: ProjectReport -> [Text]
steadyLines pr = case pr.steady of
  [] -> []
  runs ->
    [ "steady, "
        <> plural (length runs) "run"
        <> " after indexing, ms"
        <> perQueryNote
        <> ":"
    ]
      <> concatMap sideLines (projectSideTimes pr)
      <> diffLines pr
      <> slowLines
      <> gcLines
      <> phaseLines
      <> gcWarnings
  where
    -- The same lines for each side; " (base)" after the name in diff
    -- mode. The refs and text search lines per query on the first side
    -- only (the JSON has them all), else the table gets long.
    firstSide = NE.head (NE.map (.side) pr.sides)
    perQueryNote = case pr.mode of
      Browse -> ""
      _ -> " (per-query lines: " <> sideText firstSide <> " only; the JSON has both)"
    sideLines st =
      [ "  navigation back to back" <> sfx <> ": " <> lat st.pages,
        "  navigation with idle gaps" <> sfx <> ": " <> lat st.idlePages,
        "  source back to back" <> sfx <> ": " <> lat st.sources,
        "  source with idle gaps" <> sfx <> ": " <> lat st.idleSources,
        "  search" <> sfx <> ": " <> lat st.search
      ]
        <> refsLines
        <> textLines
      where
        sfx = maybe "" (\d -> " (" <> sideText d <> ")") (diffSide st.side)
        lat = maybe "-" latencyText . latencyUs
        refsLines
          | null pr.refsQueries = []
          | otherwise =
              ("  refs" <> sfx <> ": " <> lat (map (.us) st.refs))
                : perQuery (map refsQueryLine (byQuery pr.refsQueries st.refs))
        textLines = case st.text of
          [] -> []
          ts ->
            [ "  text search (limit "
                <> showT textLimitBox
                <> ", after the load)"
                <> sfx
                <> ": "
                <> lat (map (.us) ts),
              "    first (loads the store): "
                <> Text.intercalate
                  ", "
                  [fmtMs (fromInteger t.us) | t <- st.textFirst]
                <> "; page (limit "
                <> showT textLimitPage
                <> "): "
                <> maybe "-" shortLatency (latencyUs (map (.us) st.textPages))
            ]
              <> perQuery (map textQueryLine (textByQuery ts))
              <> perQuery
                [ "    page "
                    <> quoted q.query
                    <> ": "
                    <> fmtMs q.latency.median
                    <> ", sent "
                    <> showT q.sent
                    <> ", "
                    <> fmtKiB q.wireBytes
                    <> " KiB"
                | q <- textByQuery st.textPages
                ]
        perQuery ls = if st.side == firstSide then ls else []
    refsQueryLine q =
      "    "
        <> q.query.moduleRef
        <> " "
        <> q.query.decl
        <> ": "
        <> shortLatency q.latency
        <> "; total "
        <> showT q.total
        <> ", sent "
        <> showT q.sent
        <> ", "
        <> fmtKiB q.wireBytes
        <> " KiB"
    textQueryLine q =
      "    "
        <> quoted q.query
        <> ": "
        <> shortLatency q.latency
        <> "; total "
        <> plural q.total "line"
        <> " in "
        <> plural q.files "file"
    quoted q = "\"" <> q <> "\""
    phaseLines = case phaseSummary pr.steady of
      [] -> []
      ps -> ["  major GC by phase: " <> Text.intercalate ", " (map phaseText ps)]
    phaseText p =
      p.name
        <> " "
        <> showT p.majors
        <> maybe "" (\m -> " (max " <> fmtMs (fromInteger m) <> ")") p.maxMajorUs
    slow = slowPages pr
    slowLines
      | null slow = []
      | otherwise =
          ("  pages over 100 ms: " <> showT (length slow))
            : map slowLine (take 10 slow)
    slowLine p =
      "    "
        <> navPatternText p.pattern
        <> " "
        <> routeText p.route
        <> " "
        <> sidePrefix p.side
        <> p.ref
        <> " "
        <> fmtMs (fromInteger p.us)
    gcWarnings =
      [ "  warning: steady run " <> showT i <> ": " <> Text.pack (renderGcLogError e)
      | (i, Just (Left e)) <- zip [1 :: Int ..] (map (.gc) pr.steady)
      ]
    gcLines = case gcSummary pr.steady of
      Nothing -> []
      Just g ->
        [ "  GC: "
            <> showT g.collections
            <> " pauses, "
            <> showT g.majors
            <> " major ("
            <> showT g.majorsAfter
            <> " after indexing); max "
            <> fmtMs (fromInteger g.maxPauseUs)
            <> ", max major "
            <> fmtMs (fromInteger g.maxMajorPauseUs)
            <> ", p99 "
            <> fmtMs (fromInteger g.p99PauseUs)
            <> "; max major after indexing "
            <> maybe "-" (fmtMs . fromInteger) g.maxMajorAfterUs
            <> ", max live after indexing "
            <> maybe "-" fmtMiB g.maxLiveAfterBytes
            <> " MiB",
          "      max during indexing "
            <> maybe "-" (fmtMs . fromInteger) g.maxDuringUs
            <> ", after "
            <> maybe "-" (fmtMs . fromInteger) g.maxAfterUs
            <> "; paused "
            <> fmtMs (fromInteger g.pausedUs)
            <> " in total"
        ]

-- | Diff mode (D-358): api/diff-files and the diffs of the picked files.
diffLines :: ProjectReport -> [Text]
diffLines pr = case pr.diffPick of
  Nothing -> []
  Just pk ->
    [ "  diff-files: "
        <> lat (diffFilesAfter pr)
        <> "; "
        <> filesText pk.answer,
      "  diff ("
        <> plural (length pk.picked) "file"
        <> ", the largest modified or renamed with a line diff or too-slow, plain; "
        <> showT pk.asked
        <> " asked of "
        <> showT pk.candidates
        <> "): "
        <> lat (map (.us) ds)
        <> tooSlowText
    ]
      <> map fileLine (diffByFile pr)
  where
    ds = diffAfter pr
    lat = maybe "-" latencyText . latencyUs
    tooSlowText = case length [() | d <- ds, d.kind == DiffTooSlow] of
      0 -> ""
      n -> "; " <> showT n <> " too-slow"
    filesText a =
      let c = statusCounts a.files
       in plural (length a.files) "file"
            <> " ("
            <> showT c.added
            <> " added, "
            <> showT c.removed
            <> " removed, "
            <> showT c.modified
            <> " modified, "
            <> showT c.renamed
            <> " renamed)"
            <> (if a.renameLimitHit then ", rename limit hit" else "")
            <> (if a.truncated then ", truncated" else "")
            <> maybe "" (\n -> "; outside ROOT " <> showT n) a.outsideTotal
    fileLine f =
      "    "
        <> maybe "" (<> " -> ") f.candidate.file.oldPath
        <> f.candidate.file.path
        <> " ("
        <> fmtKiB (fromInteger f.candidate.baseBytes)
        <> " + "
        <> fmtKiB (fromInteger f.candidate.headBytes)
        <> " KiB): "
        <> maybe "-" shortLatency f.latency

searchDuringLines :: ProjectReport -> [Text]
searchDuringLines pr = case pr.searchDuring of
  [] -> []
  runs ->
    [ "search during indexing, "
        <> plural (length runs) "run"
        <> ", report only, ms: "
        <> maybe "-" latencyText (latencyUs [q.us | q <- qs, q.partial])
        <> "; "
        <> showT (length qs)
        <> " queries, "
        <> showT (length (filter (.partial) qs))
        <> " partial"
    ]
    where
      qs = concatMap (.queryTimes) runs

refsDuringLines :: ProjectReport -> [Text]
refsDuringLines pr = case pr.refsDuring of
  [] -> []
  runs ->
    [ "refs during indexing, "
        <> plural (length runs) "run"
        <> ", report only, ms: "
        <> maybe "-" latencyText (latencyUs (map (.us) during))
        <> "; "
        <> showT (length (filter (.partial) during))
        <> " of them partial",
      "  first answer median "
        <> maybe "-" fmtMs (median (firstTimes runs))
        <> "; rounds "
        <> Text.intercalate ", " (map (showT . (.rounds)) runs)
        <> maybe "" (\x -> "; indexing " <> signed x <> "% vs start-up") slowdown
    ]
    where
      during = refsDuringTimes runs
      median xs = (.median) <$> summaryUs xs
      slowdown = do
        base <- median (map (.done.ms) pr.startup)
        slow <- median (map (.done.ms) runs)
        slowdownPercent base slow
      signed x = (if x >= 0 then "+" else "") <> fmtDouble x

-- | Refs answers of refs-during runs whose request started before the
-- done line.
refsDuringTimes :: [RefsDuringRun] -> [RefsTime]
refsDuringTimes runs = [t | r <- runs, t <- r.refsTimes, startedBefore r.doneUs t]

-- | The first answer of each run: it waits for its home module.
firstTimes :: [RefsDuringRun] -> [Integer]
firstTimes runs = [t.us | r <- runs, t : _ <- [r.refsTimes]]

fallbackLines :: FilePath -> FallbackCheck -> [Text]
fallbackLines file fc =
  ( "fallbacks: "
      <> verdictText
      <> (if failsBench fc.strictness fc.verdict then " (fails the bench)" else "")
      <> maybe "" (\c -> "; got: " <> countsText c) fc.got
  )
    : map ("  " <>) (concatMap renderDiff fc.diffs)
  where
    path = Text.pack file
    verdictText = case fc.verdict of
      NotCheckedBecause NoRowForProject -> "not checked, no row in " <> path
      NotCheckedBecause (OtherShasOnly shas) ->
        "not checked, "
          <> path
          <> " has this project only at "
          <> Text.intercalate ", " shas
          <> ", not at the pinned sha: add a row (--census-only)"
      NotCheckedBecause NoCensusRun -> "not checked, no census ran (--steady-runs 0)"
      AsExpected -> "as expected"
      Mismatch -> "MISMATCH"
      TooSlowDiffers -> "too-slow differs (warning)"
    countsText census
      | Map.null census = "none"
      | otherwise =
          Text.intercalate
            ", "
            [categoryText c <> " " <> showT n | (c, n) <- Map.toList (countCensus census)]

memoryLines :: ProjectReport -> [Text]
memoryLines pr =
  case NE.nonEmpty (map (.rts) pr.startup <> map (.rts) pr.steady) of
    Nothing -> []
    Just rs ->
      [ "memory, MiB, max over runs: max_mem_in_use start-up "
          <> orDash (peakStartup pr)
          <> " / steady "
          <> orDash (peakSteady pr)
          <> changesText
          <> ", max_live "
          <> orDash (maxOf (mapMaybe (.maxLiveBytes) (NE.toList rs)))
          <> ", idle RSS after indexing "
          <> orDash (maxOf (mapMaybe (.idleRssBytes) pr.startup))
          <> " / after the steady work "
          <> orDash (maxOf (mapMaybe (.idleRssBytes) pr.steady))
          <> ", peak RSS "
          <> orDash (maxOf (hwms pr))
          <> " (at done "
          <> orDash (maxOf (mapMaybe (.hwmAtDoneBytes) pr.steady))
          <> ")"
      ]
      where
        orDash = maybe "-" fmtMiB
        changesText = case pr.changesRuns of
          [] -> ""
          _ -> " / changes " <> orDash (peakChanges pr)

-- | max_mem_in_use of the start-up runs (@-t@, bytes) and of the
-- steady and changes ones (@-S@, MiB steps).
peakStartup, peakSteady, peakChanges :: ProjectReport -> Maybe Integer
peakStartup pr = maxOf (map (.rts.peakMemBytes) pr.startup)
peakSteady pr = maxOf (map (.rts.peakMemBytes) pr.steady)
peakChanges pr = maxOf (map (.rts.peakMemBytes) pr.changesRuns)

-- | Peak RSS of the start-up and steady runs that have one.
hwms :: ProjectReport -> [Integer]
hwms pr = mapMaybe (.hwmBytes) pr.startup <> mapMaybe (.hwmBytes) pr.steady

-- | A page over the navigation limit.
data SlowPage = SlowPage
  { side :: Side,
    pattern :: NavPattern,
    route :: Route,
    ref :: Text,
    us :: Integer
  }

-- | Pages over the navigation limit, worst first.
slowPages :: ProjectReport -> [SlowPage]
slowPages pr =
  sortOn
    (Down . (.us))
    ( [ SlowPage p.side BackToBack p.route p.ref p.us
      | p <- concatMap (\r -> r.pages <> r.sources) pr.steady,
        slow p
      ]
        <> [ SlowPage p.side IdleGaps p.route p.ref p.us
           | p <- concatMap (\r -> r.idlePages <> r.idleSources) pr.steady,
             slow p
           ]
    )
  where
    slow p = p.us >= navigation.limit

-- | The idle-gap pages over the limit, worst first: a watch item (D-395).
idleSlowPages :: ProjectReport -> [SlowPage]
idleSlowPages pr = [p | p <- slowPages pr, p.pattern == IdleGaps]

navPatternText :: NavPattern -> Text
navPatternText BackToBack = "back-to-back"
navPatternText IdleGaps = "idle"

routeText :: Route -> Text
routeText ModuleRoute = "module"
routeText SourceRoute = "source"

-- | Pooled over the steady runs whose @-S@ file had GC lines.
gcSummary :: [SteadyRun] -> Maybe GcSummary
gcSummary runs = summarizeGc [GcRun r.doneUs g | r <- runs, Just (Right g) <- [r.gc]]

-- | Major collections per phase of one run, if its @-S@ file had GC
-- lines.
runPhases :: SteadyRun -> [PhaseGc]
runPhases r = case r.gc of
  Just (Right g) -> phaseMajors r.phases g
  _ -> []

-- | 'runPhases' pooled over runs: counts added, the max of the maxes.
-- In the first run's order: every run has the same phases.
phaseSummary :: [SteadyRun] -> [PhaseGc]
phaseSummary runs = case filter (not . null) (map runPhases runs) of
  [] -> []
  firstRun : _ -> map (pool . (.name)) firstRun
  where
    everyPhase = concatMap runPhases runs
    pool n =
      PhaseGc
        { name = n,
          majors = sum (map (.majors) same),
          maxMajorUs = maxOf (mapMaybe (.maxMajorUs) same)
        }
      where
        same = [p | p <- everyPhase, p.name == n]

-- * Rendering: helpers

-- | Median [min-max] of a microseconds field, in ms.
ms1 :: (StartupRun -> Integer) -> NonEmpty StartupRun -> Text
ms1 field runs = fmt1 (summarize (NE.map ((/ 1000) . fromInteger . field) runs))

msMedian :: (StartupRun -> Integer) -> NonEmpty StartupRun -> Text
msMedian field runs = fmtMs (summarize (NE.map (fromInteger . field) runs)).median

loadText :: Maybe LoadAvg -> Text
loadText Nothing = "unknown"
loadText (Just l) = Text.pack (printf "%.2f %.2f %.2f" l.one l.five l.fifteen)

roleText :: Role -> Text
roleText Small = "small"
roleText Typical = "typical"
roleText Large = "large"
roleText Extra = "extra"
