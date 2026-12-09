-- | The Changes view's background job (diff mode): wait for the changed
-- modules, compute the semantic diff, encode it, fill the slot
-- (SPEC §11.4.8, D-386). See Note [Changes job].
module HaskellReviewer.App.Changes
  ( -- * Types
    ChangesJob (..),
    ChangesEnv (..),
    Computed (..),
    Counts (..),
    Stages (..),
    Stage (..),

    -- * Running
    runChangesJob,
    computeChanges,

    -- * Warm-up
    warmUpChanges,
  )
where

import Control.Concurrent.STM (atomically)
import Control.Exception
  ( SomeAsyncException,
    SomeException,
    evaluate,
    fromException,
    onException,
    throwIO,
    try,
  )
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock (UTCTime)
import HaskellReviewer.Core.DeclSimilarity (RenameThreshold)
import HaskellReviewer.Core.LineDiff (LineDiff (..), Whitespace (..))
import HaskellReviewer.Core.ModuleModel (ParsedModule (..))
import HaskellReviewer.Core.Modules (ModuleId, ModuleIndex (..))
import HaskellReviewer.Core.RelPath (RelPath)
import HaskellReviewer.Core.Renames qualified as Renames
import HaskellReviewer.Core.SemanticDiff
  ( Change (..),
    ChangedEntry (..),
    DeclRef (..),
    Entry (..),
    EntryChange (..),
    EntryList (..),
    ModulePair (..),
    ModuleSide (..),
    OnBoth (..),
    PairSides (..),
    ParsedSide (..),
    SideContent (..),
    TextDiff (..),
    forceEntryList,
    forceMatched,
    linkMatched,
    matchModules,
    touchedModules,
    warmUpSemanticDiff,
  )
import HaskellReviewer.Core.SemanticDiff.Affected (affectedPlan, forceAffectedPlan)
import HaskellReviewer.Core.SemanticDiff.Components
  ( MergedEntry (..),
    MergedNotice (..),
    forceMerged,
    mergeComponents,
    mergeNotices,
    mergeOthers,
    moveEntries,
  )
import HaskellReviewer.Core.SemanticDiff.DeclDiff (warmUpDeclDiff)
import HaskellReviewer.Core.SemanticDiff.HeadMarks
  ( HeadSource (..),
    headCode,
    headMarks,
    warmUpHeadMarks,
  )
import HaskellReviewer.Core.SemanticDiff.Other (forceOthers, otherChanges)
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.SourceText (SourceLines, sourceLines)
import HaskellReviewer.Core.Tokens (Tokens)
import HaskellReviewer.Effects.Clock
  ( Clock (..),
    Nanoseconds (..),
    elapsed,
  )
import HaskellReviewer.Effects.DiffLimit
  ( GuardedDiff (..),
    changesDiffBudget,
    diffTimeLimit,
    guardedLineDiff,
  )
import HaskellReviewer.Effects.Log (Logger, exceptionMessage, logInfo, logVerbose)
import HaskellReviewer.Effects.Trace (Span (..), Tracer (..))
import HaskellReviewer.Server.Affected (warmUpAffectedRoute)
import HaskellReviewer.Server.Changes (warmUpChangesRoute)
import HaskellReviewer.Server.Wire.Changes
  ( ChangesView (..),
    EntryView (..),
    encodeChanges,
    warmUpChangesWire,
  )
import HaskellReviewer.Session.Changes
  ( ChangesProblem (..),
    ChangesReady (..),
    ChangesSlot,
    FileSource (..),
    Watch (..),
    WatchSide (..),
    awaitWatched,
    buildPairs,
    declTargets,
    finishChanges,
    forceDecls,
    newChangesReady,
    slotSide,
  )
import HaskellReviewer.Session.Index (slotView, withRequest)
import HaskellReviewer.Session.Snapshot (Snapshot (..))

{- Note [Changes job]

SPEC §10.2, §11.4.8, D-386. In diff mode, once both sides are built
and paired, each generation gets one job, in a thread next to its
indexing (Note [Listing after the URL] in "HaskellReviewer.App.Run"):

1. Wait for every changed module of both sides to be done, one by
   one, without asking for any: they are first in the queues already
   (D-317). Done is Ready or Failed.
2. Then, inside 'withRequest' on head's index (a worker parks):
   - read the slots: a module that parsed is parsed, any other is
     not parsed;
   - pair the modules by id; the line diff of each module on both
     sides, both parsed: one at a time, with the per-file limit and a
     budget for all of them (Note [Diff time limit] in
     "HaskellReviewer.Effects.DiffLimit"). One thread on purpose: no
     shared thunks between diffs (Q-RTS-BLACKHOLE);
   - the core, stage by stage ('matchModules', 'linkMatched',
     'otherChanges' in "HaskellReviewer.Core.SemanticDiff"), each
     forced, so the log can say where the time went;
   - a file in several components: its entries and other changes
     merged (Note [Components] in
     "HaskellReviewer.Core.SemanticDiff.Components");
   - the heads: code and marks (Note [Changes view] in
     "HaskellReviewer.Server.Wire.Changes"). A module side's lines are
     cut once;
   - the decls for api/changes/decl: each entry's sides by module and
     id, with the module side's text (the slot's, shared);
   - the Affected plan for api/changes/affected (Note [Affected] in
     "HaskellReviewer.Core.SemanticDiff.Affected");
   - encode and force the body, the decls and the plan (the merge too:
     in the encode stage).
3. Fill the slot, then log and trace (after: a slow trace file can't
   hold up requests).

A crash logs one line and fills the slot with ChangesCrashed: the route
answers 500. A cancel (a reload swapped in a new generation, or
shutdown) fills it with ChangesStopped and goes on.
-}

-- | What a generation's job needs.
data ChangesJob = ChangesJob
  { slot :: ChangesSlot,
    -- | Both sides, built.
    sides :: Pair Snapshot,
    -- | The changed modules, in the slot already.
    watch :: Watch,
    -- | The pairing's changes, for Other changes.
    fileChanges :: [Renames.Change],
    threshold :: RenameThreshold
  }

-- | What running a job needs.
data ChangesEnv = ChangesEnv
  { clock :: Clock,
    logger :: Logger,
    tracer :: Tracer,
    -- | Production: 'computeChanges'. Tests throw or block.
    compute :: Clock -> ChangesJob -> IO Computed
  }

-- | A job's answer and how it went.
data Computed = Computed
  { ready :: ChangesReady,
    counts :: Counts,
    stages :: Stages
  }

-- | For the log line.
data Counts = Counts
  { entries :: Int,
    notices :: Int,
    others :: Int
  }

-- | Where the time went. See Note [Changes job].
data Stages = Stages
  { lines :: Stage,
    match :: Stage,
    renames :: Stage,
    other :: Stage,
    encode :: Stage
  }

-- | When a stage started, and how long it took.
data Stage = Stage
  { start :: UTCTime,
    duration :: Nanoseconds
  }

-- | Run one job: see Note [Changes job]. Never throws but async
-- exceptions.
runChangesJob :: ChangesEnv -> ChangesJob -> IO ()
runChangesJob env job = run `onException` finishChanges job.slot (Left ChangesStopped)
  where
    run = do
      t0 <- env.clock.monotonic
      w0 <- env.clock.now
      awaitWatched job.watch
      t1 <- env.clock.monotonic
      w1 <- env.clock.now
      let compute = env.compute env.clock job
      result <- try @SomeException (withRequest job.sides.head.index compute)
      t2 <- env.clock.monotonic
      case result of
        Right c -> do
          _ <- finishChanges job.slot (Right c.ready)
          quietly $ do
            let waited = Stage {start = w0, duration = elapsed t0 t1}
                total = Stage {start = w1, duration = elapsed t1 t2}
            report env c waited total
        Left e
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> do
              msg <- safeMessage e
              _ <- finishChanges job.slot (Left (ChangesCrashed msg))
              quietly . logInfo env.logger $
                "haskell-reviewer: cannot compute changes: " <> msg

-- | The spans and the verbose line.
report :: ChangesEnv -> Computed -> Stage -> Stage -> IO ()
report env c waited total = do
  let span_ n s = Span {name = n, start = s.start, duration = s.duration}
  mapM_
    (env.tracer.record . uncurry span_)
    [ ("changes-wait", waited),
      ("changes", total),
      ("changes-lines", c.stages.lines),
      ("changes-match", c.stages.match),
      ("changes-renames", c.stages.renames),
      ("changes-other", c.stages.other),
      ("changes-encode", c.stages.encode)
    ]
  logVerbose env.logger $
    "changes: "
      <> showText c.counts.entries
      <> " entries, "
      <> showText c.counts.notices
      <> " notices, "
      <> showText c.counts.others
      <> " other in "
      <> ms total
      <> " ms (lines "
      <> ms c.stages.lines
      <> ", match "
      <> ms c.stages.match
      <> ", renames "
      <> ms c.stages.renames
      <> ", other "
      <> ms c.stages.other
      <> ", encode "
      <> ms c.stages.encode
      <> " ms); waited "
      <> ms waited
      <> " ms"
  where
    ms s = let Nanoseconds n = s.duration in showText (n `div` 1_000_000)

-- | The real compute: see Note [Changes job], step 2.
computeChanges :: Clock -> ChangesJob -> IO Computed
computeChanges clock job = do
  views <- atomically (traverse sideViews job.watch.sides)
  let sides = fmap (Map.map slotSide) views
  spent <- newIORef (Nanoseconds 0)
  (pairs, linesStage) <- timed clock $ do
    ps <- buildPairs (budgetedDiff clock spent) sides
    _ <- evaluate (length ps)
    pure ps
  let matched = matchModules pairs
  (_, matchStage) <- timed clock (evaluate (forceMatched matched))
  let list = linkMatched job.threshold matched
  (_, renamesStage) <- timed clock (evaluate (forceEntryList list))
  let others = otherChanges (touchedModules list) pairs job.fileChanges
  (_, otherStage) <- timed clock (evaluate (forceOthers others))
  let sources = moduleSources pairs
      known = (\s -> s.modules.ids) <$> job.sides
      merged = mergeComponents known list.entries
      mergedNotices = mergeNotices (modulePaths pairs) list.notices
      mergedOthers = mergeOthers others
      moved = concat [moveEntries m | MergedModuleMove m <- mergedNotices]
      decls = declTargets (fmap fileSource <$> sources) (merged <> moved)
      plan = affectedPlan pairs merged moved
      view =
        ChangesView
          { modules = (.modules) <$> job.sides,
            entries = map (entryView sources) merged,
            notices = mergedNotices,
            others = mergedOthers
          }
      body = encodeChanges job.sides.head.generation view
  (_, encodeStage) <- timed clock $ do
    _ <- evaluate (forceMerged merged mergedNotices mergedOthers)
    _ <- evaluate (forceDecls decls)
    _ <- evaluate (forceAffectedPlan plan)
    evaluate (LBS.length body)
  ready <- newChangesReady body decls plan
  pure
    Computed
      { ready = ready,
        counts =
          Counts
            { entries = length merged,
              notices = length mergedNotices,
              others = length mergedOthers
            },
        stages =
          Stages
            { lines = linesStage,
              match = matchStage,
              renames = renamesStage,
              other = otherStage,
              encode = encodeStage
            }
      }
  where
    sideViews s =
      Map.fromList . catMaybes
        <$> mapM (\i -> fmap (i,) <$> slotView s.index i) s.modules

-- | Run every warm-up of the Changes code, on one thread, before the
-- slots are filled (Q-RTS-BLACKHOLE).
warmUpChanges :: IO ()
warmUpChanges = do
  warmUpDeclDiff
  warmUpHeadMarks
  warmUpSemanticDiff
  warmUpChangesWire
  warmUpChangesRoute
  warmUpAffectedRoute

-- * Internal

-- | Time an action.
timed :: Clock -> IO a -> IO (a, Stage)
timed clock act = do
  t0 <- clock.monotonic
  w0 <- clock.now
  a <- act
  t1 <- clock.monotonic
  pure (a, Stage {start = w0, duration = elapsed t0 t1})

-- | One line diff, guarded, while the budget lasts. See Note [Changes
-- job].
budgetedDiff ::
  Clock -> IORef Nanoseconds -> Pair Text -> IO TextDiff
budgetedDiff clock spent texts = do
  used <- readIORef spent
  if used >= changesDiffBudget
    then pure TextDiffTooSlow
    else do
      t0 <- clock.monotonic
      r <- guardedLineDiff diffTimeLimit KeepWhitespace texts
      t1 <- clock.monotonic
      let Nanoseconds took = elapsed t0 t1
      modifyIORef' spent (\(Nanoseconds n) -> Nanoseconds (n + took))
      pure $ case r of
        DiffDone d -> TextDiffed d.runs
        DiffTimedOut -> TextDiffTooSlow

-- | A parsed module side's text, lines and tokens, for the heads and
-- the decls.
data SideText = SideText
  { text :: Text,
    lines :: SourceLines,
    tokens :: Tokens
  }

-- | A module side's text and tokens, for api/changes/decl.
fileSource :: SideText -> FileSource
fileSource t = FileSource {text = t.text, tokens = t.tokens}

-- | Each side's parsed modules. Lazy: a module's lines are cut once,
-- only if an entry needs them.
moduleSources :: [ModulePair] -> Pair (Map ModuleId SideText)
moduleSources pairs = Pair {base = texts baseSide, head = texts headSide}
  where
    texts pick =
      Map.fromList
        [(p.module_, t) | p <- pairs, Just s <- [pick p.sides], Just t <- [sideText s]]
    baseSide = \case
      BaseOnly s -> Just s
      HeadOnly _ -> Nothing
      BothSides o -> Just o.sides.base
    headSide = \case
      BaseOnly _ -> Nothing
      HeadOnly s -> Just s
      BothSides o -> Just o.sides.head
    sideText s = case s.content of
      SideParsed ps ->
        Just
          SideText
            { text = ps.text,
              lines = sourceLines ps.text,
              tokens = ps.parsed.tokens
            }
      SideNotParsed -> Nothing

-- | Each module's path on each side, for merging notices.
modulePaths :: [ModulePair] -> ModuleId -> Pair (Maybe RelPath)
modulePaths pairs = \m -> Map.findWithDefault none m table
  where
    none = Pair {base = Nothing, head = Nothing}
    table = Map.fromList [(p.module_, paths p.sides) | p <- pairs]
    paths = \case
      BaseOnly s -> Pair {base = Just s.path, head = Nothing}
      HeadOnly s -> Pair {base = Nothing, head = Just s.path}
      BothSides o -> Just . (.path) <$> o.sides

-- | An entry and its heads. See Note [Changes view] in
-- "HaskellReviewer.Server.Wire.Changes".
entryView :: Pair (Map ModuleId SideText) -> MergedEntry -> EntryView
entryView sources m = EntryView {entry = e, also = m.also, heads = heads}
  where
    e = m.entry
    plain r src = headCode <$> source r src <*> pure []
    heads = case e of
      Added r -> Pair {base = Nothing, head = plain r sources.head}
      Removed r -> Pair {base = plain r sources.base, head = Nothing}
      Changed c -> case c.change of
        Compared (SignatureChanged _)
          | Just b <- source c.base sources.base,
            Just h <- source c.head sources.head ->
              let marks = headMarks Pair {base = b, head = h}
               in Pair
                    { base = Just (headCode b marks.base),
                      head = Just (headCode h marks.head)
                    }
        _ -> Pair {base = Nothing, head = plain c.head sources.head}
    source r src =
      (\t -> HeadSource {lines = t.lines, tokens = t.tokens, extent = r.extent})
        <$> Map.lookup r.module_ src

-- | Run a log or trace write; if it throws, go on. Async exceptions go
-- through.
quietly :: IO () -> IO ()
quietly act =
  try @SomeException act >>= \case
    Right () -> pure ()
    Left e
      | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
      | otherwise -> pure ()

-- | The exception's message, built here: showing it could throw too.
safeMessage :: SomeException -> IO Text
safeMessage e =
  try @SomeException (evaluate (exceptionMessage e)) >>= \case
    Right t -> pure t
    Left e2
      | Just (_ :: SomeAsyncException) <- fromException e2 -> throwIO e2
      | otherwise -> pure "crashed"

showText :: (Show a) => a -> Text
showText = Text.pack . show
