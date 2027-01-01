-- | The Changes slot: its states, the waits on a real index, and the
-- input built from the slots.
module HaskellReviewer.Session.ChangesTest (tests) where

import Control.Concurrent.STM (STM, atomically, orElse)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Cpp.Facts (FactsUsed (..))
import HaskellReviewer.Core.Decls (Extent (..), Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.FileContent (FileContent (..))
import HaskellReviewer.Core.Git (ObjectId (..))
import HaskellReviewer.Core.ModuleModel (ModuleParse (..))
import HaskellReviewer.Core.Names (DeclId (..), DeclNs (..))
import HaskellReviewer.Core.Parser (defaultParseSettings, parseSource, parseWithFacts)
import HaskellReviewer.Core.RelPath (relPathText)
import HaskellReviewer.Core.SemanticDiff
  ( Change (..),
    ChangedEntry (..),
    DeclRef (..),
    DocsAlso (..),
    Entry (..),
    EntryChange (..),
    Link (..),
    ModulePair (..),
    ModuleSide (..),
    OnBoth (..),
    PairSides (..),
    ParsedSide (..),
    SideContent (..),
    TextDiff (..),
    UnitKind (..),
  )
import HaskellReviewer.Core.SemanticDiff.Affected (emptyPlan)
import HaskellReviewer.Core.SemanticDiff.Components (MergedEntry (..))
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens (noTokens)
import HaskellReviewer.Effects.FileSystem (ReadError (..))
import HaskellReviewer.Effects.Log (LogLevel (..), newLogger)
import HaskellReviewer.Session.Changes
  ( ChangesNow (..),
    ChangesProblem (..),
    ChangesReady (..),
    DeclKey (..),
    DeclSide (..),
    DeclTarget (..),
    FileSource (..),
    RenderedId (..),
    Waiting (..),
    Watch (..),
    WatchSide (..),
    awaitWatched,
    buildPairs,
    changesNowSTM,
    declTargets,
    finishChanges,
    forceDecls,
    newChangesReady,
    newChangesSlot,
    slotSide,
    watchChanges,
  )
import HaskellReviewer.Session.Index
  ( Index,
    IndexDeps (..),
    IndexFailure (..),
    IndexJob (..),
    Indexed (..),
    SlotState (..),
    SlotView (..),
    awaitDone,
    doneAmong,
    failUnfinished,
    newIndex,
    newParsedSource,
    newPool,
    runWorkers,
    slotView,
  )
import IndexSupport (MemProject (..), libFile, memProject, modId, rel, within)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Changes slot"
    [ testCase "not started waits; watching: pending, then waits; finished: done" states,
      testCase "the first finish wins; no watch once finished" firstWins,
      testCase "a real index: done counts, the waits end" realIndex,
      testCase "slotSide: parsed only when Ready and parsed" slotSides,
      testCase "buildPairs: id order, one diff per pair both parsed" pairs,
      testCase "declTargets: every module, moves too, list order" targets
    ]

-- | No decls.
noDecls :: Pair (Map.Map DeclKey (NonEmpty DeclTarget))
noDecls = Pair {base = Map.empty, head = Map.empty}

-- | What a request sees now, or Nothing if it would wait.
now :: STM ChangesNow -> IO (Maybe ChangesNow)
now act = atomically ((Just <$> act) `orElse` pure Nothing)

-- | A short name for what a request sees.
describe :: Maybe ChangesNow -> Text
describe = \case
  Nothing -> "waits"
  Just (ChangesPending w) -> "pending " <> tshow w.ready <> "/" <> tshow w.total
  Just (ChangesDone (Right r)) -> "body " <> tshow (LBS.length r.body)
  Just (ChangesDone (Left p)) -> "problem " <> tshow p
  where
    tshow :: (Show a) => a -> Text
    tshow = Text.pack . show

-- | A project of these modules, its index, parse workers that read
-- these texts.
indexOf :: [(Text, Text)] -> IO Index
indexOf ms = do
  pool <- newPool
  newIndex pool (const Nothing) (memProject Set.empty ms).index

-- | Run one worker until every module is done.
indexAll :: [(Text, Text)] -> Index -> IO ()
indexAll ms index = runWorkers 1 [IndexJob deps index]
  where
    deps =
      IndexDeps
        { readModule = \p ->
            pure $ case [t | (n, t) <- ms, libFile n == p] of
              t : _ -> Right (TextContent t)
              [] -> Left ReadGone,
          parse = \settings t -> pure (parseWithFacts settings t),
          logger = newLogger LevelInfo (\_ -> pure ()),
          label = "",
          textKey = ObjectId
        }

mods :: [(Text, Text)]
mods = [("A", "module A where\nf = 1\n"), ("B", "module B where\ng = (\n")]

states :: Assertion
states = do
  index <- indexOf mods
  slot <- newChangesSlot
  describe <$> now (changesNowSTM slot) >>= (@?= "waits")
  let side = WatchSide {index = index, modules = [modId "A", modId "B"]}
  let onlyA = side {modules = [modId "A"]}
  watchChanges slot Watch {sides = Pair {head = side, base = onlyA}}
    >>= (@?= True)
  describe <$> now (changesNowSTM slot) >>= (@?= "pending 0/3")
  failUnfinished index (IndexCrashed "stop")
  describe <$> now (changesNowSTM slot) >>= (@?= "waits")
  ready <- newChangesReady "abc" noDecls emptyPlan
  finishChanges slot (Right ready) >>= (@?= True)
  describe <$> now (changesNowSTM slot) >>= (@?= "body 3")

firstWins :: Assertion
firstWins = do
  index <- indexOf mods
  slot <- newChangesSlot
  finishChanges slot (Left ChangesNotRun) >>= (@?= True)
  finishChanges slot (Left ChangesStopped) >>= (@?= False)
  let side = WatchSide {index = index, modules = []}
  watchChanges slot Watch {sides = Pair {head = side, base = side}} >>= (@?= False)
  describe <$> now (changesNowSTM slot) >>= (@?= "problem ChangesNotRun")
  -- Watching, then stopped: stopped wins over the job's answer.
  slot2 <- newChangesSlot
  _ <- watchChanges slot2 Watch {sides = Pair {head = side, base = side}}
  finishChanges slot2 (Left ChangesStopped) >>= (@?= True)
  ready <- newChangesReady "" noDecls emptyPlan
  finishChanges slot2 (Right ready) >>= (@?= False)

realIndex :: Assertion
realIndex = do
  index <- indexOf mods
  let ids = [modId "A", modId "B", modId "Nope"]
  -- No slot counts as done.
  atomically (doneAmong index ids) >>= (@?= 1)
  within (atomically (awaitDone index (modId "Nope")))
  indexAll mods index
  atomically (doneAmong index ids) >>= (@?= 3)
  let side = WatchSide {index = index, modules = ids}
  within (awaitWatched Watch {sides = Pair {head = side, base = side}})
  -- A parses, B is text only.
  views <- atomically (mapM (slotView index) [modId "A", modId "B"])
  case views of
    [Just a, Just b] -> do
      (a.path, b.path) @?= (rel "src/A.hs", rel "src/B.hs")
      contentKind (slotSide a).content @?= "parsed"
      contentKind (slotSide b).content @?= "not parsed"
    _ -> assertFailure "no slot"
  atomically (slotView index (modId "Nope")) >>= \case
    Nothing -> pure ()
    Just _ -> assertFailure "a slot for Nope"

contentKind :: SideContent -> Text
contentKind = \case
  SideParsed _ -> "parsed"
  SideNotParsed -> "not parsed"

slotSides :: Assertion
slotSides = do
  let t = "module A where\nf = 1\n"
      view st =
        SlotView {path = rel "src/A.hs", settings = defaultParseSettings, state = st}
  case parseSource defaultParseSettings t of
    Parsed pm -> do
      let s = slotSide (view (Ready (IndexedParsed (newParsedSource t pm AnyFact))))
      relPathText s.path @?= "src/A.hs"
      case s.content of
        SideParsed p -> p.text @?= t
        SideNotParsed -> assertFailure "not parsed"
    TextOnly _ -> assertFailure "A did not parse"
  mapM_
    (\st -> contentKind (slotSide (view st)).content @?= "not parsed")
    [Pending, Parsing, Failed SourceGone]

pairs :: Assertion
pairs = do
  calls <- newIORef []
  let parsed t = case parseSource defaultParseSettings t of
        Parsed pm -> SideParsed ParsedSide {text = t, parsed = pm, used = AnyFact}
        TextOnly _ -> SideNotParsed
      side n c = ModuleSide {path = rel n, settings = defaultParseSettings, content = c}
      a1 = side "A.hs" (parsed "module A where\nf = 1\n")
      a2 = side "A.hs" (parsed "module A where\nf = 2\n")
      only = side "B.hs" (parsed "module B where\n")
      bad = side "C.hs" SideNotParsed
      diff p = do
        atomicModifyIORef' calls (\cs -> (cs <> [p.base <> "|" <> p.head], ()))
        pure TextDiffTooSlow
      ia = modId "A"
      ib = modId "B"
      ic = modId "C"
      idd = modId "D"
  ps <-
    buildPairs
      diff
      Pair
        { base = Map.fromList [(ia, a1), (ib, only), (ic, bad)],
          head = Map.fromList [(ia, a2), (ic, a1), (idd, only)]
        }
  map (\p -> (p.module_, shape p.sides)) ps
    @?= [(ia, "both diffed"), (ib, "base"), (ic, "both not diffed"), (idd, "head")]
  readIORef calls >>= (@?= ["module A where\nf = 1\n|module A where\nf = 2\n"])
  where
    shape :: PairSides -> Text
    shape = \case
      BaseOnly _ -> "base"
      HeadOnly _ -> "head"
      BothSides o -> case o.lines of
        TextNotDiffed -> "both not diffed"
        _ -> "both diffed"

targets :: Assertion
targets = do
  let movedEntry = MergedEntry {entry = Changed moved, also = also [] []}
      decls = declTargets texts (entries <> [movedEntry])
      seen side k = maybe [] (map describe' . NonEmpty.toList) (Map.lookup k side)
  Map.keys decls.head
    @?= [ key "A" "val:f",
          key "A" "val:g",
          key "B" "val:m",
          key "T" "val:f",
          key "T" "val:g"
        ]
  Map.keys decls.base
    @?= [key "A" "val:f", key "A" "val:m", key "C" "val:c", key "T" "val:f"]
  -- Merged: the same target under both modules, A's text.
  seen decls.head (key "T" "val:f") @?= ["A.hs:3:A|A.hs:3:A"]
  seen decls.base (key "C" "val:c") @?= ["C.hs:1:C|-"]
  seen decls.head (key "A" "val:g") @?= ["-|A.hs:5:A", "-|A.hs:9:A"]
  seen decls.head (key "B" "val:m") @?= ["A.hs:7:A|B.hs:2:B"]
  forceDecls decls @?= ()
  where
    key m i = DeclKey {module_ = modId m, id = RenderedId i}
    -- Each module's text is its name.
    texts =
      Pair
        { base = Map.fromList [(modId m, src m) | m <- ["A", "T", "C"]],
          head = Map.fromList [(modId m, src m) | m <- ["A", "T", "B"]]
        }
    src m = FileSource {text = m, tokens = noTokens}
    ref m n l =
      DeclRef
        { module_ = modId m,
          path = rel (m <> ".hs"),
          id = Named DVal n,
          kind = ValueUnit,
          extent = mkExtent (part l :| [])
        }
    part l = Part {span = Span (Line l) (Col 1) (Line l) (Col 5), role = HeadPart}
    changed b h c = ChangedEntry {base = b, head = h, change = c, link = ByKey}
    f = changed (ref "A" "f" 3) (ref "A" "f" 3) (Compared (SignatureChanged DocsSame))
    moved = changed (ref "A" "m" 7) (ref "B" "m" 2) MovedOrRenamedOnly
    also b h = Pair {base = b, head = h}
    t = [modId "T"]
    entries =
      [ MergedEntry {entry = Changed f, also = also t t},
        MergedEntry {entry = Added (ref "A" "g" 5), also = also [] t},
        MergedEntry {entry = Added (ref "A" "g" 9), also = also [] []},
        MergedEntry {entry = Removed (ref "C" "c" 1), also = also [] []}
      ]
    describe' d = sideText d.sides.base <> "|" <> sideText d.sides.head
    sideText = \case
      Nothing -> "-"
      Just d ->
        Text.intercalate ":" [relPathText d.path, Text.pack (show (lineOf d)), d.text]
    lineOf d = let Line l = (NonEmpty.head d.extent.parts).span.startLine in l
