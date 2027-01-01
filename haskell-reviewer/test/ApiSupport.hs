-- | Shared by the API tests: fixed fake projects, and calling the app
-- in process.
module ApiSupport
  ( -- * The fixture projects
    TestApi (..),
    treeSnapshot,
    withSnapshot,
    diffApi,
    diffReady,
    DiffFile (..),
    diffRouteApi,
    declsApi,
    sampleDecls,
    TestChanges (..),
    noDecls,
    browseOnly,
    fixtureApi,
    projectApi,
    implicitApi,
    pageApi,
    searchApi,
    sourceApi,
    sourceTexts,
    gatedOn,
    refsApi,
    refsGatedOn,
    textSearchApi,
    forceFixtures,
    indexed,
    indexAll,
    indexDeps,
    fixedPrefs,

    -- * Calling the app
    ApiResult (..),
    getApi,
    getApiWith,
    getApiQuery,
    requestApi,
    requestApiWith,
    RequestBody (..),
    sendApi,
    goodOrigin,
    callApp,
    callAppBody,
    apiToken,

    -- * Bodies as JSON
    cborValue,
    field,
    str,
    arr,
    bool,
    int,
  )
where

import Control.Concurrent.Async (mapConcurrently_, withAsync)
import Control.Concurrent.MVar (MVar, readMVar)
import Control.Concurrent.STM (atomically)
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, void, when)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import HaskellReviewer.Core.Address (Port (..), Token, tokenFromBytes, tokenText)
import HaskellReviewer.Core.Config (builtinDefaults)
import HaskellReviewer.Core.Cpp.Facts (FactsUsed (..))
import HaskellReviewer.Core.Decls (Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.DiffTarget (changeIndex)
import HaskellReviewer.Core.FileContent
  ( FileContent (..),
    FileNotes (..),
    FileSize (..),
    LinkInfo (..),
    TooLargeInfo (..),
    textLimit,
    unfiltered,
  )
import HaskellReviewer.Core.FileList
  ( CommitId (..),
    EntryKind (..),
    FileList (..),
    ListSource (..),
  )
import HaskellReviewer.Core.Lang (Langs, noLangs)
import HaskellReviewer.Core.LineDiff (Whitespace)
import HaskellReviewer.Core.ModuleModel
  ( ModuleParse (..),
    ParsedModule (..),
    TextOnlyReason (..),
    textOnlyModule,
  )
import HaskellReviewer.Core.Modules (ModuleId (..), buildModuleIndex)
import HaskellReviewer.Core.Parser
  ( Parse (..),
    ParseSettings,
    defaultParseSettings,
    parseSource,
  )
import HaskellReviewer.Core.Prefs (effective, noPrefs)
import HaskellReviewer.Core.Project
  ( BrokenPackage (..),
    CabalProblem (..),
    Component (..),
    ComponentName (..),
    DetectedGhc (..),
    Extension (..),
    GhcSource (..),
    Language (..),
    ListedModule (..),
    Loc (..),
    ModuleKind (..),
    ModuleName (..),
    Package (..),
    PackageName (..),
    Project (..),
    ProjectSource (..),
    ProjectWarning (..),
    parserGhcVersion,
  )
import HaskellReviewer.Core.RelPath
  ( RelDir,
    RelPath,
    relDirFromSegments,
    relPathFromBytes,
    relPathText,
    resolveLinkTarget,
  )
import HaskellReviewer.Core.Renames (Change)
import HaskellReviewer.Core.Root (CanonicalRoot (..))
import HaskellReviewer.Core.SemanticDiff.Affected (AffectedList, AffectedPlan, emptyPlan)
import HaskellReviewer.Core.SemanticDiff.DeclDiff (DeclLine)
import HaskellReviewer.Core.Sides (Pair (..), Side (..), Sides (..), lookupSide)
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens (Tokens, noTokens)
import HaskellReviewer.Core.Xdg (XdgProblem (..))
import HaskellReviewer.Effects.Clock (Microseconds (..), systemClock)
import HaskellReviewer.Effects.DiffLimit
  ( GuardedDeclDiff,
    GuardedDiff,
    diffTimeLimit,
    guardedDeclDiff,
    guardedLineDiff,
  )
import HaskellReviewer.Effects.FileSystem (ListError (..), ReadError (..))
import HaskellReviewer.Effects.Log (LogLevel (..), Logger, newLogger)
import HaskellReviewer.Effects.Parser (parseGuarded)
import HaskellReviewer.Effects.Source (EntrySource (..), textKeyOf)
import HaskellReviewer.Effects.Trace (noTracer)
import HaskellReviewer.Server.Affected (findAffected)
import HaskellReviewer.Server.Api (FilesApi (..))
import HaskellReviewer.Server.Api qualified as Api (newSnapshot)
import HaskellReviewer.Server.CborJson (cborToJson)
import HaskellReviewer.Server.Diff (DiffRoutes (..))
import HaskellReviewer.Server.Events (EventStream (..))
import HaskellReviewer.Server.Router (Routes (..), application)
import HaskellReviewer.Server.Wire (SessionInfo (..), encodeSession)
import HaskellReviewer.Session.Changes
  ( ChangesProblem (..),
    -- Positional: their field names clash with TestApi's and others.
    ChangesReady,
    DeclKey (DeclKey),
    DeclSide (DeclSide),
    DeclTarget (DeclTarget),
    RenderedId (..),
    Watch (Watch),
    WatchSide (WatchSide),
    finishChanges,
    newChangesReady,
    newChangesSlot,
    watchChanges,
  )
import HaskellReviewer.Session.Clients (newClients)
import HaskellReviewer.Session.Diff (DiffProblem, DiffReady, fillDiff, newDiffSlot)
-- Qualified: its changes field clashes with TestApi's.
import HaskellReviewer.Session.Diff qualified as Diff
import HaskellReviewer.Session.Index
  ( IndexDeps (..),
    IndexJob (..),
    readStates,
    runWorkers,
  )
import HaskellReviewer.Session.Live (DiffLive (DiffLive), LiveIndexing (LiveIndexing))
import HaskellReviewer.Session.Prefs (PrefsStore (..), newPrefsStore)
import HaskellReviewer.Session.Reload (ReloadOutcome)
import HaskellReviewer.Session.Snapshot
  ( Snapshot (files, index, side, source),
    fillSnapshot,
    firstGeneration,
    newSessionShare,
    newSnapshotSlot,
  )
import Network.HTTP.Types (Header, Status (..))
import Network.Wai
  ( Application,
    Request (..),
    RequestBodyLength (..),
    defaultRequest,
    responseToStream,
    setRequestBodyChunks,
  )
import Network.Wai.Internal (ResponseReceived (..))
import System.Timeout (timeout)
import Test.Tasty.HUnit (assertFailure)

-- * The fixture projects

-- | The snapshot routes and the parse workers, with fakes. Each request
-- gets a fresh snapshot, so a fresh index: tests share no slot.
data TestApi = TestApi
  { -- | Each side's snapshot. Browse mode (tree only) unless
    -- 'diffApi' made it.
    sides :: Sides (IO (Either ListError Snapshot)),
    readEntry :: Snapshot -> RelPath -> EntryKind -> IO (Either ReadError FileContent),
    -- | Unfiltered by default.
    fileNotes :: Snapshot -> RelPath -> FileNotes,
    parse :: ParseSettings -> Text -> IO ModuleParse,
    -- | For read errors.
    logger :: Logger,
    -- | Rules for other languages. None by default.
    langs :: Langs,
    -- | Parse workers that run while a request does. With 0 nothing is
    -- read in the background (and a request for a module we parse
    -- waits for ever).
    workers :: Int,
    -- | The preferences store, made for each request. By default in
    -- memory, with the built-in defaults.
    prefs :: IO PrefsStore,
    -- | What the diff slot holds (api/diff-files, api/diff).
    -- 'Nothing': browse mode.
    diff :: Maybe (Either DiffProblem DiffReady),
    -- | The diff route's line diff. By default as in production.
    lineDiff :: Whitespace -> Pair Text -> IO GuardedDiff,
    -- | api/changes/decl's diff. By default as in production.
    declDiff :: Whitespace -> Pair Tokens -> Pair [DeclLine] -> IO GuardedDeclDiff,
    -- | What the Changes slot holds (api/changes), in diff mode.
    changes :: TestChanges,
    -- | api/changes/affected's scans. By default as in production,
    -- quiet.
    affected :: Pair Snapshot -> AffectedPlan -> IO AffectedList,
    -- | What api/session says. Browse by default.
    session :: SessionInfo,
    -- | What POST api/reload does. 'Nothing' (a 404) by default.
    reload :: Maybe (IO ReloadOutcome)
  }

-- | What the Changes slot holds.
data TestChanges
  = -- | Finished with this.
    ChangesFilled (Either ChangesProblem ChangesReady)
  | -- | Finished with this body, decls and plan; a new cache per
    -- request.
    ChangesWith LBS.ByteString (Pair (Map DeclKey (NonEmpty DeclTarget))) AffectedPlan
  | -- | Watching every module of both sides, as listed: pending until
    -- the workers did them all, then waiting for ever.
    ChangesWatchAll

-- | No entries to diff, on either side.
noDecls :: Pair (Map DeclKey (NonEmpty DeclTarget))
noDecls = Pair {base = Map.empty, head = Map.empty}

-- | The tree snapshot of a browse-mode api.
treeSnapshot :: TestApi -> IO (Either ListError Snapshot)
treeSnapshot api = case api.sides of
  BrowseSides s -> s
  DiffSides _ -> assertFailure "treeSnapshot: a diff api"

-- | Browse mode, with this snapshot.
withSnapshot :: IO (Either ListError Snapshot) -> TestApi -> TestApi
withSnapshot s api = api {sides = BrowseSides s}

-- | Diff mode: head is the first api's tree snapshot, base the
-- second's, each with its side set. The rest comes from the first.
-- Each snapshot keeps its own pool: the workers run per side.
diffApi :: TestApi -> TestApi -> TestApi
diffApi headApi baseApi =
  headApi
    { sides =
        DiffSides
          Pair
            { head = onSide HeadSide (treeSnapshot headApi),
              base = onSide BaseSide (treeSnapshot baseApi)
            }
    }
  where
    onSide s get = fmap (\snap -> snap {side = s}) <$> get

-- | A filled diff slot: this api/diff-files body, these changes.
diffReady :: LBS.ByteString -> [Change] -> DiffReady
diffReady body cs = Diff.DiffReady {Diff.body = body, Diff.changes = changeIndex cs}

-- | One file of a side, for 'diffRouteApi': its path, kind and what a
-- read gives.
data DiffFile = DiffFile
  { path :: ByteString,
    kind :: EntryKind,
    answer :: Either ReadError FileContent
  }

-- | A diff session with these head files, base files and changes (the
-- pairing). No project, no workers. api/diff-files answers "{}".
diffRouteApi :: [DiffFile] -> [DiffFile] -> [Change] -> TestApi
diffRouteApi headFiles baseFiles cs =
  (diffApi (onSide headFiles) (onSide baseFiles))
    { readEntry = \snap p _ ->
        let files = case snap.side of
              BaseSide -> baseFiles
              _ -> headFiles
         in pure $ case [f.answer | f <- files, Just p == relPathFromBytes f.path] of
              r : _ -> r
              [] -> Left ReadGone,
      workers = 0,
      diff = Just (Right (diffReady "{}" cs))
    }
  where
    onSide files =
      let fl = fileList [(f.path, f.kind) | f <- files]
       in apiFor (newSnapshot fixtureRoot fl noProject)

-- | api/changes/decl: src/A.hs on both sides (module A), src/B.hs on
-- head (module B), the Changes slot filled with these decls.
declsApi :: Pair (Map DeclKey (NonEmpty DeclTarget)) -> TestApi
declsApi decls =
  (diffRouteApi [file "src/A.hs", file "src/B.hs"] [file "src/A.hs"] [])
    { changes = ChangesWith "" decls emptyPlan
    }
  where
    file p = DiffFile {path = p, kind = EntryFile, answer = Right (TextContent "")}

-- | For 'declsApi', by side, module and id:
--
-- - A val:f on both: a signature change, two parts each, an elided
--   line between, with tokens (line marks);
-- - B val:g on head: added;
-- - A val:gone on base: removed;
-- - A val:h on both: spaces only;
-- - A inst:Show:T on both: a shared key, at lines 1 and 5;
-- - A val:+ on head: added.
sampleDecls :: Pair (Map DeclKey (NonEmpty DeclTarget))
sampleDecls =
  Pair
    { base =
        Map.fromList
          [ (key modA "val:f", one f),
            (key modA "val:gone", one gone),
            (key modA "val:h", one h),
            (key modA "inst:Show:T", show1 :| [show5])
          ],
      head =
        Map.fromList
          [ (key modA "val:f", one f),
            (key modB "val:g", one g),
            (key modA "val:h", one h),
            (key modA "inst:Show:T", show1 :| [show5]),
            (key modA "val:+", one plus)
          ]
    }
  where
    modA = LooseModule (relPath "src/A.hs")
    modB = LooseModule (relPath "src/B.hs")
    key m i = DeclKey m (RenderedId i)
    one t = t :| []
    target b hd = DeclTarget Pair {base = b, head = hd}
    f =
      target
        (Just (side "src/A.hs" "f :: Int\n-- x\nf = 1\n" [(1, 1), (3, 3)]))
        (Just (side "src/A.hs" "f :: Integer\n-- y\n-- z\nf = 1\n" [(1, 1), (4, 4)]))
    g = target Nothing (Just (side "src/B.hs" "g :: Int\ng = 1\n" [(1, 2)]))
    gone = target (Just (side "src/A.hs" "gone :: Int\ngone = 0\n" [(1, 2)])) Nothing
    h =
      target
        (Just (side "src/A.hs" "h  =  1\n" [(1, 1)]))
        (Just (side "src/A.hs" "h = 1\n" [(1, 1)]))
    plus = target Nothing (Just (side "src/A.hs" "(+) = add\n" [(1, 1)]))
    showT = "instance Show T\n\n\n\ninstance Show T where\n  show _ = \"t\"\n"
    show1 = target (Just (showAt 1 1)) (Just (showAt 1 1))
    show5 = target (Just (showAt 5 6)) (Just (showAt 5 6))
    showAt a b = side "src/A.hs" showT [(a, b)]
    -- Path, extent, text; tokens for f only.
    side p t ls =
      DeclSide (relPath p) (mkExtent (fmap part (NonEmpty.fromList ls))) t (tokensOf t)
    tokensOf t
      | "f ::" `Text.isPrefixOf` t,
        Parsed pm <- parseSource defaultParseSettings t =
          pm.tokens
      | otherwise = noTokens
    part (a, b) =
      Part {span = Span (Line a) (Col 1) (Line (b + 1)) (Col 1), role = HeadPart}

-- | The file routes' lookup for a browse session with this snapshot.
browseOnly ::
  IO (Either ListError Snapshot) -> Side -> Maybe (IO (Either ListError Snapshot))
browseOnly s side = lookupSide side (BrowseSides s)

-- | A fixed snapshot and file contents. The file API fixtures come
-- from it.
fixtureApi :: TestApi
fixtureApi = apiFor fixtureSnapshot

-- | A project with every kind of module source, role and no-source
-- reason, a broken package and warnings. For the module tree fixture.
projectApi :: TestApi
projectApi = apiFor projectSnapshot

-- | No project: stack.yaml and package.yaml in ROOT, loose modules.
implicitApi :: TestApi
implicitApi = apiFor implicitSnapshot

-- | Loose modules for the module page fixtures: every kind of
-- declaration, doc markup and section.
pageApi :: TestApi
pageApi = apiFor pageSnapshot

-- | Loose modules for search: names of every kind, an operator with a
-- +, a private name, and insert in two modules.
searchApi :: TestApi
searchApi = apiFor searchSnapshot

-- | A project for the source view: a module linking into another, CPP,
-- a parse error, and a file of each plain kind. The library's dir is a
-- test suite's too. A module whose text starts with @-- slow@ is too
-- slow to parse.
sourceApi :: TestApi
sourceApi =
  (apiFor sourceSnapshot)
    { parse = \settings t ->
        if "-- slow" `Text.isPrefixOf` t
          then pure (TextOnly (textOnlyModule TooSlow []))
          else parseGuarded settings t,
      -- workers is here so GHC knows the record type: IndexDeps has a
      -- parse field too.
      workers = 1
    }

-- | 'sourceApi', with the parse of this file (a path of 'sourceTexts')
-- held until the gate is full. Each request gets a fresh snapshot, so
-- each parses it again.
gatedOn :: Text -> MVar () -> TestApi
gatedOn path gate =
  sourceApi
    { parse = \settings t -> do
        when (Just t == lookup path sourceTexts) (readMVar gate)
        sourceApi.parse settings t,
      -- As in sourceApi: names the record type.
      workers = sourceApi.workers
    }

-- | A project for find references: a class method used, imported,
-- exported and defined in instances, here and elsewhere; an operator
-- with a +; an ambiguous import (a guess); a field pun; a quasi-quoter;
-- and a name with 1001 references (export, signature, equation and 998
-- uses).
refsApi :: TestApi
refsApi = apiFor refsSnapshot

-- | Files for text search: one of each kind, a BOM, CRLF, a long
-- line, many hits on a line, non-ASCII text, an unreadable file.
textSearchApi :: TestApi
textSearchApi = apiFor textSearchSnapshot

-- | 'refsApi', with the parse of this file (a path of 'refsTexts') held
-- until the gate is full. Each request gets a fresh snapshot, so each
-- parses it again.
refsGatedOn :: Text -> MVar () -> TestApi
refsGatedOn path gate =
  refsApi
    { parse = \settings t -> do
        when (Just t == lookup path refsTexts) (readMVar gate)
        parseGuarded settings t,
      -- See sourceApi: names the record type.
      workers = refsApi.workers
    }

-- | The texts of 'refsApi''s modules, by path.
refsTexts :: [(Text, Text)]
refsTexts =
  [ ( "r/src/R/Shape.hs",
      "module R.Shape (Shape (..), HasArea (area), Pt (..), (<+>), big) where\n\
      \\n\
      \-- | A shape.\n\
      \data Shape = Circle Double | Square Double\n\
      \\n\
      \class HasArea a where\n\
      \  area :: a -> Double\n\
      \\n\
      \instance HasArea Shape where\n\
      \  area (Circle r) = 3 * r * r\n\
      \  area (Square s) = s * s\n\
      \\n\
      \data Pt = Pt {px :: Double}\n\
      \\n\
      \(<+>) :: Shape -> Shape -> Shape\n\
      \a <+> _ = a\n\
      \\n\
      \big :: Int\n\
      \big = 0\n"
    ),
    ( "r/src/R/Use.hs",
      "{-# LANGUAGE NamedFieldPuns #-}\n\
      \module R.Use (total, area) where\n\
      \\n\
      \import R.Shape (HasArea (area), Pt (..), Shape (..))\n\
      \import qualified R.Shape as S\n\
      \\n\
      \newtype Box = Box Double\n\
      \\n\
      \instance S.HasArea Box where\n\
      \  area (Box d) = d\n\
      \\n\
      \total :: [Shape] -> Double\n\
      \total xs = sum (map area xs) + S.area (Square 1 S.<+> Circle 2)\n\
      \\n\
      \x :: Pt -> Double\n\
      \x Pt {px} = px\n"
    ),
    ( "r/src/R/Guess.hs",
      "module R.Guess (guess) where\n\
      \\n\
      \import R.Shape\n\
      \import R.Other\n\
      \\n\
      \-- | Both export an area: a guess on the first.\n\
      \guess = area\n"
    ),
    ("r/src/R/Other.hs", "module R.Other (area) where\n\narea = 0\n"),
    ("r/src/R/QQ.hs", "module R.QQ (qq) where\n\nqq = undefined\n"),
    ( "r/src/R/Quote.hs",
      "{-# LANGUAGE QuasiQuotes #-}\n\
      \module R.Quote (quoted) where\n\
      \\n\
      \import R.QQ\n\
      \\n\
      \quoted = [qq|some text|]\n"
    ),
    ( "r/src/R/Many.hs",
      "module R.Many (many) where\n\
      \\n\
      \import R.Shape\n\
      \\n\
      \many =\n\
      \  [ big\n"
        <> Text.concat (replicate 997 "  , big\n")
        <> "  ]\n"
    )
  ]

-- | The texts of 'sourceApi''s modules, by path: tests gate on them.
sourceTexts :: [(Text, Text)]
sourceTexts =
  [ ( "s/src/A.hs",
      "module A (Shape (..), area) where\n\
      \\n\
      \-- | A shape.\n\
      \data Shape = Circle Double | Square Double\n\
      \\n\
      \area :: Shape -> Double\n\
      \area (Circle r) = 3 * r * r\n\
      \area (Square s) = s * s\n"
    ),
    ( "s/src/B.hs",
      "{-# LANGUAGE NoImplicitPrelude #-}\n\
      \module B (sorted) where\n\
      \\n\
      \import A\n\
      \import Data.List (sortOn)\n\
      \\n\
      \sorted :: [Shape] -> [Shape]\n\
      \sorted shapes = sortOn area shapes\n"
    ),
    -- Links out of the module on its page: code and doc names.
    ( "s/src/C.hs",
      "module C (describe) where\n\
      \\n\
      \import A\n\
      \import qualified Data.List as L\n\
      \\n\
      \-- | 'area' of a 'Shape', sorted with 'L.sortOn' or 'Data.List.sortOn'.\n\
      \-- See 'describe', and 'Nope.x'.\n\
      \describe :: Shape -> Maybe Double\n\
      \describe _ = Nothing\n"
    ),
    ( "s/src/Cpp.hs",
      "{-# LANGUAGE CPP #-}\n\
      \module Cpp (x) where\n\
      \#if 0\n\
      \import Gone\n\
      \#endif\n\
      \x :: Int\n\
      \x = 1 {- one -}\n"
    ),
    ("s/src/Bad.hs", "module Bad where\nx = = 1\n"),
    ("s/src/Slow.hs", "-- slow\nmodule Slow where\n"),
    ("s/src/Tool.hs", "{-# OPTIONS_GHC -F -pgmF hspec-discover #-}\n"),
    ("s/src/Lexer.x", "{ module Lexer where }\n"),
    ("s/src/A.hs-boot", "module A where\n"),
    ("s/notes.txt", "notes\n"),
    ( "s/README.md",
      "# Shapes\n\n\
      \See [A](src/A.hs#L4), [up](#shapes), [web](https://x.org), [gone](Nope.md).\n\n\
      \```haskell\n\
      \x = 1\n\
      \```\n"
    ),
    -- Every Markdown node, for the API fixtures.
    ( "s/docs/All.md",
      "# All\n\n\
      \~~old~~ [file](../src/A.hs#L1) [md](../README.md#shapes) [up](#all)\n\n\
      \> quote\n\n\
      \---\n\n\
      \- [x] done\n\n\
      \```hs\n\
      \y = 'c'\n\
      \```\n"
    )
  ]

-- | Build the shared inputs, before parallel tests use them. See
-- Note [Shared values in tests] in HaskellReviewer.Core.PackageGlobTest.
forceFixtures :: IO ()
forceFixtures = do
  forM_
    [ fixtureSnapshot,
      projectSnapshot,
      implicitSnapshot,
      pageSnapshot,
      searchSnapshot,
      sourceSnapshot,
      refsSnapshot,
      textSearchSnapshot
    ]
    void
  forM_ contents $ \(p, c) -> evaluate p >> evaluate (forceContent c)
  where
    forceContent = \case
      TextContent t -> t `seq` ()
      Link info -> info.target `seq` maybe () (`seq` ()) info.resolved
      c -> c `seq` ()

-- | Every module indexed before the request, with no workers during
-- it: the indexing progress is final.
indexed :: TestApi -> TestApi
indexed api =
  api
    { sides = indexSide <$> api.sides,
      workers = 0
    }
  where
    indexSide get =
      get >>= \case
        Right snap -> do
          indexAll api snap
          pure (Right snap)
        listed -> pure listed

-- | Index every module of the snapshot, with one worker.
indexAll :: TestApi -> Snapshot -> IO ()
indexAll api snap = runWorkers 1 [IndexJob (indexDeps api snap) snap.index]

apiFor :: IO Snapshot -> TestApi
apiFor snap =
  TestApi
    { sides = BrowseSides (Right <$> snap),
      readEntry = \_ p _ ->
        pure (maybe (Left ReadGone) Right (lookup (relPathText p) contents)),
      fileNotes = \_ _ -> unfiltered,
      parse = parseGuarded,
      logger = newLogger LevelInfo (\_ -> pure ()),
      langs = noLangs,
      workers = 1,
      prefs =
        newPrefsStore silent builtinDefaults (Left HomeUnset),
      diff = Nothing,
      lineDiff = guardedLineDiff diffTimeLimit,
      declDiff = guardedDeclDiff diffTimeLimit,
      changes = ChangesFilled (Left ChangesNotRun),
      affected = findAffected silent systemClock noTracer,
      session = BrowseSession,
      reload = Nothing
    }

silent :: Logger
silent = newLogger LevelInfo (\_ -> pure ())

-- | Built-in defaults, and a save changes nothing. For tests that need
-- routes but don't look at api/prefs.
fixedPrefs :: PrefsStore
fixedPrefs =
  PrefsStore
    { current = pure (effective builtinDefaults noPrefs),
      update = \_ -> pure (effective builtinDefaults noPrefs)
    }

-- | What the workers need, as the server wires it.
indexDeps :: TestApi -> Snapshot -> IndexDeps
indexDeps api snap =
  IndexDeps
    { readModule = \p -> case Map.lookup p snap.files.entries of
        Just EntryFile -> api.readEntry snap p EntryFile
        _ -> pure (Left ReadGone),
      parse = \settings t -> do
        p <- api.parse settings t
        pure Parse {result = p, used = AnyFact},
      logger = api.logger,
      label = "",
      textKey = textKeyOf snap.source
    }

-- | A snapshot in a pool of its own.
newSnapshot :: CanonicalRoot -> FileList -> Project -> IO Snapshot
newSnapshot root fl project = do
  share <- newSessionShare
  let modules = buildModuleIndex project fl
  Api.newSnapshot firstGeneration TreeSide share (DiskEntries root) fl modules Map.empty

fixtureSnapshot :: IO Snapshot
fixtureSnapshot =
  newSnapshot
    fixtureRoot
    ( fileList
        [ ("app/Main.hs", EntryFile),
          ("assets/logo.png", EntryFile),
          ("data/big.csv", EntryFile),
          ("docs/guide.md", EntrySymlink),
          ("docs/old.md", EntrySymlink),
          ("shared/guide.md", EntryFile),
          ("vendor/dep", EntrySubmodule commit),
          ("vendor/nested", EntryNestedRepo)
        ]
    )
    noProject

projectSnapshot :: IO Snapshot
projectSnapshot =
  newSnapshot
    fixtureRoot
    ( fileList
        [ ("bad/bad.cabal", EntryFile),
          ("cabal.project", EntryFile),
          ("hp/package.yaml", EntryFile),
          ("pkg/app/Main.hs", EntryFile),
          ("pkg/bench/Bench.hs", EntryFile),
          ("pkg/pkg.cabal", EntryFile),
          ("pkg/src/Boot.hs-boot", EntryFile),
          ("pkg/src/Foo.hs", EntryFile),
          ("pkg/src/Lexer.hs", EntryFile),
          ("pkg/src/Lexer.x", EntryFile),
          ("pkg/src/Linked.hs", EntrySymlink),
          ("pkg/src/Lit.lhs", EntryFile),
          ("pkg/src/Sig.hsig", EntryFile),
          ("pkg/test/Spec.hs", EntryFile),
          ("pkg/test/Tests.hs", EntryFile),
          ("scripts/Tool.hs", EntryFile),
          ("scripts/build-docs.hs", EntryFile)
        ]
    )
    Project
      { source = ProjectFile [],
        withCompiler = Nothing,
        ghc = fixtureGhc,
        packages = [fixturePackage],
        brokenPackages =
          [ BrokenPackage
              { cabalFile = relPath "bad/bad.cabal",
                problem = CabalSyntax ["bad/bad.cabal:3:1: unexpected end of input"]
              }
          ],
        warnings =
          [ EntryNoMatch Loc {file = relPath "cabal.project", line = 3} "foo/",
            HpackOnly (relDir "hp")
          ]
      }

-- | One package with one component of each kind.
fixturePackage :: Package
fixturePackage =
  Package
    { name = PackageName "pkg",
      version = "0.1.0",
      cabalFile = relPath "pkg/pkg.cabal",
      flags = [],
      components =
        [ (component Lib "pkg/src")
            { -- Only for parsing: the tree doesn't show them.
              extensions =
                [ Extension "ExplicitLevelImports" True,
                  Extension "PackageImports" True,
                  Extension "NoSuchThing" True
                ],
              modules =
                [ listed "Foo" Exposed,
                  listed "Lexer" Exposed,
                  listed "Sig" Signature,
                  listed "Lit" Other,
                  listed "Paths_pkg" Other,
                  (listed "Gen" Other) {autogen = True},
                  listed "Gone" Other,
                  listed "Linked" Other
                ]
            },
          (component (Exe "app") "pkg/app") {mainIs = Just "Main.hs"},
          (component (Exe "outside") "pkg/app") {mainIs = Just "../../../Main.hs"},
          (component (Test "spec") "pkg/test")
            { mainIs = Just "Spec.hs",
              ghcOptions = ["-F", "-pgmF", "hspec-discover"]
            },
          (component (Test "detailed") "pkg/test")
            { modules = [listed "Tests" TestModule]
            },
          (component (Bench "slow") "pkg/bench")
            { buildable = False,
              mainIs = Just "Bench.hs"
            }
        ]
    }
  where
    listed n k = ListedModule {name = ModuleName n, kind = k, autogen = False}

-- | A component with nothing in it but its source dir.
component :: ComponentName -> Text -> Component
component name src =
  Component
    { name = name,
      buildable = True,
      sourceDirs = [relDir src],
      language = Haskell2010,
      extensions = [],
      buildDepends = [],
      libraryDepends = [],
      mainIs = Nothing,
      modules = [],
      ghcOptions = [],
      cppOptions = [],
      includeDirs = []
    }

implicitSnapshot :: IO Snapshot
implicitSnapshot =
  newSnapshot
    fixtureRoot
    ( fileList
        [ ("Main.hs", EntryFile),
          ("dist-newstyle/build/Gen.hs", EntryFile),
          ("notes.txt", EntryFile),
          ("package.yaml", EntryFile),
          ("src/Data/Deep/Mod.hs", EntryFile),
          ("src/Data/Deep/Mod.hs-boot", EntryFile),
          ("stack.yaml", EntryFile)
        ]
    )
    noProject

sourceSnapshot :: IO Snapshot
sourceSnapshot =
  newSnapshot
    fixtureRoot
    ( fileList $
        [(Text.Encoding.encodeUtf8 p, EntryFile) | (p, _) <- sourceTexts]
          <> [ ("s/s.cabal", EntryFile),
               ("s/src/Bin.hs", EntryFile),
               ("s/blob.md", EntryFile),
               ("s/src/Big.hs", EntryFile),
               ("s/src/Link.hs", EntrySymlink),
               ("s/vendor", EntrySubmodule commit)
             ]
    )
    Project
      { source = ProjectFile [],
        withCompiler = Nothing,
        ghc = fixtureGhc,
        packages =
          [ Package
              { name = PackageName "s",
                version = "1",
                cabalFile = relPath "s/s.cabal",
                flags = [],
                components =
                  [ (component Lib "s/src")
                      { modules =
                          map
                            listed
                            [ "A",
                              "B",
                              "C",
                              "Cpp",
                              "Bad",
                              "Slow",
                              "Tool",
                              "Lexer",
                              "Bin",
                              "Big",
                              "Link"
                            ]
                      },
                    -- The same dir: B is the library's.
                    (component (Test "t") "s/src") {modules = [listed "B"]}
                  ]
              }
          ],
        brokenPackages = [],
        warnings = []
      }
  where
    listed n = ListedModule {name = ModuleName n, kind = Exposed, autogen = False}

refsSnapshot :: IO Snapshot
refsSnapshot =
  newSnapshot
    fixtureRoot
    ( fileList $
        ("r/r.cabal", EntryFile)
          : [(Text.Encoding.encodeUtf8 p, EntryFile) | (p, _) <- refsTexts]
    )
    Project
      { source = ProjectFile [],
        withCompiler = Nothing,
        ghc = fixtureGhc,
        packages =
          [ Package
              { name = PackageName "r",
                version = "1",
                cabalFile = relPath "r/r.cabal",
                flags = [],
                components =
                  [ (component Lib "r/src")
                      { modules =
                          map
                            listed
                            [ "R.Shape",
                              "R.Use",
                              "R.Guess",
                              "R.Other",
                              "R.Many",
                              "R.QQ",
                              "R.Quote"
                            ]
                      }
                  ]
              }
          ],
        brokenPackages = [],
        warnings = []
      }
  where
    listed n = ListedModule {name = ModuleName n, kind = Exposed, autogen = False}

pageSnapshot :: IO Snapshot
pageSnapshot =
  newSnapshot
    fixtureRoot
    (fileList [("Page.hs", EntryFile), ("Sections.hs", EntryFile)])
    noProject

textSearchSnapshot :: IO Snapshot
textSearchSnapshot =
  newSnapshot
    fixtureRoot
    ( fileList
        [ ("app/Main.hs", EntryFile),
          ("assets/logo.png", EntryFile),
          ("data/big.csv", EntryFile),
          ("docs/guide.md", EntrySymlink),
          ("t/bom.md", EntryFile),
          ("t/gone.txt", EntryFile),
          ("t/long.txt", EntryFile),
          ("t/many.txt", EntryFile),
          ("t/ops.txt", EntryFile),
          ("t/\xc3\xbcn\xc3\xaf.txt", EntryFile),
          ("vendor/dep", EntrySubmodule commit)
        ]
    )
    noProject

searchSnapshot :: IO Snapshot
searchSnapshot =
  newSnapshot
    fixtureRoot
    ( fileList
        [ ("Data/IntMap.hs", EntryFile),
          ("Data/Map.hs", EntryFile),
          ("Util.hs", EntryFile)
        ]
    )
    noProject

-- | No cabal.project, no packages.
noProject :: Project
noProject =
  Project
    { source = ImplicitRootCabalFiles,
      withCompiler = Nothing,
      ghc = fixtureGhc,
      packages = [],
      brokenPackages = [],
      warnings = []
    }

-- | No --ghc, no with-compiler: both fixtures just take the parser's
-- own version.
fixtureGhc :: DetectedGhc
fixtureGhc = DetectedGhc {version = parserGhcVersion, source = GhcFromParser}

fixtureRoot :: CanonicalRoot
fixtureRoot = CanonicalRoot {path = "/fixture", bytes = "/fixture"}

fileList :: [(ByteString, EntryKind)] -> FileList
fileList entries =
  FileList
    { source = FromGit,
      entries = Map.fromList (mapMaybe entry entries),
      skippedNames = 0,
      truncated = False
    }
  where
    entry (p, k) = (,k) <$> relPathFromBytes p

relPath :: ByteString -> RelPath
relPath p = maybe (error ("bad path " <> show p)) id (relPathFromBytes p)

relDir :: Text -> RelDir
relDir d =
  maybe (error ("bad dir " <> show d)) id (relDirFromSegments (Text.splitOn "/" d))

commit :: CommitId
commit = CommitId "0123456789abcdef0123456789abcdef01234567"

-- | What readEntry gives, by path.
contents :: [(Text, FileContent)]
contents =
  [ ( "app/Main.hs",
      TextContent
        "module Main (main) where\r\n\
        \\r\n\
        \-- <script>alert(1)</script>\r\n\
        \main :: IO ()\r\n\
        \main = putStrLn \"héllo, wörld → ✓\"\r\n"
    ),
    ("assets/logo.png", Binary (FileSize 2048)),
    ( "data/big.csv",
      TooLarge TooLargeInfo {size = FileSize 5_242_880, limit = textLimit}
    ),
    ("docs/guide.md", link "docs/guide.md" "../shared/guide.md"),
    -- Points under ROOT, but not to a listed file: resolved is null.
    ("docs/old.md", link "docs/old.md" "gone.md"),
    ("vendor/dep", Submodule commit),
    ("vendor/nested", NestedRepo),
    -- Modules of the project fixture.
    ("pkg/src/Foo.hs", TextContent fooModule),
    ("pkg/src/Lit.lhs", TextContent "> module Lit (x) where\n> x = 1\n"),
    ("pkg/src/Sig.hsig", TextContent "signature Sig (T) where\ndata T\n"),
    -- A parse error after a tab.
    ("pkg/app/Main.hs", TextContent "module Main where\nmain =\t= 1\n"),
    ( "pkg/test/Tests.hs",
      TextContent "{-# LANGUAGE NoSuchThing #-}\nmodule Tests where\n"
    ),
    -- CPP: a macro in the export list, and a warning.
    ( "pkg/bench/Bench.hs",
      TextContent
        "{-# LANGUAGE CPP #-}\n#define M main\nmodule Main (M) where\n\
        \#if 1\nmain = pure ()\n#endif\n#warning slow\n"
    ),
    ("scripts/Tool.hs", TextContent "{-# OPTIONS_GHC -F -pgmF hspec-discover #-}\n"),
    ("scripts/build-docs.hs", TextContent "main = pure ()\n"),
    -- Modules of the page fixture.
    ("Page.hs", TextContent pageModule),
    ("Sections.hs", TextContent sectionsModule),
    -- Modules of the search fixture.
    ( "Data/Map.hs",
      TextContent
        "module Data.Map (Map, insert, map, (!)) where\n\
        \data Map k v = Tip\n\
        \insert k v m = m\n\
        \map f m = m\n\
        \m ! k = undefined\n"
    ),
    ( "Data/IntMap.hs",
      TextContent
        "module Data.IntMap (IntMap, insert) where\n\
        \data IntMap v = Nil\n\
        \insert k v m = m\n"
    ),
    ( "Util.hs",
      TextContent
        "{-# LANGUAGE PatternSynonyms #-}\n\
        \module Util (Config (..), Mappable (..), pattern MapNone, (<+>)) where\n\
        \data Config = Mapping {mapSize :: Int}\n\
        \class Mappable f where\n\
        \  fmapIt :: (a -> b) -> f a -> f b\n\
        \pattern MapNone = Nothing\n\
        \a <+> b = a\n\
        \mapHelper = 1\n"
    ),
    -- Files of the text search fixture. t/gone.txt has none: gone.
    ("t/bom.md", TextContent "\xFEFFmain: the BOM is not a column\n"),
    ( "t/long.txt",
      TextContent (Text.replicate 300 "." <> " main " <> Text.replicate 300 ".")
    ),
    ("t/many.txt", TextContent (Text.unwords (replicate 25 "main") <> "\n")),
    ("t/ops.txt", TextContent "x = a+b\ny = a b\n"),
    ("t/ünï.txt", TextContent "naïve main\n"),
    -- Modules of the source fixture.
    ("s/src/Bin.hs", Binary (FileSize 10)),
    ("s/blob.md", Binary (FileSize 10)),
    ( "s/src/Big.hs",
      TooLarge TooLargeInfo {size = FileSize 2_000_000, limit = textLimit}
    ),
    -- Modules of the implicit fixture.
    ("Main.hs", Binary (FileSize 10)),
    ( "src/Data/Deep/Mod.hs",
      TooLarge TooLargeInfo {size = FileSize 2_000_000, limit = textLimit}
    )
  ]
    <> [(p, TextContent t) | (p, t) <- sourceTexts <> refsTexts]
  where
    link p t =
      Link
        LinkInfo
          { target = t,
            resolved =
              relPathFromBytes p >>= (`resolveLinkTarget` Text.Encoding.encodeUtf8 t)
          }

-- | A header with every kind of export, import and doc.
fooModule :: Text
fooModule =
  Text.unlines
    [ "{-# LANGUAGE PatternSynonyms, ExplicitNamespaces, NamedDefaults #-}",
      "{-# LANGUAGE Trustworthy #-}",
      "{-# LANGUAGE ImportQualifiedPost #-}",
      "{-# OPTIONS_GHC -Wall #-}",
      "",
      "-- | Foo things.",
      "module Foo",
      "  {-# DEPRECATED \"Use Bar\" #-}",
      "  ( -- * Values",
      "    f, -- ^ The f.",
      "    {-# WARNING in \"x-old\" \"Going\" #-} old,",
      "    (+++),",
      "    Q.qualified,",
      "",
      "    -- ** Types",
      "    T,",
      "    U (..),",
      "    V (A, b),",
      "    W (.., C),",
      "    type (:+:),",
      "    pattern P,",
      "    data D,",
      "    default Num,",
      "",
      "    -- $chunk",
      "",
      "    -- | Re-exports.",
      "    module Data.Map,",
      "  )",
      "where",
      "",
      "import Data.Map",
      "import qualified Data.Map as Q",
      "import Data.Set qualified as S (Set, empty)",
      "import Data.Char hiding (ord)",
      "import {-# SOURCE #-} Loop (Loop)",
      "import safe Data.Bits",
      "import \"base\" Data.Word ()",
      "import splice Language.Haskell.TH (Q)",
      "import Control.Monad quote (when)"
    ]

-- | Every kind of declaration, instance placement and doc markup.
-- No @\@since pkg-1.0@: GHC 9.10 reads it differently (D-150).
pageModule :: Text
pageModule =
  Text.unlines
    [ "{-# LANGUAGE TypeFamilies, TypeData, GADTs, PatternSynonyms #-}",
      "{-# LANGUAGE DerivingStrategies, StandaloneDeriving, TemplateHaskell #-}",
      "",
      "-- | Every kind of declaration. See 'area', 'Missing', \"Sections\",",
      "-- \"Sections#v:x\", [the sections](\"Sections\"), \"Nowhere\" and",
      "-- <https://example.com/a?b=1 the site>. Not a link: <javascript:alert(1)>.",
      "-- Math: \\(a + b\\).",
      "--",
      "-- 9007199254740993. A big item number.",
      "--",
      "-- @since 9007199254740993.2",
      "module Page",
      "  ( Shape (..),",
      "    Box (..),",
      "    area,",
      "    perimeter,",
      "    (<+>),",
      "    pattern Unit,",
      "    Container (..),",
      "    Nat,",
      "    G (..),",
      "    Family,",
      "    Closed,",
      "  )",
      "where",
      "",
      "import Data.Kind (Type)",
      "",
      "-- | A shape, with 'Circle' and t'Shape'.",
      "data Shape = Circle Double | Rect {width :: Double, height :: !Double}",
      "  deriving (Eq, Show)",
      "",
      "-- | A box.",
      "newtype Box a = Box a",
      "  deriving newtype (Eq)",
      "",
      "-- | Both share one signature.",
      "area, perimeter :: Shape -> Double",
      "area _ = 0",
      "perimeter _ = 0",
      "",
      "infixl 6 <+>",
      "",
      "(<+>) :: Shape -> Shape -> Shape",
      "a <+> _ = a",
      "",
      "pattern Unit :: Shape",
      "pattern Unit = Circle 1",
      "",
      "-- | A container.",
      "--",
      "-- = Usage",
      "--",
      "-- * /one/ __two__ @three@",
      "--",
      "-- [term]: definition",
      "--",
      "-- > code",
      "--",
      "-- >>> 1 + 1",
      "-- 2",
      "--",
      "-- prop> x == x",
      "--",
      "-- +---+",
      "-- | a |",
      "-- +---+",
      "class Container f where",
      "  type Elem f :: Type",
      "  empty :: f",
      "  insert :: Elem f -> f -> f",
      "  {-# MINIMAL empty, insert #-}",
      "",
      "instance Container [a] where",
      "  type Elem [a] = a",
      "  empty = []",
      "  insert = (:)",
      "",
      "instance Ord Shape where",
      "  compare _ _ = EQ",
      "",
      "instance Num Bool where",
      "  fromInteger = (/= 0)",
      "",
      "type data Nat = Zero | Succ Nat",
      "",
      "data G a where",
      "  GInt :: {gval :: Int} -> G Int",
      "  GBool, GTrue :: Bool -> G Bool",
      "",
      "data P2 = P2 {px, py :: Double}",
      "",
      "-- A field in two constructors; fh's doc is fb's (B's ff).",
      "data Fld",
      "  = FA {ff :: Int}",
      "  | FB",
      "      { ff, fh :: Int",
      "        -- ^ Shared doc.",
      "      }",
      "",
      "newtype V = V Int deriving (Eq, Ord) via Int",
      "",
      "data Pair = Int :* Int",
      "",
      "type Area = Double",
      "",
      "data family DF a",
      "",
      "type family Family a",
      "",
      "type instance Family Shape = Double",
      "",
      "type family Closed a where",
      "  Closed Int = Bool",
      "  Closed a = a",
      "",
      "deriving stock instance Ord (Box Int)",
      "",
      "helper, helper2 :: Int",
      "helper = 1",
      "helper2 = 2",
      "",
      "{-# DEPRECATED helper, helper2 \"Use area\" #-}",
      "{-# RULES \"area/id\" forall s. area s = area s #-}",
      "{-# ANN helper \"note\" #-}",
      "{-# COMPLETE Unit #-}",
      "default (Int)",
      "",
      "$(pure [])"
    ]

-- | Headings, chunks and export sections.
sectionsModule :: Text
sectionsModule =
  Text.unlines
    [ "-- | Sections.",
      "module Sections",
      "  ( -- * Values",
      "",
      "    -- | Some values.",
      "    x,",
      "",
      "    -- ** More",
      "",
      "    -- $chunk",
      "    y,",
      "  )",
      "where",
      "",
      "-- * Body heading",
      "",
      "-- $chunk",
      "-- A named chunk, about 'x'.",
      "",
      "x :: Int",
      "x = 1",
      "",
      "-- | Like 'x'.",
      "y :: Int",
      "y = 2"
    ]

-- * Calling the app

-- | Status, headers and body of one request.
data ApiResult = ApiResult
  { status :: Int,
    headers :: [Header],
    body :: LBS.ByteString
  }

-- | GET through the real app in process, with the given fakes, and the
-- parse workers running meanwhile. The path is after the token.
getApi :: TestApi -> [Text] -> IO ApiResult
getApi = requestApi "GET"

-- | Like 'getApi', with this raw query string (@?q=...@).
getApiQuery :: TestApi -> [Text] -> ByteString -> IO ApiResult
getApiQuery api path query = sendApiQuery "GET" [goodOrigin] NoBody query api path

-- | Like 'getApi', with these request headers.
getApiWith :: [Header] -> TestApi -> [Text] -> IO ApiResult
getApiWith = requestApiWith "GET"

-- | Like 'getApi', with the method given, and our own Origin (the
-- browser sends it on POST).
requestApi :: ByteString -> TestApi -> [Text] -> IO ApiResult
requestApi method = requestApiWith method [goodOrigin]

-- | Like 'requestApi', with these request headers only.
requestApiWith :: ByteString -> [Header] -> TestApi -> [Text] -> IO ApiResult
requestApiWith method headers = sendApi method headers NoBody

-- | The Origin of the page 'getApi' talks to.
goodOrigin :: Header
goodOrigin = ("Origin", "http://127.0.0.1:8080")

-- | A request body.
data RequestBody
  = NoBody
  | -- | With a known length.
    Sized ByteString
  | -- | Chunked: no length.
    Chunked [ByteString]

-- | Like 'requestApiWith', with a body.
sendApi :: ByteString -> [Header] -> RequestBody -> TestApi -> [Text] -> IO ApiResult
sendApi method headers reqBody = sendApiQuery method headers reqBody ""

-- | Like 'sendApi', with a raw query string.
sendApiQuery ::
  ByteString -> [Header] -> RequestBody -> ByteString -> TestApi -> [Text] -> IO ApiResult
sendApiQuery method headers reqBody query api path = do
  listed <- sequence api.sides
  prefsStore <- api.prefs
  slots <- forM listed $ \snap -> do
    slot <- newSnapshotSlot
    _ <- fillSnapshot slot snap
    pure slot
  diffRoutes <- forM api.diff $ \ready -> do
    slot <- newDiffSlot
    _ <- fillDiff slot ready
    -- A browse api with a diff (api/diff-files tests): no sides to diff.
    sidePair <- case slots of
      DiffSides p -> pure p
      BrowseSides _ -> do
        none <- newSnapshotSlot
        _ <- fillSnapshot none (Left (ListCrashed "no diff sides"))
        pure Pair {head = none, base = none}
    changesSlot <- newChangesSlot
    case api.changes of
      ChangesFilled x -> void (finishChanges changesSlot x)
      ChangesWith body decls plan -> do
        answer <- newChangesReady body decls plan
        void (finishChanges changesSlot (Right answer))
      ChangesWatchAll -> case listed of
        DiffSides Pair {head = Right h, base = Right b} -> do
          let side snap = do
                ids <- Map.keys <$> atomically (readStates snap.index)
                pure (WatchSide snap.index ids)
          hw <- side h
          bw <- side b
          void (watchChanges changesSlot (Watch Pair {head = hw, base = bw}))
        _ -> assertFailure "ChangesWatchAll: not two listed sides"
    -- Positional: its field names clash with TestApi's.
    let live = DiffLive slot sidePair changesSlot
    pure
      DiffRoutes
        { current = pure live,
          lineDiff = api.lineDiff,
          declDiff = api.declDiff,
          affected = api.affected,
          clock = systemClock,
          tracer = noTracer
        }
  clients <- newClients
  let events =
        EventStream
          { clients = clients,
            keepAlive = Microseconds 1_000_000,
            current = pure (LiveIndexing firstGeneration []),
            minGap = Microseconds 0,
            logger = newLogger LevelInfo (\_ -> pure ())
          }
      files =
        FilesApi
          { snapshotOn = \side -> pure <$> lookupSide side listed,
            readEntry = api.readEntry,
            fileNotes = api.fileNotes,
            langs = api.langs,
            logger = api.logger
          }
      routes =
        Routes
          { events = events,
            files = files,
            prefs = prefsStore,
            diff = diffRoutes,
            session = encodeSession api.session,
            reload = api.reload
          }
      app = application (Port 8080) apiToken routes
      call = do
        r <-
          timeout 10_000_000 $
            callAppBody app method headers reqBody query host (tokenText apiToken : path)
        maybe (assertFailure ("no answer within 10 s: " <> show path)) pure r
      host = "127.0.0.1:8080"
  -- One runWorkers per side: each snapshot has a pool of its own.
  let snaps = [snap | Right snap <- toList listed]
      work snap = runWorkers api.workers [IndexJob (indexDeps api snap) snap.index]
  if api.workers > 0 && not (null snaps)
    then withAsync (mapConcurrently_ work snaps) (const call)
    else call

-- | Call an app with a request that ends. The path has the token.
callApp :: Application -> ByteString -> ByteString -> [Text] -> IO ApiResult
callApp app method = callAppWith app method []

-- | Like 'callApp', with these request headers.
callAppWith ::
  Application -> ByteString -> [Header] -> ByteString -> [Text] -> IO ApiResult
callAppWith app method headers = callAppBody app method headers NoBody ""

callAppBody ::
  Application ->
  ByteString ->
  [Header] ->
  RequestBody ->
  -- | The raw query string.
  ByteString ->
  ByteString ->
  [Text] ->
  IO ApiResult
callAppBody app method headers reqBody query host path = do
  chunks <- newIORef $ case reqBody of
    NoBody -> []
    Sized b -> [b]
    Chunked bs -> bs
  let next = atomicModifyIORef' chunks $ \case
        [] -> ([], BS.empty)
        b : rest -> (rest, b)
      bodyLength = case reqBody of
        NoBody -> KnownLength 0
        Sized b -> KnownLength (fromIntegral (BS.length b))
        Chunked _ -> ChunkedBody
      req =
        setRequestBodyChunks next $
          defaultRequest
            { requestMethod = method,
              requestHeaders = headers,
              requestHeaderHost = Just host,
              requestBodyLength = bodyLength,
              pathInfo = path,
              rawQueryString = query
            }
  saved <- newIORef Nothing
  ResponseReceived <- app req $ \resp -> do
    writeIORef saved (Just resp)
    pure ResponseReceived
  readIORef saved >>= \case
    Nothing -> assertFailure "no response"
    Just resp -> do
      let (st, hs, withBody) = responseToStream resp
      out <- newIORef mempty
      withBody $ \streaming -> streaming (\b -> modifyIORef' out (<> b)) (pure ())
      b <- readIORef out
      pure
        ApiResult
          { status = statusCode st,
            headers = hs,
            body = Builder.toLazyByteString b
          }

-- | The token of 'getApi'.
apiToken :: Token
apiToken = tokenFromBytes "0123456789abcdefghijklmn"

-- * Bodies as JSON

-- | A CBOR body as a JSON value. Fails the test if it isn't one.
cborValue :: LBS.ByteString -> IO Aeson.Value
cborValue body = case cborToJson body of
  Left e -> assertFailure (show e)
  Right j -> maybe (assertFailure "not JSON") pure (Aeson.decode j)

-- | A field of an object; null if missing or not an object.
field :: Text -> Aeson.Value -> Aeson.Value
field k = \case
  Aeson.Object o -> fromMaybe Aeson.Null (KeyMap.lookup (Key.fromText k) o)
  _ -> Aeson.Null

-- | A string, or @?@.
str :: Aeson.Value -> Text
str = \case
  Aeson.String t -> t
  _ -> "?"

-- | The items of an array; none if not an array.
arr :: Aeson.Value -> [Aeson.Value]
arr = \case
  Aeson.Array xs -> toList xs
  _ -> []

-- | A boolean; false if not one.
bool :: Aeson.Value -> Bool
bool = \case
  Aeson.Bool b -> b
  _ -> False

-- | A whole number; -1 if not one.
int :: Aeson.Value -> Int
int = \case
  Aeson.Number n -> floor n
  _ -> -1
