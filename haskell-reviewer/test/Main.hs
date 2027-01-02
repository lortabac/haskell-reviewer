module Main (main) where

import ApiSupport (forceFixtures)
import Bench.ChangesTest qualified
import Bench.DiffAnswerTest qualified
import Bench.DiffFilesTest qualified
import Bench.FallbacksTest qualified
import Bench.GcLogTest qualified
import Bench.IndexLogTest qualified
import Bench.ModeTest qualified
import Bench.ModuleListTest qualified
import Bench.PathTest qualified
import Bench.ProjectsTest qualified
import Bench.QueriesTest qualified
import Bench.RefsTest qualified
import Bench.RtsStatsTest qualified
import Bench.SessionTest qualified
import Bench.ShellTest qualified
import Bench.StatsTest qualified
import Bench.TargetsTest qualified
import Bench.UrlTest qualified
import ExeTest qualified
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import HaskellReviewer.App.CliTest qualified
import HaskellReviewer.App.RunTest qualified
import HaskellReviewer.Core.AddressTest qualified
import HaskellReviewer.Core.AffectedGoldenTest qualified
import HaskellReviewer.Core.AffectedTest qualified
import HaskellReviewer.Core.BlobIdTest qualified
import HaskellReviewer.Core.CabalFileTest qualified
import HaskellReviewer.Core.ChangedTest qualified
import HaskellReviewer.Core.CodeColourTest qualified
import HaskellReviewer.Core.CodeTest qualified
import HaskellReviewer.Core.CommitFilesTest qualified
import HaskellReviewer.Core.ConfigGoldenTest qualified
import HaskellReviewer.Core.CppGoldenTest qualified
import HaskellReviewer.Core.CppTest qualified
import HaskellReviewer.Core.DeclSimilarityTest qualified
import HaskellReviewer.Core.DeclsGoldenTest qualified
import HaskellReviewer.Core.DeclsTest qualified
import HaskellReviewer.Core.DiffTargetTest qualified
import HaskellReviewer.Core.DocLinksTest qualified
import HaskellReviewer.Core.EolTest qualified
import HaskellReviewer.Core.FileListTest qualified
import HaskellReviewer.Core.GitTest qualified
import HaskellReviewer.Core.HaddockTest qualified
import HaskellReviewer.Core.HighlightGoldenTest qualified
import HaskellReviewer.Core.HighlightTest qualified
import HaskellReviewer.Core.IndexQueueTest qualified
import HaskellReviewer.Core.InstanceKeyTest qualified
import HaskellReviewer.Core.LangGoldenTest qualified
import HaskellReviewer.Core.LangTest qualified
import HaskellReviewer.Core.LineDiff (warmUpLineDiff)
import HaskellReviewer.Core.LineDiffGoldenTest qualified
import HaskellReviewer.Core.LineDiffOracleTest qualified
import HaskellReviewer.Core.LineDiffTest qualified
import HaskellReviewer.Core.MarkdownTest qualified
import HaskellReviewer.Core.MarkdownUnlitTest qualified
import HaskellReviewer.Core.MarkersTest qualified
import HaskellReviewer.Core.ModulesGoldenTest qualified
import HaskellReviewer.Core.ModulesTest qualified
import HaskellReviewer.Core.NameTableTest qualified
import HaskellReviewer.Core.OccurrencesGoldenTest qualified
import HaskellReviewer.Core.OccurrencesTest qualified
import HaskellReviewer.Core.PackageGlobTest qualified
import HaskellReviewer.Core.ParseGoldenTest qualified
import HaskellReviewer.Core.ParserTest qualified
import HaskellReviewer.Core.PrefsTest qualified
import HaskellReviewer.Core.ProjectFileTest qualified
import HaskellReviewer.Core.ProjectGoldenTest qualified
import HaskellReviewer.Core.ProjectLoadTest qualified
import HaskellReviewer.Core.ProjectTest qualified
import HaskellReviewer.Core.ReferencesTest qualified
import HaskellReviewer.Core.RelPathTest qualified
import HaskellReviewer.Core.Renames (warmUpRenames)
import HaskellReviewer.Core.RenamesOracleTest qualified
import HaskellReviewer.Core.RenamesTest qualified
import HaskellReviewer.Core.ResolveGoldenTest qualified
import HaskellReviewer.Core.ResolveTest qualified
import HaskellReviewer.Core.RevspecTest qualified
import HaskellReviewer.Core.RichTextGoldenTest qualified
import HaskellReviewer.Core.RootTest qualified
import HaskellReviewer.Core.SearchTest qualified
import HaskellReviewer.Core.SemanticDiff.DeclDiff (warmUpDeclDiff)
import HaskellReviewer.Core.SemanticDiff.HeadMarks (warmUpHeadMarks)
import HaskellReviewer.Core.SemanticDiffComponentsTest qualified
import HaskellReviewer.Core.SemanticDiffDeclTest qualified
import HaskellReviewer.Core.SemanticDiffGoldenTest qualified
import HaskellReviewer.Core.SemanticDiffOtherTest qualified
import HaskellReviewer.Core.SemanticDiffTest qualified
import HaskellReviewer.Core.SimilarityTest qualified
import HaskellReviewer.Core.SourceLinksTest qualified
import HaskellReviewer.Core.SourceTextTest qualified
import HaskellReviewer.Core.TextSearchTest qualified
import HaskellReviewer.Core.TokensTest qualified
import HaskellReviewer.Core.WorkTreeTest qualified
import HaskellReviewer.Core.XdgTest qualified
import HaskellReviewer.Effects.AtomicFileTest qualified
import HaskellReviewer.Effects.Config (warmUpConfig)
import HaskellReviewer.Effects.ConfigTest qualified
import HaskellReviewer.Effects.FileSystemTest qualified
import HaskellReviewer.Effects.GitObjectsTest qualified
import HaskellReviewer.Effects.GitPlantedTest qualified
import HaskellReviewer.Effects.GitTest qualified
import HaskellReviewer.Effects.HelperTest qualified
import HaskellReviewer.Effects.Lang (warmUpLangs)
import HaskellReviewer.Effects.LangTest qualified
import HaskellReviewer.Effects.LogTest qualified
import HaskellReviewer.Effects.Parser (warmUpFacts, warmUpParser)
import HaskellReviewer.Effects.RevisionsTest qualified
import HaskellReviewer.Effects.Source (warmUpListing, warmUpObjects, warmUpWorkTree)
import HaskellReviewer.Effects.SourceTest qualified
import HaskellReviewer.Effects.Spawn (prepareSpawning)
import HaskellReviewer.Effects.SpawnTest qualified
import HaskellReviewer.Effects.TraceTest qualified
import HaskellReviewer.Effects.WorkTreeTest qualified
import HaskellReviewer.Server.Affected (warmUpAffectedRoute)
import HaskellReviewer.Server.AffectedTest qualified
import HaskellReviewer.Server.Api (warmUpSideNames)
import HaskellReviewer.Server.ApiGoldenTest qualified
import HaskellReviewer.Server.ApiTest qualified
import HaskellReviewer.Server.AssetsTest qualified
import HaskellReviewer.Server.CborTest qualified
import HaskellReviewer.Server.Changes (warmUpChangesRoute)
import HaskellReviewer.Server.ChangesTest qualified
import HaskellReviewer.Server.DiffTest qualified
import HaskellReviewer.Server.EventsTest qualified
import HaskellReviewer.Server.ListenTest qualified
import HaskellReviewer.Server.MarkdownTest qualified
import HaskellReviewer.Server.PageLinksTest qualified
import HaskellReviewer.Server.PageTest qualified
import HaskellReviewer.Server.Prefs (warmUpPrefs)
import HaskellReviewer.Server.Refs (warmUpRefs)
import HaskellReviewer.Server.RefsTest qualified
import HaskellReviewer.Server.Reload (warmUpReload)
import HaskellReviewer.Server.Router (warmUpGzip)
import HaskellReviewer.Server.RouterTest qualified
import HaskellReviewer.Server.Search (warmUpSearch)
import HaskellReviewer.Server.SidesTest qualified
import HaskellReviewer.Server.SourceTest qualified
import HaskellReviewer.Server.TextSearch (warmUpTextSearch)
import HaskellReviewer.Server.TextSearchTest qualified
import HaskellReviewer.Server.Wire.Changes (warmUpChangesWire)
import HaskellReviewer.Server.Wire.Page (warmUpPages)
import HaskellReviewer.Server.Wire.Source (warmUpSource)
import HaskellReviewer.Session.ChangesTest qualified
import HaskellReviewer.Session.ClientsTest qualified
import HaskellReviewer.Session.IndexTest qualified
import HaskellReviewer.Session.LiveTest qualified
import HaskellReviewer.Session.PrefsTest qualified
import HaskellReviewer.Session.ReloadTest qualified
import HaskellReviewer.Session.Resolve (warmUpResolve)
import HaskellReviewer.Session.ResolveTest qualified
import HaskellReviewer.Session.SnapshotTest qualified
import HaskellReviewer.Session.TextStoreTest qualified
import Test.Tasty (DependencyType (..), after, defaultMain, testGroup, withResource)
import Test.Tasty.HUnit (testCase)
import TestSupport (linearTimeGate, warmUpTempDirs)

main :: IO ()
main = do
  -- Like the real main, first: the tests spawn a lot, and some check
  -- what children inherit. See Note [No inherited fds] in
  -- "HaskellReviewer.Effects.Spawn".
  _ <- prepareSpawning
  -- The binary writes UTF-8 on stderr. Read it as UTF-8 even when the
  -- test runs under LC_ALL=C.
  setLocaleEncoding utf8
  -- Many tests make temp dirs, and the first ones run at the same time:
  -- build the shared values behind temp dir names once
  -- (Q-RTS-BLACKHOLE). Without this the 9.10 binary hung about 1 run in
  -- 100 in "Config load".
  warmUpTempDirs
  -- The search route's shared values: the API and Run tests search, and
  -- each serve warms it up again. Once here, before any test runs
  -- (Q-RTS-BLACKHOLE).
  warmUpSearch
  -- The side names, commit listing and commit reads, as the server does.
  warmUpSideNames
  warmUpListing
  warmUpObjects
  warmUpWorkTree
  -- The same for the refs route. It parses and resolves the warm-up
  -- project too, here on one thread.
  warmUpRefs
  -- Diff sessions read package facts, each after its own warm-up.
  warmUpFacts
  -- And for the text search route.
  warmUpTextSearch
  -- The line diff's paths, before its tests run in parallel.
  warmUpLineDiff
  -- And the file pairing's.
  warmUpRenames
  -- And the declaration diff's and head marks'.
  warmUpDeclDiff
  warmUpHeadMarks
  -- Tests run in parallel: share expensive values through withResource.
  -- See Note [Shared values in tests] in HaskellReviewer.Core.PackageGlobTest.
  defaultMain $
    testGroup
      "haskell-reviewer"
      [ Bench.ChangesTest.tests,
        Bench.DiffAnswerTest.tests,
        Bench.DiffFilesTest.tests,
        Bench.FallbacksTest.tests,
        Bench.GcLogTest.tests,
        Bench.IndexLogTest.tests,
        Bench.ModeTest.tests,
        Bench.ModuleListTest.tests,
        Bench.PathTest.tests,
        Bench.ProjectsTest.tests,
        Bench.QueriesTest.tests,
        Bench.RefsTest.tests,
        Bench.RtsStatsTest.tests,
        Bench.SessionTest.tests,
        Bench.ShellTest.tests,
        Bench.StatsTest.tests,
        Bench.TargetsTest.tests,
        Bench.UrlTest.tests,
        HaskellReviewer.App.CliTest.tests,
        -- Each test runs serve, which runs warmUpGzip, warmUpPrefs and
        -- warmUpReload: tests in parallel would build their shared
        -- values at once (Q-RTS-BLACKHOLE). Built once here first.
        withResource serveWarmUps (const (pure ())) $ \_ ->
          HaskellReviewer.App.RunTest.tests,
        HaskellReviewer.Core.AddressTest.tests,
        HaskellReviewer.Core.BlobIdTest.tests,
        HaskellReviewer.Core.EolTest.tests,
        HaskellReviewer.Core.WorkTreeTest.tests,
        HaskellReviewer.Core.CabalFileTest.tests,
        HaskellReviewer.Core.ChangedTest.tests,
        HaskellReviewer.Core.CodeColourTest.tests,
        HaskellReviewer.Core.DeclSimilarityTest.tests,
        HaskellReviewer.Core.DeclSimilarityTest.linearTests,
        -- toml-parser's and aeson's shared values, built before the
        -- tests use them in parallel (Q-RTS-BLACKHOLE).
        withResource (warmUpConfig >> warmUpPrefs >> warmUpLangs) (const (pure ())) $ \_ ->
          testGroup
            "Settings"
            [ HaskellReviewer.Core.ConfigGoldenTest.tests,
              HaskellReviewer.Core.LangGoldenTest.tests,
              HaskellReviewer.Core.LangTest.tests,
              HaskellReviewer.Core.LangTest.linearTests,
              HaskellReviewer.Core.PrefsTest.tests,
              HaskellReviewer.Effects.ConfigTest.tests,
              HaskellReviewer.Effects.LangTest.tests,
              HaskellReviewer.Session.PrefsTest.tests
            ],
        HaskellReviewer.Core.CommitFilesTest.tests,
        HaskellReviewer.Core.DiffTargetTest.tests,
        HaskellReviewer.Core.FileListTest.tests,
        HaskellReviewer.Core.GitTest.tests,
        HaskellReviewer.Core.IndexQueueTest.tests,
        -- The line diff tests are heavy (big diffs, GBs allocated): run
        -- beside the others, their GC pauses push 5 s guards in the
        -- parser tests over (D-321). So they wait for all else but the
        -- "Linear time" groups (which run after them). The line diff
        -- tests wait on "LineDiff gate", the "Linear time" groups on
        -- "Linear time gate" (D-321, D-378). Both gates go last:
        -- workers scan the waiting tests in list order.
        after AllFinish "/LineDiff gate/" $
          testGroup
            "LineDiff all"
            [ HaskellReviewer.Core.LineDiffGoldenTest.tests,
              HaskellReviewer.Core.LineDiffOracleTest.tests,
              HaskellReviewer.Core.LineDiffTest.tests,
              HaskellReviewer.Server.DiffTest.timeLimitTests,
              after AllFinish "/LineDiff all/ && !/LineDiff timing/" $
                HaskellReviewer.Core.LineDiffTest.timingTests
            ],
        HaskellReviewer.Core.MarkdownTest.tests,
        HaskellReviewer.Core.MarkersTest.tests,
        HaskellReviewer.Core.ModulesGoldenTest.tests,
        HaskellReviewer.Core.ModulesTest.tests,
        HaskellReviewer.Core.PackageGlobTest.tests,
        HaskellReviewer.Core.ProjectFileTest.tests,
        HaskellReviewer.Core.ProjectGoldenTest.tests,
        HaskellReviewer.Core.ProjectLoadTest.tests,
        HaskellReviewer.Core.ProjectTest.tests,
        HaskellReviewer.Core.RelPathTest.tests,
        HaskellReviewer.Core.RenamesTest.tests,
        -- Not with the line diff tests: they spawn git a lot, and a fork
        -- next to LineDiff's GB heaps is slow (D-324).
        HaskellReviewer.Core.RenamesOracleTest.tests,
        HaskellReviewer.Core.SimilarityTest.oracleTests,
        HaskellReviewer.Core.RevspecTest.tests,
        HaskellReviewer.Core.RootTest.tests,
        HaskellReviewer.Core.SearchTest.tests,
        HaskellReviewer.Core.SimilarityTest.tests,
        HaskellReviewer.Core.TextSearchTest.tests,
        HaskellReviewer.Core.TokensTest.tests,
        HaskellReviewer.Core.XdgTest.tests,
        HaskellReviewer.Effects.AtomicFileTest.tests,
        HaskellReviewer.Effects.FileSystemTest.tests,
        HaskellReviewer.Effects.GitObjectsTest.tests,
        HaskellReviewer.Effects.GitPlantedTest.tests,
        HaskellReviewer.Effects.GitTest.tests,
        HaskellReviewer.Effects.WorkTreeTest.tests,
        HaskellReviewer.Effects.HelperTest.tests,
        HaskellReviewer.Effects.LogTest.tests,
        HaskellReviewer.Effects.RevisionsTest.tests,
        HaskellReviewer.Effects.SourceTest.tests,
        HaskellReviewer.Effects.SpawnTest.tests,
        HaskellReviewer.Effects.TraceTest.tests,
        -- Build the parser's and CPP's shared values before the tests
        -- use them in parallel (Q-RTS-BLACKHOLE). A smaller warm-up
        -- still hung once in 300 runs on 9.12. The API tests parse too,
        -- and encode pages (Note [Page warm-up] in
        -- "HaskellReviewer.Server.Wire.Page") and source views (Note
        -- [Source view] in "HaskellReviewer.Server.Wire.Source").
        withResource
          (warmUpParser >> warmUpResolve >> warmUpPages >> warmUpSource)
          (const (pure ()))
          $ \_ ->
            testGroup
              "Parsing"
              [ HaskellReviewer.Core.CodeTest.tests,
                HaskellReviewer.Core.CppGoldenTest.tests,
                HaskellReviewer.Core.CppTest.tests,
                HaskellReviewer.Core.DeclsGoldenTest.tests,
                HaskellReviewer.Core.DeclsTest.tests,
                HaskellReviewer.Core.DeclsTest.linearTests,
                HaskellReviewer.Core.DocLinksTest.tests,
                HaskellReviewer.Core.HaddockTest.tests,
                HaskellReviewer.Core.HaddockTest.linearTests,
                HaskellReviewer.Core.HighlightGoldenTest.tests,
                HaskellReviewer.Core.HighlightTest.tests,
                HaskellReviewer.Core.HighlightTest.linearTests,
                HaskellReviewer.Core.MarkdownTest.linearTests,
                HaskellReviewer.Core.InstanceKeyTest.tests,
                -- The library is a test-only oracle: its shared values
                -- too, built once (Q-RTS-BLACKHOLE).
                withResource
                  HaskellReviewer.Core.MarkdownUnlitTest.warmUpOracle
                  (const (pure ()))
                  (const HaskellReviewer.Core.MarkdownUnlitTest.tests),
                HaskellReviewer.Core.MarkdownUnlitTest.linearTests,
                HaskellReviewer.Core.NameTableTest.tests,
                HaskellReviewer.Core.OccurrencesGoldenTest.tests,
                HaskellReviewer.Core.OccurrencesTest.tests,
                HaskellReviewer.Core.OccurrencesTest.linearTests,
                HaskellReviewer.Core.ParseGoldenTest.tests,
                HaskellReviewer.Core.ParserTest.tests,
                HaskellReviewer.Core.ParserTest.linearTests,
                HaskellReviewer.Core.ReferencesTest.tests,
                HaskellReviewer.Core.AffectedGoldenTest.tests,
                HaskellReviewer.Core.AffectedTest.tests,
                HaskellReviewer.Core.ResolveGoldenTest.tests,
                HaskellReviewer.Core.ResolveTest.tests,
                HaskellReviewer.Core.ResolveTest.linearTests,
                HaskellReviewer.Core.RichTextGoldenTest.tests,
                HaskellReviewer.Core.SemanticDiffComponentsTest.tests,
                HaskellReviewer.Core.SemanticDiffDeclTest.tests,
                HaskellReviewer.Core.SemanticDiffGoldenTest.tests,
                HaskellReviewer.Core.SemanticDiffOtherTest.tests,
                HaskellReviewer.Core.SemanticDiffTest.tests,
                HaskellReviewer.Core.SourceLinksTest.tests,
                HaskellReviewer.Core.SourceLinksTest.linearTests,
                HaskellReviewer.Core.SourceTextTest.tests,
                HaskellReviewer.Session.IndexTest.parsingTests,
                HaskellReviewer.Session.ResolveTest.tests,
                -- Both share the API fixtures: built once, here. And the
                -- prefs and changes routes run in parallel: warmed up like
                -- the server.
                withResource warmUpApi (const (pure ())) $ \_ ->
                  testGroup
                    "API"
                    [ HaskellReviewer.Server.ApiGoldenTest.tests,
                      HaskellReviewer.Server.ApiTest.tests,
                      HaskellReviewer.Server.RefsTest.tests,
                      HaskellReviewer.Server.SidesTest.tests,
                      HaskellReviewer.Server.DiffTest.tests,
                      HaskellReviewer.Server.ChangesTest.tests,
                      HaskellReviewer.Server.AffectedTest.tests,
                      HaskellReviewer.Server.SourceTest.tests,
                      HaskellReviewer.Server.TextSearchTest.tests,
                      HaskellReviewer.Effects.SourceTest.parsingTests
                    ],
                HaskellReviewer.Server.PageLinksTest.tests,
                HaskellReviewer.Server.PageLinksTest.linearTests,
                HaskellReviewer.Server.MarkdownTest.tests,
                HaskellReviewer.Server.PageTest.tests
              ],
        HaskellReviewer.Server.AssetsTest.tests,
        HaskellReviewer.Server.CborTest.tests,
        HaskellReviewer.Server.EventsTest.tests,
        HaskellReviewer.Server.ListenTest.tests,
        HaskellReviewer.Server.RouterTest.tests,
        HaskellReviewer.Session.ClientsTest.tests,
        HaskellReviewer.Session.IndexTest.tests,
        HaskellReviewer.Session.LiveTest.tests,
        HaskellReviewer.Session.ChangesTest.tests,
        -- The route decodes JSON: aeson's shared values first.
        withResource warmUpReload (const (pure ())) $ \_ ->
          HaskellReviewer.Session.ReloadTest.tests,
        HaskellReviewer.Session.SnapshotTest.tests,
        HaskellReviewer.Session.TextStoreTest.tests,
        ExeTest.tests,
        -- Last: see the line diff tests above.
        after AllFinish "!/LineDiff/ && !/Linear time/" $
          testCase "LineDiff gate" (pure ()),
        linearTimeGate
      ]

-- | What serve warms up and the tests run in parallel.
serveWarmUps :: IO ()
serveWarmUps = warmUpGzip >> warmUpPrefs >> warmUpReload

-- | What the API group shares: the fixtures, and the routes' shared
-- values (the prefs, the Changes encoder).
warmUpApi :: IO ()
warmUpApi =
  forceFixtures
    >> warmUpPrefs
    >> warmUpChangesWire
    >> warmUpChangesRoute
    >> warmUpAffectedRoute
