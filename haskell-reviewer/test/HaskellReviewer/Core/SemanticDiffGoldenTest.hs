-- | Golden tests for the semantic diff: each case is a dir in
-- fixtures/semdiff with base.hs and head.hs (a missing one: the module
-- is on one side only), loaded as the loose module A.hs. The result is
-- dumped to changes.json next to them.
--
-- Tests run from the package dir, so fixtures/semdiff is one level up.
module HaskellReviewer.Core.SemanticDiffGoldenTest (tests) where

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (sort)
import Data.Text.Encoding qualified as Text.Encoding
import HaskellReviewer.Core.Parser (defaultParseSettings)
import HaskellReviewer.Core.SemanticDiff
  ( ModulePair (..),
    ModuleSide,
    PairSides (..),
    semanticDiff,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Effects.Parser (parseGuarded)
import SemanticDiffDump (dumpChanges)
import SemanticDiffSupport (Loose (..), looseModule, moduleSide)
import System.Directory qualified as Dir
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup "Semantic diff fixtures" $
    testCase "every fixture has a test, and the other way round" noStale
      : [ goldenVsString c (fixtureDir <> c <> "/changes.json") (run c)
        | c <- cases
        ]

-- | One dir each. Expected classes: spikes/semantic-diff/cases/expected.tsv
-- for the cases from the spike.
cases :: [FilePath]
cases =
  [ -- Formatting.
    "whitespace",
    "comment",
    "cpp-excluded-in-extent",
    -- Docs, and docs-also.
    "haddock",
    "haddock-reflow",
    "sig-docs",
    "body-docs",
    -- Signature.
    "sig",
    "fixity",
    "warning",
    "record-field",
    "gadt-con",
    "type-con-same-name",
    "shared-sig",
    -- Body.
    "body",
    "inline",
    "pattern-synonym",
    "two-on-one-line",
    -- Classes and methods.
    "class-method-sig",
    "class-context",
    "minimal",
    "default-method",
    "assoc-default",
    "class-add-method",
    "class-blank-line",
    -- Instances and deriving (D-20).
    "deriving-added",
    "deriving-removed",
    "deriving-via",
    "clause-via-swap",
    "strategy",
    "clause-standalone",
    "standalone-to-clause",
    "clause-standalone-unlisted",
    "alpha-head",
    "alpha-head-comment",
    "alpha-assoc-instance",
    "alpha-instance-sig",
    "alpha-deriving-via",
    "inst-context",
    "mptc",
    "assoc-instance",
    "assoc-instance-only",
    "type-family-instance",
    "data-instance",
    "duplicate-keys",
    -- Added and removed.
    "added",
    "removed",
    "module-added",
    "module-removed",
    -- No entry: unchanged, or text outside every unit.
    "unchanged",
    "moved-in-file",
    "cpp-excluded",
    "splice",
    "parse-error",
    "trailing-comment"
  ]

fixtureDir :: FilePath
fixtureDir = "../fixtures/semdiff/"

run :: FilePath -> IO LBS.ByteString
run c = do
  b <- side "base.hs"
  h <- side "head.hs"
  sides <- case (b, h) of
    (Just x, Just y) -> pure (BothSides Pair {base = x, head = y})
    (Just x, Nothing) -> pure (BaseOnly x)
    (Nothing, Just y) -> pure (HeadOnly y)
    (Nothing, Nothing) -> assertFailure ("no side in " <> c)
  pure (dumpChanges (semanticDiff [ModulePair {module_ = a.id, sides = sides}]))
  where
    a = looseModule "A.hs"
    side :: FilePath -> IO (Maybe ModuleSide)
    side f = do
      let file = fixtureDir <> c <> "/" <> f
      there <- Dir.doesFileExist file
      if there
        then do
          text <- Text.Encoding.decodeUtf8Lenient <$> BS.readFile file
          Just . moduleSide a.path defaultParseSettings text
            <$> parseGuarded defaultParseSettings text
        else pure Nothing

-- | Fail if a dir has no case, or holds something else.
noStale :: IO ()
noStale = do
  dirs <- Dir.listDirectory fixtureDir
  sort dirs @?= sort cases
  mapM_ files dirs
  where
    files d = do
      fs <- Dir.listDirectory (fixtureDir <> d)
      let extra = [f | f <- fs, f `notElem` ["base.hs", "head.hs", "changes.json"]]
      (d, extra) @?= (d, [])
