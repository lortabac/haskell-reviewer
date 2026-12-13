-- | Golden tests for the semantic diff: each case is a dir in
-- fixtures/semdiff with base.hs and head.hs (a missing one: the module
-- is on one side only), loaded as the loose module A.hs. Or, for more
-- modules, dirs base and head (a missing one: no module on that side):
-- each X.hs in them is the loose module X.hs, and each other file is a
-- change of the file pairing (added, removed, or modified if its bytes
-- differ). The result is dumped to changes.json next to them. A few
-- cases also dump each entry's declaration diff and head marks to
-- decl-diffs.txt.
--
-- Tests run from the package dir, so fixtures/semdiff is one level up.
module HaskellReviewer.Core.SemanticDiffGoldenTest (tests) where

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import HaskellReviewer.Core.DeclSimilarity (defaultRenameThreshold)
import HaskellReviewer.Core.Parser (defaultParseSettings)
import HaskellReviewer.Core.RelPath (RelPath, relPathFromSegments)
import HaskellReviewer.Core.Renames (Change (..), ModifiedFile (..))
import HaskellReviewer.Core.SemanticDiff
  ( ModulePair (..),
    semanticDiff,
  )
import HaskellReviewer.Effects.Parser (parseGuarded)
import SemanticDiffDump (dumpChanges, dumpDeclDiffs)
import SemanticDiffSupport (Loose (..), SideText, looseModule, pairSides, sideText)
import System.Directory qualified as Dir
import System.FilePath (takeExtension)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup "Semantic diff fixtures" $
    testCase "every fixture has a test, and the other way round" noStale
      : [ goldenVsString c (fixtureDir <> c <> "/changes.json") (run c)
        | c <- cases
        ]
        <> [ goldenVsString
               (c <> " (decl diffs)")
               (fixtureDir <> c <> "/decl-diffs.txt")
               (runDeclDiffs c)
           | c <- declCases
           ]

-- | The cases that also dump decl-diffs.txt.
declCases :: [FilePath]
declCases = ["cross-module-move", "move-sig", "sig", "class-context", "rename-09"]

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
    "newtype-instance",
    "family-kind-change",
    "duplicate-keys",
    -- Qualified keys (D-407).
    "qualified-classes",
    "qualified-head-types",
    "qualified-families",
    "qualified-alias-rename",
    "qualified-import-retarget",
    "qualified-spelling",
    "qualified-move-wins",
    -- Added and removed.
    "added",
    "removed",
    "module-added",
    "module-removed",
    "module-only-added",
    -- Moves and renames (the first nine from the spike).
    "cross-module-move",
    "move-sig",
    "ambiguous-move",
    "rename-09",
    "rename-075",
    "rename-short",
    "rename-substring",
    "rename-haddock",
    "rename-haddock-body",
    "module-moved",
    "module-moved-edited",
    "module-moved-split",
    "move-instance",
    "move-docs",
    "move-and-rename",
    "rename-short-differs",
    "rename-tie",
    "rename-other-kind",
    "rename-instance",
    "rename-string",
    "rename-comment",
    "rename-operator",
    "rename-type-con",
    "rename-type-instances",
    -- Instances that follow a renamed type or class.
    "rename-type-standalone",
    "rename-type-instance-body",
    "rename-type-instance-string",
    "rename-type-mptc",
    "rename-type-other-arg",
    "rename-type-family",
    "rename-type-via",
    "rename-type-moved",
    "rename-type-shared-keys",
    "rename-class-instances",
    "rename-type-qualified",
    "rename-type-qualified-other",
    "rename-qualified-call",
    "rename-type-possessive",
    "rename-type-shared-partial",
    "rename-type-qualified-classes",
    "rename-type-moved-qualified",
    "rename-type-and-class",
    "rename-type-operator",
    -- No entry: unchanged, or moved in its file.
    "unchanged",
    "moved-in-file",
    -- Other changes.
    "cpp-excluded",
    "splice",
    "parse-error",
    "trailing-comment",
    "other-file-pragmas",
    "other-pragma-reorder",
    "other-pragma-after-comment",
    "other-module-header",
    "other-export-list",
    "other-export-reorder",
    "other-imports",
    "other-import-reorder",
    "other-top-comment",
    "other-pragmas-block",
    "other-cpp-between-decls",
    "other-blank-only",
    "other-blank-with-entry",
    "other-trailing-space",
    "other-moved-with-comment",
    "other-moved-three",
    "other-import-reverse",
    "other-licence-header",
    "splice-two",
    "splice-moved",
    "not-parsed-base",
    "module-added-not-parsed",
    "other-files",
    "module-only-reexport"
  ]

fixtureDir :: FilePath
fixtureDir = "../fixtures/semdiff/"

run :: FilePath -> IO LBS.ByteString
run c = do
  l <- load c
  pure (dumpChanges (semanticDiff defaultRenameThreshold l.pairs l.files))

runDeclDiffs :: FilePath -> IO LBS.ByteString
runDeclDiffs c = do
  l <- load c
  pure (dumpDeclDiffs l.pairs (semanticDiff defaultRenameThreshold l.pairs l.files))

-- | A case's modules, and the changes of the other files.
data Loaded = Loaded
  { pairs :: [ModulePair],
    files :: [Change]
  }

load :: FilePath -> IO Loaded
load c = do
  multiBase <- Dir.doesDirectoryExist (dir <> "/base")
  multiHead <- Dir.doesDirectoryExist (dir <> "/head")
  pairs <- if multiBase || multiHead then modules else oneModule
  changes <- if multiBase || multiHead then otherFiles else pure []
  pure Loaded {pairs = pairs, files = changes}
  where
    dir = fixtureDir <> c
    -- base.hs and head.hs: the module A.hs.
    oneModule = do
      b <- side "A.hs" (dir <> "/base.hs")
      h <- side "A.hs" (dir <> "/head.hs")
      pure [pairOf "A.hs" b h]
    -- base/X.hs and head/X.hs: the module X.hs.
    modules = do
      bs <- hsFiles (dir <> "/base")
      hs <- hsFiles (dir <> "/head")
      mapM
        ( \f -> do
            b <- side f (dir <> "/base/" <> f)
            h <- side f (dir <> "/head/" <> f)
            pure (pairOf f b h)
        )
        (Map.keys (Map.fromList [(f, ()) | f <- bs <> hs]))
    hsFiles d = filter (\f -> takeExtension f == ".hs") <$> filesIn d
    filesIn d = do
      there <- Dir.doesDirectoryExist d
      if there then Dir.listDirectory d else pure []
    -- The files that are not modules: changes of the file pairing.
    otherFiles = do
      bs <- filter (\f -> takeExtension f /= ".hs") <$> filesIn (dir <> "/base")
      hs <- filter (\f -> takeExtension f /= ".hs") <$> filesIn (dir <> "/head")
      concat
        <$> mapM
          (fileChange bs hs)
          (Map.keys (Map.fromList [(f, ()) | f <- bs <> hs]))
    fileChange bs hs f = case (f `elem` bs, f `elem` hs) of
      (True, True) -> do
        b <- BS.readFile (dir <> "/base/" <> f)
        h <- BS.readFile (dir <> "/head/" <> f)
        pure [Modified ModifiedFile {path = relPath f, note = Nothing} | b /= h]
      (True, False) -> pure [Removed (relPath f)]
      _ -> pure [Added (relPath f)]
    relPath :: FilePath -> RelPath
    relPath f = fromMaybe (error ("bad path " <> f)) (relPathFromSegments [Text.pack f])
    pairOf f b h =
      ModulePair
        { module_ = (looseModule (Text.pack f)).id,
          sides = fromMaybe (error ("no side in " <> c)) (pairSides b h)
        }
    side :: FilePath -> FilePath -> IO (Maybe SideText)
    side f file = do
      there <- Dir.doesFileExist file
      if there
        then do
          text <- Text.Encoding.decodeUtf8Lenient <$> BS.readFile file
          Just . sideText (looseModule (Text.pack f)).path defaultParseSettings text
            <$> parseGuarded defaultParseSettings text
        else pure Nothing

-- | Fail if a dir has no case, or holds something else. A case has
-- base.hs and head.hs, or the dirs base and head, never both.
noStale :: IO ()
noStale = do
  dirs <- Dir.listDirectory fixtureDir
  sort dirs @?= sort cases
  mapM_ files dirs
  where
    files d = do
      fs <- Dir.listDirectory (fixtureDir <> d)
      let multi = any (`elem` ["base", "head"]) fs
          decl = ["decl-diffs.txt" | d `elem` declCases]
          allowed
            | multi = ["base", "head", "changes.json"] <> decl
            | otherwise = ["base.hs", "head.hs", "changes.json"] <> decl
          extra = [f | f <- fs, f `notElem` allowed]
      (d, extra) @?= (d, [])
