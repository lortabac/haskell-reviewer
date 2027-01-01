-- | Unit tests for Other changes. The fixture cases are in
-- "HaskellReviewer.Core.SemanticDiffGoldenTest" (other-*).
module HaskellReviewer.Core.SemanticDiffOtherTest (tests) where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Cpp (CppEnv (..), FlagSource (..), macroFlag)
import HaskellReviewer.Core.Cpp.Facts (packageFacts)
import HaskellReviewer.Core.DeclSimilarity (defaultRenameThreshold)
import HaskellReviewer.Core.LineDiff (Op (..), Run (..))
import HaskellReviewer.Core.Modules (ModuleId (..))
import HaskellReviewer.Core.Parser
  ( ParseSettings (..),
    defaultParseSettings,
    parseSource,
    parseWithFacts,
  )
import HaskellReviewer.Core.Project
  ( ComponentName (..),
    ModuleName (..),
    PackageName (..),
  )
import HaskellReviewer.Core.RelPath (RelPath, relPathFromSegments)
import HaskellReviewer.Core.Renames
  ( ChangeNote,
    ExecChange (..),
    ModifiedFile (..),
    RenameStep (..),
    RenamedFile (..),
  )
import HaskellReviewer.Core.Renames qualified as Renames
import HaskellReviewer.Core.SemanticDiff
  ( Area (..),
    AreaChange (..),
    BothFound (..),
    BothOther (..),
    Changes (..),
    ComponentRef (..),
    ModuleOther (..),
    ModulePair (..),
    ModuleSide (..),
    NotParsedOn (..),
    OnBoth (OnBoth),
    Other (..),
    OtherFound (..),
    PairSides (..),
    SettingsGroup (..),
    SettingsOwner (..),
    SideContent (..),
    SideLine (..),
    TextDiff (..),
    forceChanges,
    semanticDiff,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Similarity (maxScore)
import HaskellReviewer.Core.Span (Line (..))
import SemanticDiffSupport
  ( Loose (..),
    SideText (..),
    diffPairs,
    looseModule,
    moduleSideWith,
    onBoth,
    sideText,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Semantic diff: other changes"
    [ testCase "settings only: per component, not with an entry" settingsGroups,
      testCase "settings only: a package counts if CPP asked for it" packageUsed,
      testCase "both sides not parsed: nothing if equal, else both" bothNotParsed,
      testCase "one side not parsed, same text, other settings: not parsed" oneNotParsed,
      testCase "line diff too slow" tooSlow,
      testCase "not diffed: text changed if not parsed, too slow if parsed" notDiffed,
      testCase "file lines: module paths left out, in path order" fileLines,
      testCase "every area, with its first line" everyArea,
      testCase "no module line" noModuleLine,
      testCase "no export list" noExportList,
      testCase "a block comment edited inside: other" blockComment,
      testCase "a declaration moved with its comment: nothing" movedWithComment,
      testCase "forceChanges reaches inside other changes" forced
    ]

-- * Helpers

aPath :: RelPath
aPath = (looseModule "A.hs").path

path :: Text -> RelPath
path t =
  fromMaybe (error ("bad path " <> show t)) (relPathFromSegments (Text.splitOn "/" t))

side :: RelPath -> ParseSettings -> Text -> SideText
side p s t = sideText p s t (parseSource s t)

-- | The other changes of A.hs, from two texts.
othersA :: Text -> Text -> [Other]
othersA b h =
  (diffPairs defaultRenameThreshold [bothA b h]).others

-- | A.hs on both sides, default settings.
bothA :: Text -> Text -> ModulePair
bothA b h =
  ModulePair (looseModule "A.hs").id (onBoth (fmap plain Pair {base = b, head = h}))
  where
    plain = side aPath defaultParseSettings

-- | A.hs on both sides, and what was found.
bothOn :: BothFound -> OtherFound
bothOn f = Both BothOther {paths = Pair aPath aPath, found = f}

-- | The areas and lines of the module lines.
areas :: [Other] -> [(Area, SideLine)]
areas os =
  [ (a.area, a.first)
  | InModule m <- os,
    Both b <- [m.found],
    OutsideUnits as <- [b.found],
    a <- NonEmpty.toList as
  ]

withFlag :: Text -> ParseSettings
withFlag w = case macroFlag CppOptions w of
  Just f -> defaultParseSettings {cpp = defaultParseSettings.cpp {flags = [f]}}
  Nothing -> error ("bad flag " <> show w)

-- * Tests

settingsGroups :: Assertion
settingsGroups =
  (diffPairs defaultRenameThreshold pairs).others
    @?= [ SettingsOnly SettingsGroup {owner = InComponent (ref Lib), count = 2},
          SettingsOnly SettingsGroup {owner = InComponent (ref (Exe "x")), count = 1}
        ]
  where
    pkg = PackageName "p"
    ref c = ComponentRef {package = pkg, component = c}
    plain n = "module " <> n <> " where\nf :: Int\nf = 1\n"
    -- Same text; the flag switches the body: an entry.
    switched =
      Text.unlines
        [ "{-# LANGUAGE CPP #-}",
          "module M4 where",
          "f :: Int",
          "#ifdef FOO",
          "f = 1",
          "#else",
          "f = 2",
          "#endif"
        ]
    pair c n t =
      ModulePair
        { module_ = ComponentModule pkg c (ModuleName n),
          sides =
            onBoth
              Pair
                { base = side (path (n <> ".hs")) defaultParseSettings t,
                  head = side (path (n <> ".hs")) (withFlag "-DFOO") t
                }
        }
    pairs =
      [ pair (Exe "x") "M3" (plain "M3"),
        pair Lib "M1" (plain "M1"),
        pair Lib "M2" (plain "M2"),
        pair Lib "M4" switched
      ]

-- | Head drops a package (D-430).
packageUsed :: Assertion
packageUsed = do
  found "module A where\nf = 1\n" @?= 0
  found "{-# LANGUAGE CPP #-}\nmodule A where\n#ifdef MIN_VERSION_b\n#endif\n" @?= 0
  found "{-# LANGUAGE CPP #-}\nmodule A where\n#ifdef MIN_VERSION_a\n#endif\n" @?= 1
  where
    found t = length (diffPairs defaultRenameThreshold [pair t]).others
    pair t =
      ModulePair
        (looseModule "A.hs").id
        ( BothSides
            (OnBoth (Pair (with ["a", "b"] t) (with ["b"] t)) (TextDiffed [Run Equal 9]))
        )
    with ps t =
      let s = defaultParseSettings {cpp = defaultParseSettings.cpp {facts = facts ps}}
       in moduleSideWith aPath s t (parseWithFacts s t)
    facts = packageFacts . map PackageName

notParsedSide :: ModuleSide
notParsedSide =
  ModuleSide {path = aPath, settings = defaultParseSettings, content = SideNotParsed}

bothNotParsed :: Assertion
bothNotParsed = do
  others [Run Equal 3] @?= []
  others [Run Equal 1, Run Delete 1, Run Insert 1]
    @?= [ InModule
            ModuleOther
              { module_ = (looseModule "A.hs").id,
                found = bothOn (NotParsed NotParsedOnBoth)
              }
        ]
  where
    others rs =
      ( diffPairs
          defaultRenameThreshold
          [ ModulePair
              (looseModule "A.hs").id
              (BothSides (OnBoth (Pair notParsedSide notParsedSide) (TextDiffed rs)))
          ]
      ).others

oneNotParsed :: Assertion
oneNotParsed =
  [m.found | InModule m <- c.others]
    @?= [bothOn (NotParsed NotParsedOnHead)]
  where
    t = "module A where\nf = 1\n"
    parsed = (side aPath defaultParseSettings t).side
    flagged = notParsedSide {settings = withFlag "-DFOO"}
    c =
      diffPairs
        defaultRenameThreshold
        [ ModulePair
            (looseModule "A.hs").id
            (BothSides (OnBoth (Pair flagged parsed) (TextDiffed [Run Equal 2])))
        ]

tooSlow :: Assertion
tooSlow = do
  let s t = (side aPath defaultParseSettings t).side
      sides =
        Pair
          { base = s "module A where\nf = 1\n",
            head = s "module A where\nf = 2\n"
          }
      c =
        diffPairs
          defaultRenameThreshold
          [ModulePair (looseModule "A.hs").id (BothSides (OnBoth sides TextDiffTooSlow))]
  c.others
    @?= [ InModule
            ModuleOther
              { module_ = (looseModule "A.hs").id,
                found = bothOn OtherTooSlow
              }
        ]

-- | 'TextNotDiffed': see Note [Other changes].
notDiffed :: Assertion
notDiffed = do
  let s x = (side aPath defaultParseSettings x).side
      t = "module A where\nf = 1\n"
      run sides =
        ( diffPairs
            defaultRenameThreshold
            [ModulePair (looseModule "A.hs").id (BothSides (OnBoth sides TextNotDiffed))]
        ).others
      one f = [InModule ModuleOther {module_ = (looseModule "A.hs").id, found = bothOn f}]
  -- Same text and settings, base not parsed: still counts as changed.
  run Pair {base = notParsedSide, head = s t} @?= one (NotParsed NotParsedOnBase)
  run Pair {base = s t, head = s "module A where\nf = 2\n"} @?= one OtherTooSlow
  run Pair {base = s t, head = s t} @?= []

fileLines :: Assertion
fileLines =
  [c | FileOther c <- (semanticDiff defaultRenameThreshold pairs changes).others]
    @?= [ toText,
          renamed,
          Renames.Removed (path "c.cabal"),
          Renames.Removed (path "same.txt"),
          Renames.Added (path "same.txt"),
          Renames.Added (path "z.txt")
        ]
  where
    t = "module A where\nf = 1\n"
    sideOf n = (side (path (n <> ".hs")) s ("module " <> n <> " where\nf = 1\n")).side
    pairs =
      [ bothA t t,
        ModulePair (looseModule "B.hs").id (HeadOnly (sideOf "B")),
        ModulePair (looseModule "C.hs").id (BaseOnly (sideOf "C")),
        ModulePair (looseModule "D.hs").id (HeadOnly (sideOf "D"))
      ]
    rename a b =
      Renames.Renamed
        RenamedFile
          { from = path a,
            to = path b,
            score = maxScore,
            step = ExactStep,
            exec = SameExec
          }
    -- A module path renamed to one that is not: kept, with both paths.
    toText = rename "A.hs" "A.txt"
    s = defaultParseSettings
    modified p =
      Renames.Modified ModifiedFile {path = path p, note = Nothing :: Maybe ChangeNote}
    renamed = rename "docs/a.md" "b.md"
    changes =
      [ Renames.Added (path "z.txt"),
        modified "A.hs",
        Renames.Added (path "B.hs"),
        renamed,
        Renames.Added (path "same.txt"),
        rename "C.hs" "D.hs",
        toText,
        Renames.Removed (path "same.txt"),
        Renames.Removed (path "c.cabal")
      ]

everyArea :: Assertion
everyArea =
  areas (othersA (Text.unlines base) (Text.unlines head'))
    @?= [ (FilePragmas, OnHead (Line 1)),
          (HeaderArea, OnHead (Line 2)),
          (ExportList, OnHead (Line 4)),
          (Imports, OnHead (Line 8)),
          (SpliceArea, OnHead (Line 14)),
          (OtherText, OnHead (Line 10)),
          (NoTokenText, OnHead (Line 16))
        ]
  where
    base =
      [ "{-# LANGUAGE TemplateHaskell, CPP #-}",
        "-- | Doc.",
        "module A",
        "  ( f,",
        "  )",
        "where",
        "",
        "import Data.List (sort)",
        "",
        "-- top",
        "f :: Int",
        "f = 1",
        "",
        "makeLenses ''Int",
        "#if 0",
        "old",
        "#endif"
      ]
    head' =
      [ "{-# LANGUAGE TemplateHaskell, CPP, LambdaCase #-}",
        "-- | Docs.",
        "module A",
        "  ( f, sort,",
        "  )",
        "where",
        "",
        "import Data.List (sort, nub)",
        "",
        "-- top two",
        "f :: Int",
        "f = 1",
        "",
        "makePrisms ''Int",
        "#if 0",
        "new",
        "#endif"
      ]

noModuleLine :: Assertion
noModuleLine =
  areas (othersA (t "LambdaCase" "sort") (t "MultiWayIf" "nub"))
    @?= [(FilePragmas, OnHead (Line 1)), (Imports, OnHead (Line 2))]
  where
    t ext name =
      Text.unlines
        [ "{-# LANGUAGE " <> ext <> " #-}",
          "import Data.List (" <> name <> ")",
          "main :: IO ()",
          "main = pure ()"
        ]

noExportList :: Assertion
noExportList =
  areas (othersA (t "module A where" "sort") (t warned "nub"))
    @?= [(HeaderArea, OnHead (Line 1)), (Imports, OnHead (Line 2))]
  where
    warned = "module A {-# WARNING \"x\" #-} where"
    t m name = Text.unlines [m, "import Data.List (" <> name <> ")", "f :: Int", "f = 1"]

blockComment :: Assertion
blockComment =
  areas (othersA (t "two") (t "deux")) @?= [(OtherText, OnHead (Line 3))]
  where
    t w =
      Text.unlines
        ["module A where", "{- one", "   " <> w, "   three -}", "f :: Int", "f = 1"]

movedWithComment :: Assertion
movedWithComment =
  othersA (t (a <> b)) (t (b <> a))
    @?= []
  where
    t ls = Text.unlines ("module A where" : ls)
    a = ["-- About f.", "f :: Int", "f = 1", ""]
    b = ["g :: Int", "g = 2", ""]

forced :: Assertion
forced = do
  mustThrow [InModule ModuleOther {module_ = aId, found = Both both}]
  mustThrow [SettingsOnly SettingsGroup {owner = LooseModules, count = 1}, error "inside"]
  where
    aId = (looseModule "A.hs").id
    bottom = error "inside"
    both =
      BothOther
        { paths = Pair aPath aPath,
          found = OutsideUnits (AreaChange OtherText (OnHead (Line 1)) :| [bottom])
        }
    mustThrow os = do
      r <- try (evaluate (forceChanges (Changes [] [] os)))
      case r of
        Left (ErrorCall m) -> m @?= "inside"
        Right () -> assertFailure "not forced"
