-- | Unit tests and properties for the semantic diff. The fixture cases
-- are in "HaskellReviewer.Core.SemanticDiffGoldenTest".
module HaskellReviewer.Core.SemanticDiffTest (tests) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as BS
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import HaskellReviewer.Core.Cpp (CppEnv (..), FlagSource (..), macroFlag)
import HaskellReviewer.Core.Decls (Extent (..), Part (..))
import HaskellReviewer.Core.ModuleModel (ModuleParse (..))
import HaskellReviewer.Core.Names (renderDeclId)
import HaskellReviewer.Core.Parser
  ( ParseSettings (..),
    defaultParseSettings,
    parseSource,
  )
import HaskellReviewer.Core.RelPath (RelPath)
import HaskellReviewer.Core.SemanticDiff
  ( Change (..),
    ChangedEntry (..),
    Changes (..),
    DeclRef (..),
    DocsAlso (..),
    Entry (..),
    ModulePair (..),
    ModuleSide (..),
    PairSides (..),
    SideContent (..),
    UnitKind (..),
    forceChanges,
    semanticDiff,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Span (..))
import HaskellReviewer.Effects.Parser (parseGuarded)
import Hedgehog
  ( Gen,
    Property,
    PropertyT,
    annotate,
    assert,
    failure,
    forAll,
    property,
    (===),
  )
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import SemanticDiffSupport
  ( GenDecl (..),
    GenModule (..),
    Loose (..),
    addComments,
    editGaps,
    editModule,
    genModule,
    looseModule,
    mainLineChanged,
    moduleSide,
    renameVars,
    renderModule,
  )
import System.Directory qualified as Dir
import System.FilePath (takeExtension)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "Semantic diff"
    [ testCase "a CPP flag that switches a body: body changed" cppBody,
      testCase "a CPP flag that makes a name a macro: body changed" cppMacro,
      testCase "other settings, same tokens: no entry" settingsOnly,
      testCase "a side not parsed: no entries, other modules unaffected" notParsed,
      testCase "every decls fixture against itself: nothing" fixturesSame,
      testCase "forceChanges forces a result" forced,
      testCase "the class unit doesn't overlap its methods" classCut,
      testCase "shared keys, both untouched: no notice" sharedUntouched,
      testCase "shared keys, 2 on base, 1 on head: removed and a notice" sharedRemoved,
      testProperty "same module on both sides: nothing" propSame,
      testProperty "whitespace edits: formatting only" propWhitespace,
      testProperty "comment edits: formatting only" propComments,
      testProperty "other instance variables: nothing" propRename,
      testProperty "the order of the modules doesn't matter" propOrder
    ]

-- * Helpers

-- | One module, A.hs, on both sides.
diffA :: Pair ModuleSide -> Changes
diffA p = semanticDiff [ModulePair (looseModule "A.hs").id (BothSides p)]

-- | A.hs on both sides, each text with its settings.
diffOne :: Pair (ParseSettings, Text) -> Changes
diffOne = diffA . fmap (\(s, t) -> moduleSide aPath s t (parseSource s t))

aPath :: RelPath
aPath = (looseModule "A.hs").path

-- | A module text, with the default settings.
withText :: Text -> (ParseSettings, Text)
withText t = (defaultParseSettings, t)

-- | A flag from a -D word.
withFlag :: Text -> ParseSettings
withFlag w = case macroFlag CppOptions w of
  Just f -> defaultParseSettings {cpp = defaultParseSettings.cpp {flags = [f]}}
  Nothing -> error ("bad flag " <> show w)

-- | Each entry's class and main id.
summary :: Changes -> [(Text, Text)]
summary c = map one c.entries
  where
    one = \case
      Added r -> ("added", renderDeclId r.id)
      Removed r -> ("removed", renderDeclId r.id)
      Changed e -> (changeName e.change, renderDeclId e.head.id)
    changeName = \case
      SignatureChanged d -> "signature" <> also d
      BodyChanged d -> "body" <> also d
      DocsChanged -> "docs"
      FormattingOnly -> "formatting"
    also = \case
      DocsSame -> ""
      DocsChangedToo -> " +docs"

-- * Unit tests

cppText :: Text
cppText =
  Text.unlines
    [ "{-# LANGUAGE CPP #-}",
      "module A where",
      "f :: Int",
      "#ifdef FOO",
      "f = 1",
      "#else",
      "f = 2",
      "#endif",
      "g :: Int",
      "g = 3"
    ]

cppBody :: Assertion
cppBody =
  summary (diffOne Pair {base = withText cppText, head = (withFlag "-DFOO", cppText)})
    @?= [("body", "val:f")]

cppMacro :: Assertion
cppMacro =
  summary (diffOne Pair {base = withText t, head = (withFlag "-DFOO=2", t)})
    @?= [("body", "val:f")]
  where
    t =
      Text.unlines
        [ "{-# LANGUAGE CPP #-}",
          "module A where",
          "f :: Int",
          "f = FOO",
          "g :: Int",
          "g = 3"
        ]

settingsOnly :: Assertion
settingsOnly =
  diffOne Pair {base = withText t, head = (withFlag "-DBAR", t)}
    @?= Changes [] []
  where
    t = Text.unlines ["{-# LANGUAGE CPP #-}", "module A where", "f :: Int", "f = 1"]

notParsed :: Assertion
notParsed = summary (semanticDiff [broken, fine]) @?= [("body", "val:f")]
  where
    aId = (looseModule "A.hs").id
    b = looseModule "B.hs"
    notParsedSide =
      ModuleSide {path = aPath, settings = defaultParseSettings, content = SideNotParsed}
    parsedSide p t = moduleSide p s t (parseSource s t)
    s = defaultParseSettings
    broken =
      ModulePair
        { module_ = aId,
          sides =
            BothSides
              Pair
                { base = parsedSide aPath "module A where\nf = 1\n",
                  head = notParsedSide
                }
        }
    fine =
      ModulePair
        { module_ = b.id,
          sides =
            BothSides
              Pair
                { base = parsedSide b.path "module B where\nf = 1\n",
                  head = parsedSide b.path "module B where\nf = 2\n"
                }
        }

declsDir :: FilePath
declsDir = "../fixtures/decls/"

fixturesSame :: Assertion
fixturesSame = do
  files <- Dir.listDirectory declsDir
  forM_ [f | f <- files, takeExtension f == ".hs"] $ \f -> do
    text <- Text.Encoding.decodeUtf8Lenient <$> BS.readFile (declsDir <> f)
    r <- parseGuarded defaultParseSettings text
    let side = moduleSide aPath defaultParseSettings text r
    (f, diffA Pair {base = side, head = side}) @?= (f, Changes [] [])

forced :: Assertion
forced = do
  let c = diffOne Pair {base = withText cppText, head = (withFlag "-DFOO", cppText)}
  forceChanges c @?= ()
  assertBool "has an entry" (not (null c.entries))

classCut :: Assertion
classCut = do
  text <- Text.Encoding.decodeUtf8Lenient <$> BS.readFile (declsDir <> "classes.hs")
  r <- parseGuarded defaultParseSettings text
  let side = moduleSide aPath defaultParseSettings text r
      added = semanticDiff [ModulePair (looseModule "A.hs").id (HeadOnly side)]
      refs = [x | Added x <- added.entries]
      spans k =
        [ (renderDeclId x.id, p.span)
        | x <- refs,
          x.kind == k,
          p <- NonEmpty.toList x.extent.parts
        ]
      classes = spans ClassUnit
      methods = spans MethodUnit
  unless (length classes > 1 && length methods > 1) $
    assertFailure "classes.hs has classes and methods"
  forM_ classes $ \(c, s) ->
    forM_ methods $ \(m, t) ->
      assertBool (show (c, s, m, t)) (not (overlaps s t))
  where
    overlaps a b = start a < end b && start b < end a
    start s = (s.startLine, s.startCol)
    end s = (s.endLine, s.endCol)

sharedText :: Text -> Text
sharedText body =
  Text.unlines
    [ "module A where",
      "import qualified B as M",
      "import qualified C as N",
      "data T = T",
      "instance M.ToSchema T",
      "instance N.ToSchema T"
    ]
    <> body

sharedUntouched :: Assertion
sharedUntouched = do
  let c = diffOne Pair {base = withText (sharedText ""), head = withText t}
      t = sharedText "f = 1\n"
  summary c @?= [("added", "val:f")]
  c.notices @?= []

sharedRemoved :: Assertion
sharedRemoved = do
  let c = diffOne Pair {base = withText (sharedText ""), head = withText t}
      t = Text.unlines ["module A where", "data T = T", "instance M.ToSchema T"]
  summary c @?= [("removed", "inst:ToSchema:T")]
  length c.notices @?= 1

-- * Properties

-- | Parse a generated module, or fail with its text.
parsedGen :: Text -> Text -> PropertyT IO ModuleSide
parsedGen file t = case parseSource defaultParseSettings t of
  r@(Parsed _) ->
    pure (moduleSide (looseModule file).path defaultParseSettings t r)
  TextOnly _ -> do
    annotate (Text.unpack t)
    failure

diffGen :: GenModule -> GenModule -> PropertyT IO Changes
diffGen b h = do
  bs <- parsedGen "A.hs" (renderModule b)
  hs <- parsedGen "A.hs" (renderModule h)
  pure (diffA Pair {base = bs, head = hs})

propSame :: Property
propSame = property $ do
  m <- forAll (genModule "A")
  c <- diffGen m m
  c === Changes [] []

propWhitespace :: Property
propWhitespace = property $ do
  m <- forAll (genModule "A")
  m' <- forAll (editGaps m)
  formattingOnly m m' =<< diffGen m m'

propComments :: Property
propComments = property $ do
  m <- forAll (genModule "A")
  m' <- forAll (addComments m)
  formattingOnly m m' =<< diffGen m m'

-- | Every entry is formatting, and each declaration whose main line
-- changed has one.
formattingOnly :: GenModule -> GenModule -> Changes -> PropertyT IO ()
formattingOnly m m' c = do
  annotate (Text.unpack (renderModule m'))
  [x | (x, _) <- summary c, x /= "formatting"] === []
  c.notices === []
  let ids = map snd (summary c)
      pairs = zip m.decls m'.decls
      edited = [a.mainId | (a, b) <- pairs, mainLineChanged a b]
      touched = concat [a.ids | (a, b) <- pairs, a.lines /= b.lines]
  forM_ edited $ \i -> do
    annotate (Text.unpack i)
    assert (i `elem` ids)
  -- Declarations with no edit have no entry.
  [i | i <- ids, i `notElem` touched] === []

propRename :: Property
propRename = property $ do
  m <- forAll (genModule "A")
  m' <- forAll (renameVars m)
  c <- diffGen m m'
  c === Changes [] []

propOrder :: Property
propOrder = property $ do
  n <- forAll (Gen.int (Range.linear 1 5))
  ms <- forAll (mapM (\i -> modulePair i) [1 .. n])
  oneSided <- forAll (Gen.element [1 .. n])
  pairs <- mapM (build oneSided) ms
  shuffled <- forAll (Gen.shuffle [0 .. n - 1])
  let c = semanticDiff pairs
  forceChanges c === ()
  c === semanticDiff (map (pairs !!) shuffled)
  where
    modulePair :: Int -> Gen (Int, GenModule, GenModule)
    modulePair i = do
      let name = "M" <> Text.pack (show i)
      b <- genModule name
      h <- editModule b
      pure (i, b, h)
    build oneSided (i, b, h) = do
      let file = "M" <> Text.pack (show i) <> ".hs"
      bs <- parsedGen file (renderModule b)
      hs <- parsedGen file (renderModule h)
      let sides
            | i /= oneSided = BothSides Pair {base = bs, head = hs}
            | even i = HeadOnly hs
            | otherwise = BaseOnly bs
      pure (ModulePair (looseModule file).id sides)
