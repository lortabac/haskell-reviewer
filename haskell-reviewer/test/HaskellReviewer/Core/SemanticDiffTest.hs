-- | Unit tests and properties for the semantic diff. The fixture cases
-- are in "HaskellReviewer.Core.SemanticDiffGoldenTest".
module HaskellReviewer.Core.SemanticDiffTest (tests) where

import Control.Monad (forM_, unless, when)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrd)
import Data.List (sort)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import HaskellReviewer.Core.Cpp (CppEnv (..), FlagSource (..), macroFlag)
import HaskellReviewer.Core.DeclSimilarity
  ( defaultRenameThreshold,
    renameThreshold,
  )
import HaskellReviewer.Core.Decls (Extent (..), Part (..))
import HaskellReviewer.Core.ModuleModel (ModuleParse (..))
import HaskellReviewer.Core.Modules (ModuleId (..))
import HaskellReviewer.Core.Names (renderDeclId)
import HaskellReviewer.Core.Parser
  ( ParseSettings (..),
    defaultParseSettings,
    parseSource,
  )
import HaskellReviewer.Core.Project
  ( ComponentName (..),
    ModuleName (..),
    PackageName (..),
  )
import HaskellReviewer.Core.RelPath (RelPath, relPathFromSegments)
import HaskellReviewer.Core.SemanticDiff
  ( Area (..),
    AreaChange (..),
    BothFound (..),
    BothOther (..),
    Change (..),
    ChangedEntry (..),
    Changes (..),
    DeclRef (..),
    DocsAlso (..),
    Entry (..),
    EntryChange (..),
    EntryList (..),
    FamFlavour (..),
    Link (..),
    ModuleMove (..),
    ModuleOther (..),
    ModulePair (..),
    ModuleSide (..),
    Notice (..),
    Other (..),
    OtherFound (..),
    PairSides (..),
    SettingsGroup (..),
    SettingsOwner (..),
    SideContent (..),
    SkippedKind (..),
    UnitKind (..),
    forceChanges,
    forceEntryList,
    forceMatched,
    isMoved,
    isRenamed,
    linkMatched,
    matchModules,
    warmUpSemanticDiff,
  )
import HaskellReviewer.Core.SemanticDiff.Components (MergedEntry (..), mergeComponents)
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
    SideText (..),
    addComments,
    diffPairs,
    editGaps,
    editModule,
    genModule,
    looseModule,
    mainLineChanged,
    moduleSide,
    onBoth,
    pairSides,
    renameType,
    renameVars,
    renderModule,
    sideText,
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
      testCase "other settings, same tokens: no entry, a settings line" settingsOnly,
      testCase "a side not parsed: no entries, other modules unaffected" notParsed,
      testCase "every decls fixture against itself: nothing" fixturesSame,
      testCase "forceChanges forces a result" forced,
      testCase "the class unit doesn't overlap its methods" classCut,
      testCase "family instances: type or data flavour" famFlavours,
      testCase "shared keys, both untouched: no notice" sharedUntouched,
      testCase "shared keys, 2 on base, 1 on head: removed and a notice" sharedRemoved,
      testCase "keys without modules pair only one to one, same kind rank" looseOneToOne,
      testCase "over the cap: no renames, a notice" overCap,
      testCase "the threshold reaches the rename pass" thresholdUsed,
      testCase "forceChanges forces moves, renames and notices" forcedMoves,
      testProperty "same module on both sides: nothing" propSame,
      testProperty "whitespace edits: formatting only" propWhitespace,
      testProperty "comment edits: formatting only" propComments,
      testProperty "declarations shuffled with their comments: nothing" propShuffle,
      testProperty "other instance variables: nothing" propRename,
      testProperty "the order of the modules doesn't matter" propOrder,
      testProperty "the stages, forced one by one, give the same" propStages,
      testCase "the warm-up runs" warmUpSemanticDiff,
      testProperty "a value renamed: moved or renamed only" propRenameValue,
      testProperty "a declaration moved: moved or renamed only" propMoveDecl,
      testProperty "a whole module moved: one notice" propMoveModule,
      testProperty "a type renamed: its instances follow" propRenameType,
      testCase "a file in two components: its rename counts once" copiesFollow,
      testCase
        "a file in two components: a qualified type moved and renamed"
        copiesFollowQualified,
      testCase "the same rename in two files: left out" twoFilesRename,
      testCase "copies with another extent: left out" otherExtentRename,
      testCase "uneven copies across modules: one pair, the rest removed" unevenCopies
    ]

-- * Helpers

-- | One module, A.hs, on both sides.
diffA :: Pair SideText -> Changes
diffA p = diffPairs t [ModulePair (looseModule "A.hs").id (onBoth p)]
  where
    t = defaultRenameThreshold

-- | A.hs on both sides, each text with its settings.
diffOne :: Pair (ParseSettings, Text) -> Changes
diffOne = diffA . fmap (\(s, t) -> sideText aPath s t (parseSource s t))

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
      Changed e -> (changeName e.change <> flags e, renderDeclId e.head.id)
    changeName = \case
      Compared (SignatureChanged d) -> "signature" <> also d
      Compared (BodyChanged d) -> "body" <> also d
      Compared DocsChanged -> "docs"
      Compared FormattingOnly -> "formatting"
      MovedOrRenamedOnly -> "moved-or-renamed"
    flags e =
      (if isMoved e then " moved" else "")
        <> (if isRenamed e then " renamed" else "")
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
    @?= Changes [] [] [SettingsOnly SettingsGroup {owner = LooseModules, count = 1}]
  where
    t = Text.unlines ["{-# LANGUAGE CPP #-}", "module A where", "f :: Int", "f = 1"]

notParsed :: Assertion
notParsed =
  summary (diffPairs defaultRenameThreshold [broken, fine]) @?= [("body", "val:f")]
  where
    aId = (looseModule "A.hs").id
    b = looseModule "B.hs"
    notParsedSide =
      SideText
        { text = "module A where\nf = = 1\n",
          side =
            ModuleSide
              { path = aPath,
                settings = defaultParseSettings,
                content = SideNotParsed
              }
        }
    parsedSide p t = sideText p s t (parseSource s t)
    s = defaultParseSettings
    broken =
      ModulePair
        { module_ = aId,
          sides =
            onBoth
              Pair
                { base = parsedSide aPath "module A where\nf = 1\n",
                  head = notParsedSide
                }
        }
    fine =
      ModulePair
        { module_ = b.id,
          sides =
            onBoth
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
    let side = sideText aPath defaultParseSettings text r
    (f, diffA Pair {base = side, head = side}) @?= (f, Changes [] [] [])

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
      added =
        diffPairs
          defaultRenameThreshold
          [ModulePair (looseModule "A.hs").id (HeadOnly side)]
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

famFlavours :: Assertion
famFlavours = do
  -- The associated type instance in the last line is not a unit.
  let text =
        Text.unlines
          [ "{-# LANGUAGE TypeFamilies #-}",
            "module A where",
            "type family F a",
            "data family D a",
            "type instance F Int = Bool",
            "data instance D Int = DI Int",
            "newtype instance D Bool = DB Int",
            "class C a where type T a",
            "instance C Int where type T Int = Bool"
          ]
  r <- parseGuarded defaultParseSettings text
  let side = moduleSide aPath defaultParseSettings text r
      added =
        diffPairs
          defaultRenameThreshold
          [ModulePair (looseModule "A.hs").id (HeadOnly side)]
      famKinds = [x.kind | Added x <- added.entries, isFam x.kind]
      isFam = \case
        FamInstUnit _ -> True
        _ -> False
  famKinds
    @?= [ FamInstUnit TypeFamilyInst,
          FamInstUnit DataFamilyInst,
          FamInstUnit DataFamilyInst
        ]

-- | Two instances with one key: kind applications are dropped.
sharedText :: Text -> Text
sharedText body =
  Text.unlines
    [ "module A where",
      "import Data.Proxy",
      "instance C (Proxy @Bool a)",
      "instance C (Proxy @Int a)"
    ]
    <> body

sharedUntouched :: Assertion
sharedUntouched = do
  let c = diffOne Pair {base = withText (sharedText ""), head = withText t}
      t = sharedText "f = 1\n"
  summary c @?= [("added", "val:f")]
  c.notices @?= []

-- | Keys equal without modules pair only with one on each side, and
-- only within a kind rank (D-407).
looseOneToOne :: Assertion
looseOneToOne = do
  let diff b h = sort (summary (diffOne Pair {base = withText (m b), head = withText (m h)}))
      m ls = Text.unlines ("module A where" : ls)
      imports = ["import qualified P", "import qualified Q", "import qualified R"]
  -- 2 on base, 1 on head.
  diff (imports <> ["instance P.C T", "instance Q.C T"]) (imports <> ["instance R.C T"])
    @?= [("added", "inst:R.C:T"), ("removed", "inst:P.C:T"), ("removed", "inst:Q.C:T")]
  -- 2 and 2, one key without modules.
  diff (imports <> ["instance P.C T", "instance Q.C T"]) (imports <> ["instance R.C T", "instance C T"])
    @?= [ ("added", "inst:C:T"),
          ("added", "inst:R.C:T"),
          ("removed", "inst:P.C:T"),
          ("removed", "inst:Q.C:T")
        ]
  -- A family instance never pairs with a class instance.
  diff (imports <> ["type instance P.C T = Int"]) (imports <> ["instance Q.C T"])
    @?= [("added", "inst:Q.C:T"), ("removed", "inst:P.C:T")]
  -- One on each side: paired, the text changed.
  diff (imports <> ["instance P.C T"]) (imports <> ["instance Q.C T"])
    @?= [("signature", "inst:Q.C:T")]

sharedRemoved :: Assertion
sharedRemoved = do
  let c = diffOne Pair {base = withText (sharedText ""), head = withText t}
      t =
        Text.unlines
          ["module A where", "import Data.Proxy", "instance C (Proxy @Bool a)"]
  summary c @?= [("removed", "inst:C:Proxy a")]
  length c.notices @?= 1

overCap :: Assertion
overCap = do
  let names p n = [p <> Text.pack (show i) | i <- [0 .. n - 1 :: Int]]
      decl x = x <> " = " <> x <> " + 1 :: Int"
      text ns = Text.unlines ("module A where" : map decl ns)
      c =
        diffOne
          Pair
            { base = withText (text (names "f" 1000)),
              head = withText (text (names "g" 1001))
            }
  length [() | Removed _ <- c.entries] @?= 1000
  length [() | Added _ <- c.entries] @?= 1001
  [(k.kind, k.count) | RenamesSkipped k <- c.notices]
    @?= [(ValueUnit, Pair {base = 1000, head = 1001})]

-- | The spike's rename-075 case. It scores 0.59 (23/39): under 0.8, over
-- 0.5.
rename075 :: Pair (ParseSettings, Text)
rename075 =
  Pair
    { base = withText (body "process" "sum" "x" "even"),
      head = withText (body "handle" "product" "y" "odd")
    }
  where
    body n f v p =
      Text.unlines
        [ "module A where",
          n <> " :: [Int] -> Int",
          n
            <> " xs = "
            <> f
            <> " (map (\\"
            <> v
            <> " -> "
            <> v
            <> " * 2 + 1) (filter "
            <> p
            <> " xs)) + length xs"
        ]

thresholdUsed :: Assertion
thresholdUsed = do
  summary (diffOne rename075) @?= [("added", "val:handle"), ("removed", "val:process")]
  let low = fromMaybe (error "0.5") (renameThreshold 0.5)
      c =
        diffPairs
          low
          [ModulePair (looseModule "A.hs").id (onBoth (fmap side rename075))]
      side (s, t) = sideText aPath s t (parseSource s t)
  summary c @?= [("body renamed", "val:handle")]
  assertBool "inferred" (not (null [l | Changed e <- c.entries, Inferred l <- [e.link]]))

forcedMoves :: Assertion
forcedMoves = do
  let helper = "helper x = x * 2 + 1\n"
      a = "module A where\n"
      b = "module B where\n"
      c =
        diffPairs
          defaultRenameThreshold
          [ unitPair "A.hs" (Just (a <> helper)) (Just a),
            unitPair "B.hs" (Just b) (Just (b <> helper)),
            unitPair "M.hs" (Just "module M where\nf = 1\n") Nothing,
            unitPair "N.hs" Nothing (Just "module N where\nf = 1\n")
          ]
  forceChanges c @?= ()
  summary c @?= [("moved-or-renamed moved", "val:helper")]
  [NonEmpty.length m.entries | ModuleMoved m <- c.notices] @?= [1]

-- | A loose module with its text on each side, if it is there.
unitPair :: Text -> Maybe Text -> Maybe Text -> ModulePair
unitPair file b h =
  ModulePair
    { module_ = m.id,
      sides = fromMaybe (error "no side") (pairSides (fmap side b) (fmap side h))
    }
  where
    m = looseModule file
    side t = sideText m.path defaultParseSettings t (parseSource defaultParseSettings t)

-- * Properties

-- | Parse a generated module, or fail with its text.
parsedGen :: Text -> Text -> PropertyT IO SideText
parsedGen file t = case parseSource defaultParseSettings t of
  r@(Parsed _) ->
    pure (sideText (looseModule file).path defaultParseSettings t r)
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
  c === Changes [] [] []

-- | Other changes: blank lines only, so a quiet line, and only with no
-- entry.
propWhitespace :: Property
propWhitespace = property $ do
  m <- forAll (genModule "A")
  m' <- forAll (editGaps m)
  c <- diffGen m m'
  formattingOnly m m' c
  [a | a <- otherAreas c, a /= NoTokenText] === []
  unless (null c.entries) (otherAreas c === [])

-- | Other changes: the comment lines between declarations only.
propComments :: Property
propComments = property $ do
  m <- forAll (genModule "A")
  m' <- forAll (addComments m)
  c <- diffGen m m'
  formattingOnly m m' c
  [a | a <- otherAreas c, a /= OtherText] === []
  length c.others === length (otherAreas c)
  -- A comment line added between declarations: an other line.
  let commentAdded = or [a.after /= b.after | (a, b) <- zip m.decls m'.decls]
  when commentAdded (assert (OtherText `elem` otherAreas c))

-- | Declarations shuffled in their module, each with its own comment
-- after it: nothing.
propShuffle :: Property
propShuffle = property $ do
  m <- forAll (genModule "A")
  let about d = d {after = ("-- about " <> d.mainId) : d.after}
      commented = m {decls = map about m.decls}
  ds <- forAll (Gen.shuffle commented.decls)
  c <- diffGen commented commented {decls = ds}
  c === Changes [] [] []

-- | The areas of the module lines.
otherAreas :: Changes -> [Area]
otherAreas c =
  [ a.area
  | InModule o <- c.others,
    Both b <- [o.found],
    OutsideUnits as <- [b.found],
    a <- NonEmpty.toList as
  ]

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
  c === Changes [] [] []

propOrder :: Property
propOrder = property $ do
  n <- forAll (Gen.int (Range.linear 1 5))
  ms <- forAll (mapM (\i -> modulePair i) [1 .. n])
  oneSided <- forAll (Gen.element [1 .. n])
  pairs <- mapM (build oneSided) ms
  shuffled <- forAll (Gen.shuffle [0 .. n - 1])
  let c = diffPairs defaultRenameThreshold pairs
  forceChanges c === ()
  refsOnce c
  c === diffPairs defaultRenameThreshold (map (pairs !!) shuffled)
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
            | i /= oneSided = onBoth Pair {base = bs, head = hs}
            | even i = HeadOnly hs.side
            | otherwise = BaseOnly bs.side
      pure (ModulePair (looseModule file).id sides)

propStages :: Property
propStages = property $ do
  n <- forAll (Gen.int (Range.linear 1 4))
  pairs <- mapM pairOf [1 .. n]
  let c = diffPairs defaultRenameThreshold pairs
      m = matchModules pairs
  forceMatched m === ()
  let l = linkMatched defaultRenameThreshold m
  forceEntryList l === ()
  (l.entries, l.notices) === (c.entries, c.notices)
  where
    pairOf i = do
      let name = "M" <> Text.pack (show (i :: Int))
          file = name <> ".hs"
      b <- forAll (genModule name)
      h <- forAll (editModule b)
      bs <- parsedGen file (renderModule b)
      hs <- parsedGen file (renderModule h)
      pure (ModulePair (looseModule file).id (onBoth Pair {base = bs, head = hs}))

-- | Each unit is in at most one entry or module move, on each side:
-- the pairing is one to one.
refsOnce :: Changes -> PropertyT IO ()
refsOnce c = do
  let moved = [e | ModuleMoved m <- c.notices, e <- NonEmpty.toList m.entries]
      changed = [e | Changed e <- c.entries] <> moved
      key r = (r.module_, renderDeclId r.id, start (NonEmpty.head r.extent.parts).span)
      start s = (s.startLine, s.startCol)
      bases = [key r | Removed r <- c.entries] <> [key e.base | e <- changed]
      heads = [key r | Added r <- c.entries] <> [key e.head | e <- changed]
  length (nubOrd bases) === length bases
  length (nubOrd heads) === length heads

-- | Parse the modules and diff them: each (file, base, head), a
-- missing side as 'Nothing'.
diffModules :: [(Text, Maybe Text, Maybe Text)] -> PropertyT IO Changes
diffModules ms = diffPairs defaultRenameThreshold <$> mapM one ms
  where
    one (file, b, h) = do
      bs <- mapM (parsedGen file) b
      hs <- mapM (parsedGen file) h
      let sides = fromMaybe (error "no side") (pairSides bs hs)
      pure (ModulePair (looseModule file).id sides)

-- | A value long enough to pair (8 tokens or more), with a generated
-- body.
genValue :: Gen [Text]
genValue = do
  ops <- Gen.list (Range.linear 3 8) (Gen.element ["+", "*", "-"])
  ns <- mapM (const (Gen.int (Range.linear 0 99))) ops
  pure (concat [[o, Text.pack (show k)] | (o, k) <- zip ops ns])

valueText :: Text -> [Text] -> Text
valueText name rest =
  Text.unlines
    [ name <> " :: Int -> Int",
      name <> " x = x " <> Text.unwords rest
    ]

propRenameValue :: Property
propRenameValue = property $ do
  rest <- forAll genValue
  others <- forAll (genModule "A")
  let text n = renderModule others <> valueText n rest
  c <- diffModules [("A.hs", Just (text "oldName"), Just (text "newName"))]
  summary c === [("moved-or-renamed renamed", "val:newName")]

propMoveDecl :: Property
propMoveDecl = property $ do
  rest <- forAll genValue
  name <- forAll (Gen.element ["f", "go", "helper"])
  let v = valueText name rest
  c <-
    diffModules
      [ ("A.hs", Just ("module A where\n" <> v), Just "module A where\n"),
        ("B.hs", Just "module B where\n", Just ("module B where\n" <> v))
      ]
  summary c === [("moved-or-renamed moved", "val:" <> name)]
  [() | Changed e <- c.entries, ByKey <- [e.link]] === [()]

propMoveModule :: Property
propMoveModule = property $ do
  m <- forAll (genModule "Old")
  let new = m {name = "New"}
  c <-
    diffModules
      [ ("Old.hs", Just (renderModule m), Nothing),
        ("New.hs", Nothing, Just (renderModule new))
      ]
  c.entries === []
  [ (mm.base, mm.head, NonEmpty.length mm.entries)
    | ModuleMoved mm <- c.notices
    ]
    === [ ( (looseModule "Old.hs").id,
            (looseModule "New.hs").id,
            length (concatMap (.ids) m.decls)
          )
        ]

-- | A data type renamed, with a deriving clause and a written instance:
-- the type is renamed only, and each instance follows it.
propRenameType :: Property
propRenameType = property $ do
  others <- forAll (genModule "A")
  old <- forAll (Gen.element ["Foo", "Thing", "Widget"])
  new <- forAll (Gen.element ["Bar", "Gadget", "Item"])
  renamed <- forAll (renameAll others)
  let text m n = renderModule m <> typeText n
  c <- diffModules [("A.hs", Just (text others old), Just (text renamed new))]
  refsOnce c
  let renamedIds =
        [ i
        | (a, b) <- zip others.decls renamed.decls,
          a.mainId /= b.mainId,
          i <- b.ids
        ]
      instances = ["inst:" <> k <> ":" <> new | k <- ["Eq", "Show", "Ord"]]
  sort (summary c)
    === sort
      [ ("moved-or-renamed renamed", i)
      | i <- ("type:" <> new) : instances <> renamedIds
      ]
  -- Each instance follows one rename.
  sort
    [ (renderDeclId e.head.id, length rs)
    | Changed e <- c.entries,
      FollowsRenames rs <- [e.link]
    ]
    === sort [(i, 1) | i <- instances <> renamedIds, "inst:" `Text.isPrefixOf` i]
  where
    typeText n =
      Text.unlines
        [ "data " <> n <> " = " <> n <> " Int Int String",
          "  deriving (Eq, Show)",
          "instance Ord " <> n <> " where",
          "  compare _ _ = EQ"
        ]
    -- The generated types are renamed too, sometimes.
    renameAll m = do
      rename <- Gen.bool
      pure (if rename then m {decls = map renameType m.decls} else m)

-- * A file in several components (D-387)

-- | Modules of package p: component, module name, file, base and head
-- text.
copiesDiff :: [(ComponentName, Text, Text, Maybe Text, Maybe Text)] -> Changes
copiesDiff ms = diffPairs defaultRenameThreshold (map one ms)
  where
    one (c, n, file, b, h) =
      ModulePair
        (ComponentModule (PackageName "p") c (ModuleName n))
        (fromMaybe (error "no side") (pairSides (side file <$> b) (side file <$> h)))
    side file t =
      let p = fromMaybe (error "bad path") (relPathFromSegments [file])
       in sideText p defaultParseSettings t (parseSource defaultParseSettings t)

-- | A module with a type and its written instance.
typeModule :: Text -> Text -> Text
typeModule m t =
  Text.unlines
    [ "module " <> m <> " where",
      "",
      "data " <> t <> " = " <> t <> " Int Int Bool",
      "",
      "instance Eq " <> t <> " where",
      "  " <> t <> " a _ _ == " <> t <> " b _ _ = a == b"
    ]

-- | Module A with this type.
fooA :: Text -> Text
fooA = typeModule "A"

-- | The ids of the entries that follow a rename, with their base
-- modules.
following :: Changes -> [(Text, ModuleId)]
following c =
  [ (renderDeclId e.head.id, e.base.module_)
  | Changed e <- c.entries,
    FollowsRenames _ <- [e.link]
  ]

copiesFollow :: Assertion
copiesFollow = do
  let c =
        copiesDiff
          [ (Lib, "A", "A.hs", Just (fooA "Foo"), Just (fooA "Bar")),
            (Test "t", "A", "A.hs", Just (fooA "Foo"), Just (fooA "Bar"))
          ]
  map fst (following c) @?= ["inst:Eq:Bar", "inst:Eq:Bar"]

-- | B, in two components, names P.Qux, now Q.Quux: both copies follow
-- (D-407).
copiesFollowQualified :: Assertion
copiesFollowQualified = do
  let user q t =
        Text.unlines
          ["module B where", "", "import qualified " <> q, "", "instance Eq " <> q <> "." <> t]
      plain m t = Text.unlines ["module " <> m <> " where", "", "data " <> t <> " = " <> t <> " Int Int Bool"]
      c =
        copiesDiff
          [ (Lib, "P", "P.hs", Just (plain "P" "Qux"), Nothing),
            (Lib, "Q", "Q.hs", Nothing, Just (plain "Q" "Quux")),
            (Lib, "B", "B.hs", Just (user "P" "Qux"), Just (user "Q" "Quux")),
            (Test "t", "B", "B.hs", Just (user "P" "Qux"), Just (user "Q" "Quux"))
          ]
  map fst (following c) @?= ["inst:Eq:Q.Quux", "inst:Eq:Q.Quux"]

twoFilesRename :: Assertion
twoFilesRename = do
  let c =
        copiesDiff
          [ (Lib, "X", "X.hs", Just (typeModule "X" "Foo"), Just (typeModule "X" "Bar")),
            (Lib, "Y", "Y.hs", Just (typeModule "Y" "Foo"), Just (typeModule "Y" "Bar"))
          ]
  following c @?= []
  sort [i | ("removed", i) <- summary c] @?= ["inst:Eq:Foo", "inst:Eq:Foo"]

otherExtentRename :: Assertion
otherExtentRename = do
  let shifted t = "\n" <> fooA t
      c =
        copiesDiff
          [ (Lib, "A", "A.hs", Just (fooA "Foo"), Just (fooA "Bar")),
            (Test "t", "A", "A.hs", Just (shifted "Foo"), Just (shifted "Bar"))
          ]
  following c @?= []

unevenCopies :: Assertion
unevenCopies = do
  let libP = ComponentModule (PackageName "p") Lib (ModuleName "P")
      testP = ComponentModule (PackageName "p") (Test "t") (ModuleName "P")
      libQ = ComponentModule (PackageName "p") Lib (ModuleName "Q")
      c =
        copiesDiff
          [ (Lib, "P", "P.hs", Just (typeModule "P" "Qux"), Nothing),
            (Test "t", "P", "P.hs", Just (typeModule "P" "Qux"), Nothing),
            (Lib, "Q", "Q.hs", Nothing, Just (typeModule "Q" "Quux"))
          ]
      removed = [(renderDeclId r.id, r.module_) | Removed r <- c.entries]
  following c @?= [("inst:Eq:Quux", libP)]
  sort removed @?= [("inst:Eq:Qux", testP), ("type:Qux", testP)]
  -- test:t:P is gone on head: the removed copies stay.
  let merged k = mergeComponents k c.entries
      known = Pair {base = Set.fromList [libP, testP], head = Set.fromList [libQ]}
  [(renderDeclId r.id, r.module_) | m <- merged known, Removed r <- [m.entry]]
    @?= removed
