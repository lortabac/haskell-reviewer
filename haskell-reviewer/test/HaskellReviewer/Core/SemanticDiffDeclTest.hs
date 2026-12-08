-- | Tests for the per-declaration diff and the head marks. The fixture
-- cases are in "HaskellReviewer.Core.SemanticDiffGoldenTest"
-- (decl-diffs.txt).
module HaskellReviewer.Core.SemanticDiffDeclTest (tests) where

import Data.Foldable (toList)
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector.Unboxed qualified as VU
import HaskellReviewer.Core.Code (CodeClass (..), CodeToken (..))
import HaskellReviewer.Core.DeclSimilarity (defaultRenameThreshold)
import HaskellReviewer.Core.Decls (Extent, Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.LineDiff
  ( LineDiff (..),
    Op (..),
    Run (..),
    Whitespace (..),
    lineDiff,
  )
import HaskellReviewer.Core.LineDiff.Myers (MyersResult (..), myersCore)
import HaskellReviewer.Core.ModuleModel (ModuleParse (..), ParsedModule (..))
import HaskellReviewer.Core.Parser (defaultParseSettings, parseSource)
import HaskellReviewer.Core.RelPath (relPathText)
import HaskellReviewer.Core.SemanticDiff
  ( ChangedEntry (..),
    Changes (..),
    DeclRef (..),
    Entry (..),
    ModulePair (..),
  )
import HaskellReviewer.Core.SemanticDiff.DeclDiff
  ( CodeLineAt (..),
    ColRange (..),
    DeclDiff (..),
    DeclLine (..),
    ElidedLines (..),
    LineMarks,
    declDiff,
    declLines,
    lineMarks,
    maxDeclTokens,
    maxLineTokens,
    pairedLines,
  )
import HaskellReviewer.Core.SemanticDiff.HeadMarks
  ( HeadCode (..),
    HeadSource (..),
    TokenKey (..),
    TokenMark (..),
    headCode,
    headMarks,
    tokenClasses,
    tokenMarks,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.SourceText (sourceLines)
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens (TokenClass (..))
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import LineDiffSupport (lcsLength)
import SemanticDiffSupport
  ( Loose (..),
    SideText,
    diffPairs,
    looseModule,
    pairSides,
    sideText,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "Semantic diff: declaration diff and head marks"
    [ testCase "moved to another file, body edited" movedEdited,
      testCase "elided lines are counted" elisionCounts,
      testCase "touching parts: no elision" touching,
      testCase "two parts on one line: one line" oneLine,
      testCase "a class's cut extent" classContext,
      testCase "final newline at the end of the file: equal (known limit)" finalNewline,
      testCase "added: all Insert" addedAllInsert,
      testCase "Int -> Int to Int -> Bool: the last Int marked" marksExact,
      testCase "a tab is one column" marksTab,
      testCase "a token over two lines: one span" marksMultiLine,
      testCase "same text, other kind: marked" otherKind,
      testCase "head code: a space per gap, marks by index" codeMarked,
      testCase "head code: no signature, no code" codeNoSignature,
      testCase "myersCore on empty vectors" myersEmpty,
      testCase "line marks: pairs in each changed block" linePairs,
      testCase "line marks: the changed token" lineMarksOne,
      testCase "line marks: changed tokens in a row, one range" lineMarksRow,
      testCase "line marks: a comment edit, a block comment over lines" lineMarksComment,
      testCase "line marks: no tokens (CPP, blank), no marks" lineMarksNoTokens,
      testCase "line marks: mostly changed on both lines, none" lineMarksMostly,
      testCase "line marks: a blank line paired with code, none" lineMarksBlank,
      testCase "line marks: code point columns (tab, astral, gap)" lineMarksColumns,
      testCase "line marks: too many tokens, none" lineMarksCaps,
      testProperty "run counts add up on each side" propRunCounts,
      testProperty "the same extent: one Equal run" propSameExtent,
      testProperty "tokens not marked are the same, in order" propUnmarked,
      testProperty "marks are minimal" propMinimal,
      testProperty "distinct keys never share a class" propClasses
    ]

-- * Declaration diff

-- | A module's text on each side it is on.
data ModuleTexts = ModuleTexts
  { path :: Text,
    base :: Maybe Text,
    head :: Maybe Text
  }

-- | The changed entries of some modules.
changedOf :: [ModuleTexts] -> [ChangedEntry]
changedOf ms = [c | Changed c <- changes.entries]
  where
    changes = diffPairs defaultRenameThreshold (map pairOf ms)
    pairOf m =
      ModulePair
        { module_ = (looseModule m.path).id,
          sides = fromMaybe (error "no side") (pairSides (side m m.base) (side m m.head))
        }
    side :: ModuleTexts -> Maybe Text -> Maybe SideText
    side m = fmap $ \t ->
      let s = defaultParseSettings
       in sideText (looseModule m.path).path s t (parseSource s t)

-- | The one changed entry, or fail.
oneChanged :: [ModuleTexts] -> IO ChangedEntry
oneChanged ms = case changedOf ms of
  [c] -> pure c
  cs -> assertFailure ("not one changed entry: " <> show (length cs))

-- | The text of a module side by path.
textAt :: [ModuleTexts] -> (ModuleTexts -> Maybe Text) -> Text -> Text
textAt ms which p = case [t | m <- ms, m.path == p, Just t <- [which m]] of
  t : _ -> t
  [] -> error ("no text for " <> show p)

-- | A module with @helper@, a comment between its two parts.
moduleText :: Text -> Text -> Text
moduleText name body =
  Text.unlines
    [ "module " <> name <> " where",
      "helper :: Int -> Int",
      "-- note",
      "helper x = " <> body
    ]

code :: Word -> Text -> DeclLine
code l t = CodeLine CodeLineAt {line = Line (fromIntegral l), text = t}

elided :: Int -> DeclLine
elided = Elided . ElidedLines

movedEdited :: Assertion
movedEdited = do
  let ms =
        [ ModuleTexts
            { path = "A.hs",
              base = Just (moduleText "A" "x * 2"),
              head = Just "module A where\n"
            },
          ModuleTexts
            { path = "B.hs",
              base = Just "module B where\n",
              head = Just (moduleText "B" "x * 3")
            }
        ]
  c <- oneChanged ms
  (relPathText c.base.path, relPathText c.head.path) @?= ("A.hs", "B.hs")
  let ls =
        Pair
          { head = declLines (textAt ms (.head) "B.hs") c.head.extent,
            base = declLines (textAt ms (.base) "A.hs") c.base.extent
          }
      d = declDiff KeepWhitespace ls
  ls.base @?= [code 2 "helper :: Int -> Int", elided 1, code 4 "helper x = x * 2"]
  ls.head @?= [code 2 "helper :: Int -> Int", elided 1, code 4 "helper x = x * 3"]
  d.runs @?= [Run Equal 2, Run Delete 1, Run Insert 1]

-- | Lines "l1" to "l12".
twelve :: Text
twelve = Text.unlines ["l" <> Text.pack (show i) | i <- [1 :: Int .. 12]]

-- | An extent of body parts.
extentOf :: [Span] -> Extent
extentOf ss = case [Part {span = s, role = BodyPart} | s <- ss] of
  p : ps -> mkExtent (p :| ps)
  [] -> error "no part"

-- | A span from start line and column to end line and column.
at :: Word -> Word -> Word -> Word -> Span
at l1 c1 l2 c2 =
  Span (line l1) (col c1) (line l2) (col c2)
  where
    line = Line . fromIntegral
    col = Col . fromIntegral

elisionCounts :: Assertion
elisionCounts =
  let parts = [at 1 1 1 3, at 2 1 3 3, at 6 1 6 2, at 6 2 6 3, at 9 1 10 1]
   in declLines twelve (extentOf parts)
        @?= [ code 1 "l1",
              code 2 "l2",
              code 3 "l3",
              elided 2,
              code 6 "l6",
              elided 2,
              code 9 "l9"
            ]

touching :: Assertion
touching =
  declLines twelve (extentOf [at 4 1 4 3, at 5 1 5 3])
    @?= [code 4 "l4", code 5 "l5"]

oneLine :: Assertion
oneLine = do
  let t = "module A where\nx :: Int; x = 1\n"
  declLines t (extentOf [at 2 1 2 9, at 2 11 2 16]) @?= [code 2 "x :: Int; x = 1"]

classContext :: Assertion
classContext = do
  let ms =
        [ ModuleTexts
            { path = "A.hs",
              base = Just "module A where\nclass C a where\n  c :: a -> Int\n",
              head = Just "module A where\nclass Eq a => C a where\n  c :: a -> Int\n"
            }
        ]
  c <- oneChanged ms
  let ls =
        Pair
          { head = declLines (textAt ms (.head) "A.hs") c.head.extent,
            base = declLines (textAt ms (.base) "A.hs") c.base.extent
          }
  ls.base @?= [code 2 "class C a where"]
  ls.head @?= [code 2 "class Eq a => C a where"]
  (declDiff KeepWhitespace ls).runs @?= [Run Delete 1, Run Insert 1]

-- | The file diff sees the final newline; here every line gets one.
-- See Note [Declaration diff].
finalNewline :: Assertion
finalNewline = do
  let texts = Pair {head = "module A where\nf = 1", base = "module A where\nf = 1\n"}
      e = extentOf [at 2 1 2 6]
  (lineDiff KeepWhitespace texts).runs @?= [Run Equal 1, Run Delete 1, Run Insert 1]
  (declDiff KeepWhitespace (fmap (`declLines` e) texts)).runs @?= [Run Equal 1]

addedAllInsert :: Assertion
addedAllInsert = do
  let ls = declLines twelve (extentOf [at 1 1 2 3, at 5 1 5 3])
  (declDiff KeepWhitespace Pair {head = ls, base = []}).runs @?= [Run Insert 4]
  (declDiff IgnoreWhitespace Pair {head = [], base = ls}).runs @?= [Run Delete 4]

-- * Head marks

-- | The head marks of @f@, from two texts of A.hs.
marksOf :: Text -> Text -> IO (Pair [Span])
marksOf b h = do
  let ms = [ModuleTexts {path = "A.hs", base = Just b, head = Just h}]
  c <- oneChanged ms
  let src t ref = case parseSource defaultParseSettings t of
        Parsed pm ->
          HeadSource {lines = sourceLines t, tokens = pm.tokens, extent = ref.extent}
        TextOnly _ -> error "not parsed"
  pure (headMarks Pair {head = src h c.head, base = src b c.base})

-- | The head code of @f@ on each side, with its marks.
codeOf :: Text -> Text -> IO (Pair HeadCode)
codeOf b h = do
  let ms = [ModuleTexts {path = "A.hs", base = Just b, head = Just h}]
  c <- oneChanged ms
  let src t ref = case parseSource defaultParseSettings t of
        Parsed pm ->
          HeadSource {lines = sourceLines t, tokens = pm.tokens, extent = ref.extent}
        TextOnly _ -> error "not parsed"
      srcs = Pair {head = src h c.head, base = src b c.base}
      marks = headMarks srcs
  pure Pair {head = headCode srcs.head marks.head, base = headCode srcs.base marks.base}

codeMarked :: Assertion
codeMarked = do
  p <-
    codeOf
      "module A where\nf :: Int -> Int\nf _ = 1\n"
      "module A where\n-- | Docs.\nf ::  Int {- x -} -> Bool\nf _ = 1\n"
  map (.text) p.head.code @?= ["f", " ", "::", " ", "Int", " ", "->", " ", "Bool"]
  p.head.marks @?= [8]
  p.base.marks @?= [8]
  map (.kind) (take 2 p.head.code) @?= [Tok VarId, Space]

codeNoSignature :: Assertion
codeNoSignature = do
  let base = "module A where\nf = 1\n"
      after = "module A where\nf = 2\n"
      ms = [ModuleTexts {path = "A.hs", base = Just base, head = Just after}]
  c <- oneChanged ms
  case parseSource defaultParseSettings base of
    Parsed pm -> do
      let e = c.base.extent
          src = HeadSource {lines = sourceLines base, tokens = pm.tokens, extent = e}
      headCode src [] @?= HeadCode {code = [], marks = []}
    TextOnly _ -> assertFailure "not parsed"

marksExact :: Assertion
marksExact = do
  m <-
    marksOf
      "module A where\nf :: Int -> Int\nf _ = 1\n"
      "module A where\nf :: Int -> Bool\nf _ = 1\n"
  m @?= Pair {head = [at 2 13 2 17], base = [at 2 13 2 16]}

marksTab :: Assertion
marksTab = do
  m <-
    marksOf
      "module A where\nf ::\tInt ->\tInt\nf _ = 1\n"
      "module A where\nf ::\tInt ->\tBool\nf _ = 1\n"
  m @?= Pair {head = [at 2 13 2 17], base = [at 2 13 2 16]}

marksMultiLine :: Assertion
marksMultiLine = do
  m <-
    marksOf
      "module A where\nf :: P \"ab\\\n  \\cd\" -> Int\nf _ = 1\n"
      "module A where\nf :: P \"ab\\\n  \\ce\" -> Int\nf _ = 1\n"
  m @?= Pair {head = [at 2 8 3 7], base = [at 2 8 3 7]}

otherKind :: Assertion
otherKind = do
  let k kind t = TokenKey {kind = kind, text = t}
  tokenMarks Pair {head = [k VarId "a", k VarId "x"], base = [k VarId "a", k ConId "x"]}
    @?= Pair {head = [SameToken, ChangedToken], base = [SameToken, ChangedToken]}

myersEmpty :: Assertion
myersEmpty = do
  let r = myersCore VU.empty VU.empty
  (r.changed1, r.changed2) @?= (VU.empty, VU.empty)
  let r' = myersCore VU.empty (VU.fromList [1, 2])
  (r'.changed1, r'.changed2) @?= (VU.empty, VU.fromList [True, True])
  let r'' = myersCore (VU.fromList [3]) VU.empty
  (r''.changed1, r''.changed2) @?= (VU.fromList [True], VU.empty)

-- * Line marks

-- | The line marks of two whole files, as ranges by line number.
lineMarksOf :: Text -> Text -> Pair [(Word, [(Word, Word)])]
lineMarksOf b h = Pair {base = shown ls.base m.base, head = shown ls.head m.head}
  where
    texts = Pair {base = b, head = h}
    ls = fmap (\t -> [code n l | (n, l) <- zip [1 ..] (Text.lines t)]) texts
    d = declDiff KeepWhitespace ls
    m = lineMarks (fmap tokensOf texts) d.lines d.runs
    tokensOf t = case parseSource defaultParseSettings t of
      Parsed pm -> pm.tokens
      TextOnly _ -> error "not parsed"
    shown :: [DeclLine] -> LineMarks -> [(Word, [(Word, Word)])]
    shown sideLines lm =
      [ (fromIntegral n, [(w a, w z) | ColRange (Col a) (Col z) <- toList rs])
      | (i, rs) <- IntMap.toList lm,
        CodeLine c : _ <- [drop i sideLines],
        let Line n = c.line
      ]
    w = fromIntegral

linePairs :: Assertion
linePairs = do
  pairs [Run Equal 1, Run Delete 2, Run Insert 1, Run Equal 1, Run Insert 1]
    @?= [(1, 1)]
  pairs [Run Insert 2, Run Delete 3] @?= [(0, 0), (1, 1)]
  pairs [Run Delete 1, Run Equal 2, Run Delete 1, Run Insert 1] @?= [(3, 2)]
  where
    pairs = map (\p -> (p.base, p.head)) . pairedLines

lineMarksOne :: Assertion
lineMarksOne = do
  let m =
        lineMarksOf
          "module A where\nf :: Int -> Int\nf x = x\n"
          "module A where\nf :: Int -> Bool\nf x = x\n"
  m @?= Pair {base = [(2, [(13, 16)])], head = [(2, [(13, 17)])]}

lineMarksRow :: Assertion
lineMarksRow = do
  let m =
        lineMarksOf
          "module A where\nf = g a b c d e\n"
          "module A where\nf = g x  y c d e\n"
  -- x and y in a row: one range, the spaces between too.
  m @?= Pair {base = [(2, [(7, 10)])], head = [(2, [(7, 11)])]}

lineMarksComment :: Assertion
lineMarksComment = do
  let m =
        lineMarksOf
          "module A where\ng = 1 -- one two\nf = 1 {- a\nb c -} + 2\n"
          "module A where\ng = 1 -- one three\nf = 1 {- a\nb d -} + 2\n"
  -- A comment is one token: all of it differs. The block comment's
  -- pieces: line 3 the same, line 4 its piece.
  m
    @?= Pair
      { base = [(2, [(7, 17)]), (4, [(1, 7)])],
        head = [(2, [(7, 19)]), (4, [(1, 7)])]
      }

lineMarksNoTokens :: Assertion
lineMarksNoTokens = do
  let m =
        lineMarksOf
          "{-# LANGUAGE CPP #-}\nmodule A where\n#if 0\nf = 1\n#endif\n  \n"
          "{-# LANGUAGE CPP #-}\nmodule A where\n#if 0\nf = 2\n#endif\n\n"
  m @?= Pair {base = [], head = []}

lineMarksMostly :: Assertion
lineMarksMostly = do
  let m =
        lineMarksOf
          "module A where\nx = g a b\ny = 1\n"
          "module A where\nz = h c d\ny = 1\n"
  m @?= Pair {base = [], head = []}
  -- One side mostly changed, the other not: marks.
  let m' =
        lineMarksOf
          "module A where\nf = x\n"
          "module A where\nf = x + y + z\n"
  m' @?= Pair {base = [], head = [(2, [(7, 14)])]}

lineMarksBlank :: Assertion
lineMarksBlank = do
  let m = lineMarksOf "module A where\nf = 1\n\n" "module A where\nf = 1\ng = 2\n"
  m @?= Pair {base = [], head = []}

lineMarksColumns :: Assertion
lineMarksColumns = do
  -- A tab is one column.
  let tab = lineMarksOf "module A where\nf =\tx + 1\n" "module A where\nf =\tx + 2\n"
  tab @?= Pair {base = [(2, [(9, 10)])], head = [(2, [(9, 10)])]}
  -- A non-BMP character is one column.
  let astral =
        lineMarksOf
          "module A where\nf = \"\x1F600\" ++ x\n"
          "module A where\nf = \"\x1F600\" ++ y\n"
  astral @?= Pair {base = [(2, [(12, 13)])], head = [(2, [(12, 13)])]}
  -- A string with a gap: its piece on the second line starts at 1.
  let gap =
        lineMarksOf
          "module A where\nf = \"ab\\\n  \\cd\" ++ x\n"
          "module A where\nf = \"ab\\\n  \\ce\" ++ x\n"
  gap @?= Pair {base = [(3, [(1, 7)])], head = [(3, [(1, 7)])]}

lineMarksCaps :: Assertion
lineMarksCaps = do
  let long k = Text.unwords (replicate k "a") <> " b"
      file k = "module A where\nf = " <> long k <> "\n"
      fileC k = "module A where\nf = " <> long k <> " c\n"
  -- Under the line cap: marks; over it: none.
  (lineMarksOf (file 10) (fileC 10)).head @?= [(2, [(27, 28)])]
  (lineMarksOf (file maxLineTokens) (fileC maxLineTokens)).head @?= []
  -- Over the declaration cap: none at all.
  let n = maxDeclTokens `div` 100
      decl c = "f = " <> long 100 <> c <> "\n"
      decls k c = "module A where\n" <> Text.replicate k (decl c)
      many = decls n
  (lineMarksOf (many "") (many " c")) @?= Pair {base = [], head = []}
  -- Below it, the same lines are marked.
  let few = decls 3
  length (lineMarksOf (few "") (few " c")).head @?= 3

-- * Properties

genDeclLines :: Gen [DeclLine]
genDeclLines =
  Gen.list (Range.linear 0 20) $
    Gen.frequency
      [ (5, code 1 <$> Gen.element ["a", "b", " a", "", "\0", "c  "]),
        (1, elided <$> Gen.int (Range.linear 1 5))
      ]

propRunCounts :: Property
propRunCounts = property $ do
  b <- forAll genDeclLines
  h <- forAll genDeclLines
  ws <- forAll (Gen.element [KeepWhitespace, IgnoreWhitespace])
  let d = declDiff ws Pair {head = h, base = b}
      count ops = sum [r.count | r <- d.runs, r.op `elem` ops]
  count [Equal, Delete] === length b
  count [Equal, Insert] === length h

propSameExtent :: Property
propSameExtent = property $ do
  starts <- forAll (Gen.list (Range.linear 1 6) (Gen.word (Range.linear 1 12)))
  let count = length starts
  lens <- forAll (Gen.list (Range.singleton count) (Gen.word (Range.linear 0 3)))
  -- Head has some lines on top: same extent, other line numbers.
  shift <- forAll (Gen.word (Range.linear 0 5))
  let spans d = [at (s + d) 1 (min 12 (s + k) + d) 2 | (s, k) <- zip starts lens]
      top = Text.replicate (fromIntegral shift) "x\n"
      b = declLines twelve (extentOf (spans 0))
      h = declLines (top <> twelve) (extentOf (spans shift))
  ws <- forAll (Gen.element [KeepWhitespace, IgnoreWhitespace])
  (declDiff ws Pair {head = h, base = b}).runs === [Run Equal (length b)]

genKeys :: Gen [TokenKey]
genKeys =
  Gen.list (Range.linear 0 30) $
    TokenKey
      <$> Gen.element [VarId, ConId, Special]
      <*> Gen.element ["a", "b", "Int", "->"]

propUnmarked :: Property
propUnmarked = property $ do
  b <- forAll genKeys
  h <- forAll genKeys
  let m = tokenMarks Pair {head = h, base = b}
      same ks ms = [k | (k, SameToken) <- zip ks ms]
  same b m.base === same h m.head

propMinimal :: Property
propMinimal = property $ do
  b <- forAll genKeys
  h <- forAll genKeys
  let m = tokenMarks Pair {head = h, base = b}
  length (filter (== SameToken) m.base) === lcsLength b h

propClasses :: Property
propClasses = property $ do
  b <- forAll genKeys
  h <- forAll genKeys
  let cs = tokenClasses Pair {head = h, base = b}
      all_ = zip (b <> h) (VU.toList cs.base <> VU.toList cs.head)
  [(k1 == k2, c1 == c2) | (k1, c1) <- all_, (k2, c2) <- all_]
    === [(k1 == k2, k1 == k2) | (k1, _) <- all_, (k2, _) <- all_]
