-- | Tests for the declaration similarity and the rename pairing, and
-- for the own name as a placeholder in text.
module HaskellReviewer.Core.DeclSimilarityTest (tests, linearTests) where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.IntSet qualified as IntSet
import Data.List (nub, sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Ratio ((%))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Clock (getMonotonicTime)
import HaskellReviewer.Core.DeclSimilarity
  ( Candidate (..),
    KindPairing (..),
    Match (..),
    RenameThreshold,
    Score,
    SimToken (..),
    TieKey (..),
    defaultRenameThreshold,
    fullScore,
    meets,
    minTokens,
    pairCandidates,
    renameThreshold,
    scoreValue,
    similarity,
    thresholdValue,
  )
import HaskellReviewer.Core.SemanticDiff.Units (replaceOwnName)
import Hedgehog (Gen, Property, PropertyT, annotateShow, assert, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)
import TestSupport (afterLinearTimeGate)

tests :: TestTree
tests =
  testGroup
    "Declaration similarity"
    [ testCase "4/5 meets 0.8" fourFifths,
      testCase "threshold values" thresholds,
      testCase "over the cap: OverCap" overCap,
      testCase "the own name in text" ownNameText,
      testProperty "score in [0, 1], symmetric, 1 for equal streams" propScore,
      testProperty "score is the multiset Jaccard of the bigrams" propModel,
      testProperty "pairing is one to one, every pair meets the threshold" propOneToOne,
      testProperty "pairing is a naive greedy over all pairs" propPairingModel,
      testProperty "shuffled input: same pairs" propShuffle,
      testProperty "a higher threshold gives a subset of the pairs" propSubset,
      testProperty "short streams pair only when equal" propShort
    ]

-- * Unit tests

fourFifths :: Assertion
fourFifths = do
  -- A score of exactly 4/5: the same as the default threshold.
  let xs = map (Word . Text.pack . show) [1 .. 10 :: Int]
      ys = take 9 xs <> [Word "x"]
      s = similarity xs ys
  scoreValue s @?= 8 % 10
  meets defaultRenameThreshold s @?= True
  scoreValue (similarity xs (take 9 xs <> [Word "x", Word "y"])) < 8 % 10 @?= True

thresholds :: Assertion
thresholds = do
  map (fmap thresholdValue . renameThreshold) [0, -1, 1.0001, 0 / 0, 1 / 0]
    @?= replicate 5 Nothing
  map (fmap thresholdValue . renameThreshold) [1, 0.5, 1.0e-9]
    @?= map Just [1, 0.5, 1.0e-9]
  thresholdValue defaultRenameThreshold @?= 0.8

overCap :: Assertion
overCap = do
  -- Short and all different: only the same numbers pair.
  let cand i =
        let n = Text.pack (show i)
         in Candidate {item = i, tie = TieKey "M" n, tokens = [Word n]}
      cands n = map cand [1 .. n :: Int]
  case pairCandidates defaultRenameThreshold (cands 1001) (cands 1000) of
    OverCap -> pure ()
    Matches _ -> fail "expected OverCap"
  case pairCandidates defaultRenameThreshold (cands 1000) (cands 1000) of
    OverCap -> fail "1000 × 1000 is not over"
    Matches ms -> sort [(m.base, m.head) | m <- ms] @?= [(i, i) | i <- [1 .. 1000]]

ownNameText :: Assertion
ownNameText =
  forM_ cases $ \(n, t, expected) ->
    (n, t, replaceOwnName n t) @?= (n, t, expected)
  where
    s = "\0self"
    cases :: [(Text, Text, Text)]
    cases =
      [ ("go", "go", s),
        ("go", "goal", "goal"),
        ("go", "'go' and go.", "'" <> s <> "' and " <> s <> "."),
        ("go", "`go`", "`" <> s <> "`"),
        ("go", "go'", "go'"),
        ("go", "M.go", "M.go"),
        ("go", "Data.Map.go", "Data.Map.go"),
        ("go", "end.go", "end." <> s),
        ("go", "go's", s <> "'s"),
        ("go", "a go's, go'sx", "a " <> s <> "'s, go'sx"),
        ("Foo", "Foo.lookup and Foo.Map", "Foo.lookup and Foo.Map"),
        ("Foo", "a Foo. A Foo.", "a " <> s <> ". A " <> s <> "."),
        ("<+>", "a <+>\x2218 b", "a <+>\x2218 b"),
        ("<+>", "a <+>, b", "a " <> s <> ", b"),
        ("go", "ago go_ gogo", "ago go_ gogo"),
        ("go", "\"go: bad\"", "\"" <> s <> ": bad\""),
        ("<+>", "a <+> b", "a " <> s <> " b"),
        ("<+>", "a <+>> b", "a <+>> b"),
        ("<+>", "'<+>'", "'" <> s <> "'"),
        ("process", "see 'process', process's", "see '" <> s <> "', " <> s <> "'s")
      ]

-- | 'replaceOwnName' is one walk: about 2 MB with a match every few
-- characters takes about 0.3 s (it was quadratic: over 6 s). Wall
-- time, with a generous bound: CPU time counts the other tests' threads.
linearTests :: TestTree
linearTests =
  afterLinearTimeGate $
    testGroup
      "Linear time: own name"
      [ testCase "2 MB, many matches" $ do
          t <- evaluate (Text.replicate 250_000 "x.y x'x ")
          _ <- evaluate (Text.length t)
          start <- getMonotonicTime
          r <- evaluate (replaceOwnName "x" t)
          _ <- evaluate (Text.length r)
          end <- getMonotonicTime
          let seconds = end - start
          assertBool ("took " <> show seconds <> " s") (seconds < 2)
      ]

-- * Properties

genToken :: Gen SimToken
genToken =
  Gen.frequency
    [(1, pure OwnName), (6, Word <$> Gen.element ["a", "b", "c", "+", "("])]

genStream :: Gen [SimToken]
genStream = Gen.list (Range.linear 0 20) genToken

-- | A copy with some tokens changed.
mutate :: [SimToken] -> Gen [SimToken]
mutate = mapM (\t -> Gen.frequency [(5, pure t), (1, genToken)])

genThreshold :: Gen RenameThreshold
genThreshold = do
  d <- Gen.element [0.1, 0.5, 0.6, 0.75, 0.8, 0.9, 1]
  pure (fromMaybe defaultRenameThreshold (renameThreshold d))

propScore :: Property
propScore = property $ do
  xs <- forAll genStream
  ys <- forAll (Gen.choice [genStream, mutate xs])
  let s = scoreValue (similarity xs ys)
  assert (s >= 0 && s <= 1)
  similarity xs ys === similarity ys xs
  similarity xs xs === fullScore

-- | A naive model: count bigrams in a map.
propModel :: Property
propModel = property $ do
  xs <- forAll genStream
  ys <- forAll (Gen.choice [genStream, mutate xs])
  let bag ts = Map.fromListWith (+) [(p, 1 :: Integer) | p <- zip ts (drop 1 ts)]
      bx = bag xs
      by = bag ys
      mins = sum (Map.intersectionWith min bx by)
      maxs = sum (Map.unionWith max bx by)
      expected
        | xs == ys = 1
        | maxs == 0 = 0
        | otherwise = mins % maxs
  scoreValue (similarity xs ys) === expected

-- | Removed and added candidates: the added ones partly copies of
-- removed ones, so some pair. Tie keys are distinct.
genCandidates :: Gen ([Candidate Int], [Candidate Int])
genCandidates = do
  bs <- Gen.list (Range.linear 0 8) genStream
  copies <- mapM mutate bs
  fresh <- Gen.list (Range.linear 0 4) genStream
  hs <- Gen.subsequence (copies <> fresh)
  let cand side i ts =
        Candidate {item = i, tie = TieKey side (Text.pack (show i)), tokens = ts}
  pure (zipWith (cand "B") [0 ..] bs, zipWith (cand "H") [100 ..] hs)

pairsOf ::
  RenameThreshold -> [Candidate Int] -> [Candidate Int] -> PropertyT IO [(Int, Int)]
pairsOf t bs hs = case pairCandidates t bs hs of
  Matches ms -> pure (sort [(m.base, m.head) | m <- ms])
  OverCap -> fail "OverCap"

propOneToOne :: Property
propOneToOne = property $ do
  (bs, hs) <- forAll genCandidates
  t <- forAll genThreshold
  case pairCandidates t bs hs of
    OverCap -> fail "OverCap"
    Matches ms -> do
      let bIds = [m.base | m <- ms]
          hIds = [m.head | m <- ms]
      nub bIds === bIds
      nub hIds === hIds
      forM_ ms $ \m -> do
        annotateShow (m.base, m.head)
        assert (meets t m.score)

-- | A naive model: score every pair with 'similarity', keep the ones
-- the short rule and the threshold allow, sort, take greedily.
propPairingModel :: Property
propPairingModel = property $ do
  (bs, hs) <- forAll genCandidates
  t <- forAll genThreshold
  let allowed b h
        | length b.tokens < minTokens || length h.tokens < minTokens =
            b.tokens == h.tokens
        | otherwise = meets t (similarity b.tokens h.tokens)
      pairs =
        sortOn
          (\p -> (Down p.score, p.b.tie, p.h.tie, p.i, p.j))
          [ ModelPair {i = i, j = j, b = b, h = h, score = similarity b.tokens h.tokens}
          | (i, b) <- zip [0 :: Int ..] bs,
            (j, h) <- zip [0 :: Int ..] hs,
            allowed b h
          ]
      greedy usedB usedH = \case
        [] -> []
        p : more
          | IntSet.member p.i usedB || IntSet.member p.j usedH -> greedy usedB usedH more
          | otherwise ->
              (p.b.item, p.h.item, p.score)
                : greedy (IntSet.insert p.i usedB) (IntSet.insert p.j usedH) more
  case pairCandidates t bs hs of
    OverCap -> fail "OverCap"
    Matches ms ->
      [(m.base, m.head, m.score) | m <- ms] === greedy IntSet.empty IntSet.empty pairs

-- | A pair in 'propPairingModel', with the places in the input.
data ModelPair = ModelPair
  { i :: Int,
    j :: Int,
    b :: Candidate Int,
    h :: Candidate Int,
    score :: Score
  }

propShuffle :: Property
propShuffle = property $ do
  (bs, hs) <- forAll genCandidates
  t <- forAll genThreshold
  bs' <- forAll (Gen.shuffle bs)
  hs' <- forAll (Gen.shuffle hs)
  a <- pairsOf t bs hs
  b <- pairsOf t bs' hs'
  a === b

-- | Higher threshold: every pair it makes, the lower one makes too.
-- Holds for greedy pairing because each pair over the higher threshold
-- is also tried first under the lower one, in the same order.
propSubset :: Property
propSubset = property $ do
  (bs, hs) <- forAll genCandidates
  lo <- forAll genThreshold
  hi <- forAll genThreshold
  let (l, h) = if thresholdValue lo <= thresholdValue hi then (lo, hi) else (hi, lo)
  high <- pairsOf h bs hs
  low <- pairsOf l bs hs
  annotateShow (low, high)
  assert (Set.fromList high `Set.isSubsetOf` Set.fromList low)

propShort :: Property
propShort = property $ do
  (bs, hs) <- forAll genCandidates
  t <- forAll genThreshold
  case pairCandidates t bs hs of
    OverCap -> fail "OverCap"
    Matches ms -> forM_ ms $ \m -> do
      let tokensOf i cs = concat [c.tokens | c <- cs, c.item == i]
          x = tokensOf m.base bs
          y = tokensOf m.head hs
      if length x < minTokens || length y < minTokens
        then x === y
        else pure ()
