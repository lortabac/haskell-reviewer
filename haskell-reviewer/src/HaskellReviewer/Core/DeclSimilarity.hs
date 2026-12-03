{-# LANGUAGE StrictData #-}

-- | How alike two declarations are, and which removed and added ones
-- pair up as renames (SPEC §4.6.1). Pure. See Note [Declaration
-- similarity].
module HaskellReviewer.Core.DeclSimilarity
  ( -- * Tokens and scores
    SimToken (..),
    Score,
    scoreValue,
    fullScore,
    similarity,
    minTokens,

    -- * Threshold
    RenameThreshold,
    renameThreshold,
    defaultRenameThreshold,
    thresholdValue,
    meets,

    -- * Pairing
    renameCap,
    TieKey (..),
    Candidate (..),
    Match (..),
    KindPairing (..),
    pairCandidates,
  )
where

import Data.Bits (shiftL, (.|.))
import Data.Int (Int64)
import Data.IntSet qualified as IntSet
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Vector.Unboxed qualified as Vector

{- Note [Declaration similarity]

D-28, D-380. Renames are found among the declarations left removed and
added after matching by id. Each one is a stream of tokens: no
comments, no Haddock, and its own name as one placeholder ('OwnName'),
so a rename alone keeps the stream equal.

The score is the multiset Jaccard index of the token bigrams: Σ min /
Σ max of the counts. Equal streams score 1, also when they are too
short to have a bigram. Bigrams keep a bit of the order.

'pairCandidates' pairs one kind (values with values, and so on):

- A stream of fewer than 'minTokens' tokens pairs only with an equal
  stream, score 1. Small one-liners look alike too easily.
- A pair meets the threshold when its score, as a 'Double', is at
  least the threshold. The score is exact (a 'Rational'), so 4/5
  meets 0.8.
- Size prefilter: Jaccard is at most smaller / larger bigram count,
  so a pair whose ratio is under the threshold is never scored. The
  ratio is one 'Double' division, no 'Rational'.
- Cap: more than 'renameCap' pairs (removed × added) and the kind is
  skipped ('OverCap'). The caller says so in a notice.
- Greedy, one to one: the best score first. Ties by base module, base
  id, head module, head id (as text, code point order), then input
  order. So the result doesn't depend on the input order, as long as
  the tie keys differ.

Tokens are numbered once per call; a bigram is two numbers in one
'Int64'; a bag is a sorted vector of bigrams with counts, built once per
declaration. Scoring a pair is one merge of two bags.
-}

-- * Tokens and scores

-- | A token, as similarity sees it.
data SimToken
  = -- | The declaration's own name.
    OwnName
  | -- | Any other token, by its text.
    Word Text
  deriving (Eq, Ord, Show)

-- | A similarity score, in [0, 1].
newtype Score = Score Rational
  deriving (Eq, Ord, Show)

-- | The exact value.
scoreValue :: Score -> Rational
scoreValue (Score r) = r

-- | Equal streams.
fullScore :: Score
fullScore = Score 1

-- | Below this many tokens, only equal streams pair.
minTokens :: Int
minTokens = 8

-- | The multiset Jaccard index of the token bigrams. 1 for equal
-- streams; 0 when they differ and have no bigram.
similarity :: [SimToken] -> [SimToken] -> Score
similarity xs ys
  | xs == ys = fullScore
  | otherwise = jaccard (bagOf (numbered xs)) (bagOf (numbered ys))
  where
    numbered ts = map (\t -> Map.findWithDefault 0 t numbers) ts
    numbers = tokenNumbers (xs <> ys)

-- * Threshold

-- | The rename threshold: a number in (0, 1].
newtype RenameThreshold = RenameThreshold Double
  deriving (Eq, Show)

-- | A threshold, if the number is in (0, 1].
renameThreshold :: Double -> Maybe RenameThreshold
renameThreshold d
  | d > 0 && d <= 1 = Just (RenameThreshold d)
  | otherwise = Nothing

-- | 0.8 (SPEC §4.6.1).
defaultRenameThreshold :: RenameThreshold
defaultRenameThreshold = RenameThreshold 0.8

-- | The number.
thresholdValue :: RenameThreshold -> Double
thresholdValue (RenameThreshold d) = d

-- | Is the score at least the threshold?
meets :: RenameThreshold -> Score -> Bool
meets (RenameThreshold t) (Score s) = fromRational s >= t

-- * Pairing

-- | The most removed × added pairs of one kind we score.
renameCap :: Int
renameCap = 1000 * 1000

-- | Breaks ties between equal scores: module and id, rendered.
data TieKey = TieKey
  { module_ :: Text,
    id :: Text
  }
  deriving (Eq, Ord, Show)

-- | A removed or added declaration.
data Candidate a = Candidate
  { item :: a,
    tie :: TieKey,
    tokens :: [SimToken]
  }
  deriving (Eq, Show)

-- | A removed and an added declaration paired.
data Match a = Match
  { base :: a,
    head :: a,
    score :: Score
  }
  deriving (Eq, Show)

-- | The pairs of one kind, or nothing because there were too many.
data KindPairing a
  = -- | One to one, best score first.
    Matches [Match a]
  | -- | Over 'renameCap': not looked at.
    OverCap
  deriving (Eq, Show)

-- | Pair removed (first list) and added (second list) declarations of
-- one kind. See Note [Declaration similarity].
pairCandidates :: RenameThreshold -> [Candidate a] -> [Candidate a] -> KindPairing a
pairCandidates t removed added
  | length removed * length added > renameCap = OverCap
  | otherwise = Matches (greedy IntSet.empty IntSet.empty (sortOn order scored))
  where
    numbers = tokenNumbers (concatMap (.tokens) (removed <> added))
    prepare i c =
      let ns = map (\x -> Map.findWithDefault 0 x numbers) c.tokens
       in Prepared {cand = c, index = i, numbers = ns, count = length ns, bag = bagOf ns}
    bs = zipWith prepare [0 ..] removed
    hs = zipWith prepare [0 ..] added
    scored =
      [ Scored {base = b, head = h, score = s}
      | b <- bs,
        h <- hs,
        Just s <- [score b h]
      ]
    -- A score that meets the threshold. Not short: at least 7 bigrams
    -- each, so no division by zero. Each check is one division of two
    -- small integers as 'Double': rounded as 'fromRational' rounds the
    -- exact ratio, so it says what 'meets' says, with no 'Rational'.
    score b h
      | short b || short h = if b.numbers == h.numbers then Just fullScore else Nothing
      | below (min b.bag.size h.bag.size) (max b.bag.size h.bag.size) = Nothing
      | below c union = Nothing
      | otherwise = Just (Score (fromIntegral c % fromIntegral union))
      where
        c = common b.bag h.bag
        union = b.bag.size + h.bag.size - c
    below :: Int -> Int -> Bool
    below x y = fromIntegral x / (fromIntegral y :: Double) < thresholdValue t
    order s =
      ( Down s.score,
        s.base.cand.tie,
        s.head.cand.tie,
        s.base.index,
        s.head.index
      )
    greedy usedB usedH = \case
      [] -> []
      s : more
        | IntSet.member s.base.index usedB || IntSet.member s.head.index usedH ->
            greedy usedB usedH more
        | otherwise ->
            Match {base = s.base.cand.item, head = s.head.cand.item, score = s.score}
              : greedy
                (IntSet.insert s.base.index usedB)
                (IntSet.insert s.head.index usedH)
                more

-- * Internal

-- | A candidate ready to score.
data Prepared a = Prepared
  { cand :: Candidate a,
    -- | Its place in the input.
    index :: Int,
    numbers :: [Int],
    -- | How many tokens.
    count :: Int,
    bag :: Bag
  }

-- | Under 'minTokens' tokens.
short :: Prepared a -> Bool
short p = p.count < minTokens

-- | A pair with a score at least the threshold.
data Scored a = Scored
  { base :: Prepared a,
    head :: Prepared a,
    score :: Score
  }

-- | Bigrams with their counts, sorted by bigram.
data Bag = Bag
  { keys :: Vector.Vector Int64,
    counts :: Vector.Vector Int,
    -- | Σ counts.
    size :: Int
  }

-- | A number for each token, from 1 (0 is never used).
tokenNumbers :: [SimToken] -> Map.Map SimToken Int
tokenNumbers ts = Map.fromList (zip (Map.keys (Map.fromList [(x, ()) | x <- ts])) [1 ..])

bagOf :: [Int] -> Bag
bagOf ns =
  Bag
    { keys = Vector.fromList (Map.keys m),
      counts = Vector.fromList (Map.elems m),
      size = sum (Map.elems m)
    }
  where
    m = Map.fromListWith (+) [(bigram a b, 1 :: Int) | (a, b) <- zip ns (drop 1 ns)]
    -- Token numbers are under 2^31: two fit in 64 bits.
    bigram a b = fromIntegral a `shiftL` 32 .|. (fromIntegral b :: Int64)

-- | Σ min / Σ max; 0 when both are empty.
jaccard :: Bag -> Bag -> Score
jaccard x y
  | x.size + y.size == 0 = Score 0
  | otherwise = Score (fromIntegral c % fromIntegral (x.size + y.size - c))
  where
    c = common x y

-- | Σ min of the counts: one merge.
common :: Bag -> Bag -> Int
common x y = go 0 0 0
  where
    nx = Vector.length x.keys
    ny = Vector.length y.keys
    go !i !j !acc
      | i >= nx || j >= ny = acc
      -- i < nx and j < ny here.
      | otherwise = case compare (at x.keys i) (at y.keys j) of
          LT -> go (i + 1) j acc
          GT -> go i (j + 1) acc
          EQ -> go (i + 1) (j + 1) (acc + min (at x.counts i) (at y.counts j))
    at :: (Vector.Unbox b) => Vector.Vector b -> Int -> b
    at = Vector.unsafeIndex
