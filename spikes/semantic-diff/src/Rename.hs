-- | The rename pass (G7, G8, SPEC §4.6.1). Throwaway spike code.
module Rename
  ( Cand (..),
    RenameStats (..),
    RenamePair (..),
    renamePass,
    minTokens,
    capPairs,
  )
where

import Data.Bits (shiftL, (.|.))
import Data.IntMap.Strict qualified as IntMap
import Data.List (sortBy)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..), comparing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Vector.Unboxed qualified as VU
import Units (Kind)

-- | One removed or added unit, as the pass sees it.
data Cand = Cand
  { kind :: Kind,
    -- | Rendered module, for the tie-break.
    moduleText :: Text,
    -- | Rendered id, for the tie-break.
    nameText :: Text,
    tokens :: [Text],
    -- | Index in the caller's list.
    ix :: Int
  }

data RenamePair = RenamePair
  { base :: Int,
    head :: Int,
    score :: Double,
    short :: Bool
  }

data RenameStats = RenameStats
  { removed :: Int,
    added :: Int,
    -- | Sum over kinds of removed × added.
    product :: Int,
    -- | Kinds over the cap, skipped.
    capHit :: [Kind],
    afterPrefilter :: Int,
    sharingBigram :: Int,
    scored :: Int
  }

minTokens :: Int
minTokens = 8

capPairs :: Int
capPairs = 1000 * 1000

-- | A bigram multiset: sorted keys with counts.
data Bag = Bag {keys :: VU.Vector Int, counts :: VU.Vector Int, size :: Int}

bagOf :: [Int] -> Bag
bagOf ids = Bag (VU.fromList (IntMap.keys m)) (VU.fromList (IntMap.elems m)) (sum (IntMap.elems m))
  where
    m = IntMap.fromListWith (+) [(a `shiftL` 32 .|. b, 1) | (a, b) <- zip ids (drop 1 ids)]

-- | Σ min of two bags.
common :: Bag -> Bag -> Int
common x y = go 0 0 0
  where
    nx = VU.length x.keys
    ny = VU.length y.keys
    go !i !j !acc
      | i >= nx || j >= ny = acc
      | otherwise =
          let a = x.keys VU.! i
              b = y.keys VU.! j
           in case compare a b of
                LT -> go (i + 1) j acc
                GT -> go i (j + 1) acc
                EQ -> go (i + 1) (j + 1) (acc + min (x.counts VU.! i) (y.counts VU.! j))

-- | Pairs at or over the threshold, greedy, one to one. Arguments:
-- threshold, removed, added.
renamePass :: Double -> [Cand] -> [Cand] -> ([RenamePair], RenameStats)
renamePass t rs as =
  (greedy scoredPairs, stats)
  where
    intern = Map.fromList (zip (Set.toList (Set.fromList (concatMap (.tokens) (rs <> as)))) [0 ..])
    idsOf c = [Map.findWithDefault 0 x intern | x <- c.tokens]
    kinds = Set.toList (Set.fromList (map (.kind) (rs <> as)))
    byKind k xs = [c | c <- xs, c.kind == k]
    perKind =
      [ (k, rk, ak, length rk * length ak > capPairs)
      | k <- kinds,
        let rk = byKind k rs
            ak = byKind k as
      ]
    prepared c = let ids = idsOf c in (c, ids, bagOf ids)
    -- Each side prepared once per kind.
    pairsOf =
      concat
        [ [(r, a) | r <- pr, a <- pa]
        | (_, rk, ak, False) <- perKind,
          let pr = map prepared rk
              pa = map prepared ak
        ]
    sizeOk ((_, ri, rb), (_, ai, ab))
      | length ri < minTokens || length ai < minTokens = ri == ai
      | otherwise =
          let lo = min rb.size ab.size
              hi = max rb.size ab.size
           in hi > 0 && fromIntegral lo / fromIntegral hi >= t
    survivors = filter sizeOk pairsOf
    scoreOf ((r, ri, rb), (a, ai, ab))
      | length ri < minTokens || length ai < minTokens =
          if ri == ai then Just (RenamePair r.ix a.ix 1 True, 1) else Nothing
      | otherwise =
          let c = common rb ab
              s = fromIntegral c / fromIntegral (rb.size + ab.size - c)
           in Just (RenamePair r.ix a.ix s False, c)
    results = [x | p <- survivors, Just x <- [scoreOf p]]
    scoredPairs =
      sortBy
        (comparing (\(p, _) -> (Down p.score, mt rmap p.base, nt rmap p.base, mt amap p.head, nt amap p.head)))
        [(p, c) | (p, c) <- results, p.score >= t]
    rmap = IntMap.fromList [(c.ix, c) | c <- rs]
    amap = IntMap.fromList [(c.ix, c) | c <- as]
    mt m i = maybe "" (.moduleText) (IntMap.lookup i m)
    nt m i = maybe "" (.nameText) (IntMap.lookup i m)
    greedy = go Set.empty Set.empty
      where
        go _ _ [] = []
        go ub ua ((p, _) : more)
          | p.base `Set.member` ub || p.head `Set.member` ua = go ub ua more
          | otherwise = p : go (Set.insert p.base ub) (Set.insert p.head ua) more
    stats =
      RenameStats
        { removed = length rs,
          added = length as,
          product = sum [length rk * length ak | (_, rk, ak, _) <- perKind],
          capHit = [k | (k, _, _, True) <- perKind],
          afterPrefilter = length survivors,
          sharingBigram = length [() | (_, c) <- results, c > 0],
          scored = length results
        }
