module HaskellReviewer.Core.ChangedTest (tests) where

import Data.ByteString.Char8 qualified as Char8
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Changed
  ( FactsRead (..),
    ModuleKey (..),
    changedModules,
    factsToRead,
    noFactsRead,
  )
import HaskellReviewer.Core.Cpp (CppEnv (..))
import HaskellReviewer.Core.Cpp.Facts (FactsUsed (..), packageFacts)
import HaskellReviewer.Core.Git (ObjectId (..))
import HaskellReviewer.Core.Modules (ModuleId (..))
import HaskellReviewer.Core.Parser (ParseSettings (..), defaultParseSettings)
import HaskellReviewer.Core.Project (PackageName (..))
import HaskellReviewer.Core.RelPath (parseRelPath)
import HaskellReviewer.Core.Sides (Pair (..))
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "Changed"
    [ testCase "same blob and settings: not changed" $
        changed [(a, key 1)] [(a, key 1)] @?= Pair [] [],
      testCase "a blob or a setting differs: changed on both sides" $ do
        changed [(a, key 1), (b, key 2)] [(a, key 3), (b, key 2)] @?= Pair [a] [a]
        let other = (key 1) {settings = defaultParseSettings {ghcOptions = ["-x"]}}
        changed [(a, key 1)] [(a, other)] @?= Pair [a] [a],
      testCase "added and removed: on one side only" $
        changed [(a, key 1), (b, key 2)] [(a, key 1), (c, key 3)] @?= Pair [b] [c],
      testCase "unknown blob: changed" $
        changed [(a, ModuleKey Nothing defaultParseSettings)] [(a, key 1)]
          @?= Pair [a] [a],
      testCase "unknown blob on both sides: changed, both texts read" $ do
        let unknown k = k {blob = Nothing} :: ModuleKey
        changed [(a, unknown (key 1))] [(a, unknown (key 1))] @?= Pair [a] [a]
        factsToRead
          Pair
            { head = [(a, unknown (depends ["y"] 1))],
              base = [(a, unknown (depends ["x", "y"] 1))]
            }
          @?= Pair [a] [a],
      testCase "other packages: changed only if the text uses one" $ do
        let drops facts =
              changedModules
                facts
                Pair {head = [(a, depends ["y"] 1)], base = [(a, depends ["x", "y"] 1)]}
            uses ns = FactsRead (Map.singleton a (NamesUsed (Set.fromList ns)))
        drops (uses []) @?= Pair [] []
        drops (uses ["MIN_VERSION_y"]) @?= Pair [] []
        drops (uses ["MIN_VERSION_x"]) @?= Pair [a] [a]
        -- Not read.
        drops noFactsRead @?= Pair [a] [a]
        changed [(a, depends ["x", "y"] 1)] [(a, depends ["y", "x"] 1)] @?= Pair [] [],
      testCase "texts to read: same core, other packages" $ do
        let h = depends ["y"]
            bs = depends ["x", "y"]
            toRead x y = factsToRead Pair {head = x, base = y}
            otherCore k =
              k {settings = k.settings {ghcOptions = ["-x"]}} :: ModuleKey
        toRead [(a, h 1), (b, h 2)] [(b, bs 2), (a, bs 1)] @?= Pair [] [a, b]
        -- Another blob, or an unknown one: both texts.
        toRead [(a, h 1)] [(a, bs 2)] @?= Pair [a] [a]
        toRead [(a, (h 1) {blob = Nothing})] [(a, bs 1)] @?= Pair [a] [a]
        -- Nothing to find out.
        toRead [(a, h 1)] [(a, h 2)] @?= Pair [] []
        toRead [(a, otherCore (h 1))] [(a, bs 1)] @?= Pair [] []
        toRead [(a, h 1)] [(b, bs 1)] @?= Pair [] [],
      testCase "order is kept" $
        changed [(c, key 1), (a, key 2), (b, key 3)] [] @?= Pair [c, a, b] [],
      testProperty "same sides: nothing changed" propSame,
      testProperty "swapping the sides swaps the result" propSwap,
      testProperty "matches the model" propModel
    ]
  where
    a = loose "a.hs"
    b = loose "b.hs"
    c = loose "c.hs"
    changed h bs = changedModules noFactsRead Pair {head = h, base = bs}

key :: Int -> ModuleKey
key n =
  ModuleKey
    { blob = Just (ObjectId (Text.replicate 40 (Text.pack (show (n `mod` 10))))),
      settings = defaultParseSettings
    }

-- | 'key', with these build-depends.
depends :: [Text] -> Int -> ModuleKey
depends ps n =
  (key n)
    { settings =
        defaultParseSettings
          { cpp = defaultParseSettings.cpp {facts = packageFacts (map PackageName ps)}
          }
    }

loose :: String -> ModuleId
loose p = either (error . show) LooseModule (parseRelPath (Char8.pack p))

-- | A side: some of 6 modules, each with one of 3 blobs (or none) and
-- some of 2 packages.
genSide :: Gen [(ModuleId, ModuleKey)]
genSide = do
  ids <- nub <$> Gen.list (Range.linear 0 6) (Gen.element ("abcdef" :: String))
  mapM
    ( \i -> do
        k <- Gen.frequency [(5, Gen.int (Range.linear 1 3) >>= known), (1, unknown)]
        pure (loose [i, '.', 'h', 's'], k)
    )
    ids
  where
    known n = (`depends` n) <$> Gen.subsequence ["x", "y"]
    unknown = (\k -> k {blob = Nothing}) <$> known 1

-- | What some of the modules use.
genFacts :: Gen FactsRead
genFacts = do
  ids <- Gen.subsequence ("abcdef" :: String)
  FactsRead . Map.fromList
    <$> mapM (\i -> (loose [i, '.', 'h', 's'],) <$> genUsed) ids
  where
    genUsed =
      Gen.frequency
        [ (5, NamesUsed . Set.fromList <$> Gen.subsequence names),
          (1, pure AnyFact)
        ]
    names = ["MIN_VERSION_x", "MIN_VERSION_y", "MIN_VERSION_z"]

propSame :: Property
propSame = property $ do
  s <- forAll genSide
  let known = [(i, k) | (i, k) <- s, isJust k.blob]
  changedModules noFactsRead Pair {head = known, base = known} === Pair [] []

propSwap :: Property
propSwap = property $ do
  h <- forAll genSide
  b <- forAll genSide
  facts <- forAll genFacts
  let r = changedModules facts Pair {head = h, base = b}
      s = changedModules facts Pair {head = b, base = h}
  (s.head, s.base) === (r.base, r.head)

-- | A module of a side is changed iff it is missing on the other side,
-- its blob differs or is unknown, or a package is on one side only and
-- the module uses it (or we don't know). In the side's order.
propModel :: Property
propModel = property $ do
  h <- forAll genSide
  b <- forAll genSide
  facts@(FactsRead used) <- forAll genFacts
  let -- Does this key have package p? genSide gives only x,
      -- y, both or none.
      has k p = k.settings `elem` [(depends ps 1).settings | ps <- [[p], ["x", "y"]]]
      matters i p = case Map.lookup i used of
        Just (NamesUsed ns) -> Set.member ("MIN_VERSION_" <> p) ns
        _ -> True
      model these others =
        [ i
        | (i, k) <- these,
          case lookup i others of
            Nothing -> True
            Just o ->
              isNothing k.blob
                || k.blob /= o.blob
                || or [has k p /= has o p && matters i p | p <- ["x", "y"]]
        ]
  changedModules facts Pair {head = h, base = b} === Pair (model h b) (model b h)
