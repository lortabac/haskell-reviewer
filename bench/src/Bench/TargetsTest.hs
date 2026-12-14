module Bench.TargetsTest (tests) where

import Bench.Mode (Side (..))
import Bench.Projects (Role (..))
import Bench.Targets
  ( Bound (..),
    Stat (..),
    Target (..),
    Unit (..),
    Verdict (..),
    changesAfterP95,
    changesDeclAfterP95,
    diffAfterP95,
    memoryBudget,
    navigation,
    navigationSource,
    navigationSourceIdle,
    refsAfterP95,
    renderVerdict,
    searchAfterMedian,
    sideVerdicts,
    textSearchAfterMedian,
    textSearchAfterP95,
    uiUsable,
    uiUsableBySide,
    urlAndAccepting,
    verdict,
    verdictOf,
  )
import Data.List.NonEmpty (NonEmpty (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Bench.Targets"
    [ testCase "verdictOf: the target's statistic and the max" $ do
        v <- maybe (assertFailure "no verdict") pure (verdictOf navigation [10, 20, 30])
        v.value @?= 30
        v.worst @?= Just 30
        v.side @?= Nothing
        (.value) <$> verdictOf urlAndAccepting [10, 20, 90] @?= Just 20
        verdictOf navigation [] @?= Nothing,
      testCase "one verdict per side: a slow base can't hide behind head" $ do
        let vs =
              sideVerdicts
                navigation
                [(Just Head, replicate 99 1_000), (Just Base, [200_000])]
        [(v.side, v.met) | v <- vs] @?= [(Just Head, True), (Just Base, False)],
      testCase "one verdict per side: no samples, no verdict" $
        map (.side) (sideVerdicts navigation [(Nothing, [5]), (Just Base, [])])
          @?= [Nothing],
      testCase "< 300 ms: exactly 300 ms is a miss" $ do
        (verdict urlAndAccepting 299_999 Nothing).met @?= True
        (verdict urlAndAccepting 300_000 Nothing).met @?= False,
      testCase "≤ 30 ms: exactly 30 ms is ok" $ do
        (verdict searchAfterMedian 30_000 Nothing).met @?= True
        (verdict searchAfterMedian 30_001 Nothing).met @?= False,
      testCase "UI usable: 10 s for large, 1 s otherwise" $ do
        (uiUsable Large).limit @?= 10_000_000
        (uiUsable Typical).limit @?= 1_000_000
        (uiUsable Small).limit @?= 1_000_000,
      testCase "an ok line" $
        renderVerdict "pandoc" (verdict (uiUsable Typical) 312_400 (Just 340_100))
          @?= "§10.1 UI usable < 1 s (median): pandoc: ok (312.4 ms; max 340.1)",
      testCase "a MISS line" $
        renderVerdict "wire-server" (verdict navigation 120_000 Nothing)
          @?= "§10.1 navigation < 100 ms (back to back) (p95): wire-server: \
              \MISS (120.0 ms) → §10.3: record, decide, log",
      testCase "source targets: p95 < 100 ms" $
        mapM_
          ( \t -> do
              (t.stat, t.bound, t.limit) @?= (P95, Below, 100_000)
              (verdict t 99_999 Nothing).met @?= True
              (verdict t 100_000 Nothing).met @?= False
          )
          [navigationSource, navigationSourceIdle],
      testCase "refs after indexing: p95 < 300 ms" $ do
        (refsAfterP95.stat, refsAfterP95.bound) @?= (P95, Below)
        (verdict refsAfterP95 299_999 Nothing).met @?= True
        (verdict refsAfterP95 300_000 Nothing).met @?= False,
      testCase "text search after load: ≤ 50 ms median, ≤ 150 ms p95" $ do
        (textSearchAfterMedian.stat, textSearchAfterMedian.bound) @?= (Median, AtMost)
        (verdict textSearchAfterMedian 50_000 Nothing).met @?= True
        (verdict textSearchAfterMedian 50_001 Nothing).met @?= False
        (textSearchAfterP95.stat, textSearchAfterP95.bound) @?= (P95, AtMost)
        (verdict textSearchAfterP95 150_000 Nothing).met @?= True
        (verdict textSearchAfterP95 150_001 Nothing).met @?= False,
      testCase "diff after indexing: p95 < 100 ms" $ do
        (diffAfterP95.stat, diffAfterP95.bound) @?= (P95, Below)
        (verdict diffAfterP95 99_999 Nothing).met @?= True
        (verdict diffAfterP95 100_000 Nothing).met @?= False,
      testCase "changes and changes/decl after the answer: p95 < 100 ms" $
        mapM_
          ( \t -> do
              (t.stat, t.bound, t.unit, t.limit) @?= (P95, Below, Micros, 100_000)
              (verdict t 99_999 Nothing).met @?= True
              (verdict t 100_000 Nothing).met @?= False
          )
          [changesAfterP95, changesDeclAfterP95],
      testCase "a changes line" $
        renderVerdict "wire-server range" (verdict changesAfterP95 6_300 (Just 7_100))
          @?= "§10.1 changes after the answer < 100 ms (p95): wire-server range: \
              \ok (6.3 ms; max 7.1)",
      testCase "memory budget: large only, max < 2 GiB" $ do
        let gib = 1024 * 1024 * 1024
        t <- maybe (assertFailure "no budget") pure (memoryBudget Large)
        (t.stat, t.bound, t.unit, t.limit) @?= (Max, Below, Bytes, 2 * gib)
        memoryBudget Typical @?= Nothing
        memoryBudget Small @?= Nothing
        ((.met) <$> verdictOf t [1, 2 * gib - 1]) @?= Just True
        ((.met) <$> verdictOf t [1, 2 * gib]) @?= Just False
        ((.value) <$> verdictOf t [3, 9, 5]) @?= Just 9
        ((.worst) <$> verdictOf t [3, 9, 5]) @?= Just Nothing,
      testCase "a memory line" $ do
        t <- maybe (assertFailure "no budget") pure (memoryBudget Large)
        renderVerdict "wire-server range" (verdict t (944 * 1024 * 1024) Nothing)
          @?= "§10.2 memory budget < 2 GiB (max_mem_in_use) (max): wire-server range: \
              \ok (944.0 MiB)",
      testCase "UI usable by side: browse is one group" $
        uiUsableBySide (Tree :| []) [(Nothing, 1 :: Int), (Nothing, 2)]
          @?= [(Nothing, [1, 2])],
      testCase "UI usable by side: head apart from base; no page is head" $
        uiUsableBySide
          (Head :| [Base])
          [(Just Head, 1 :: Int), (Just Base, 2), (Nothing, 3), (Just Head, 4)]
          @?= [(Just Head, [1, 3, 4]), (Just Base, [2])],
      testCase "a refs line" $
        renderVerdict "wire-server" (verdict refsAfterP95 216_000 (Just 250_000))
          @?= "D-303 find references after indexing < 300 ms (p95): wire-server: ok \
              \(216.0 ms; max 250.0)"
    ]
