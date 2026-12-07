-- | GET api/changes through the app, with the slot filled by hand.
module HaskellReviewer.Server.ChangesTest (tests) where

import ApiSupport
  ( ApiResult (..),
    TestApi (..),
    TestChanges (..),
    cborValue,
    diffApi,
    diffReady,
    diffRouteApi,
    field,
    fixtureApi,
    getApi,
    int,
    requestApi,
    sourceApi,
    str,
  )
import Control.Monad (forM_)
import Data.Text (Text)
import HaskellReviewer.Server.Wire.Changes (coveringChanges, encodeChanges)
import HaskellReviewer.Session.Changes (ChangesProblem (..), ChangesReady (..))
import HaskellReviewer.Session.Diff (DiffProblem (..))
import HaskellReviewer.Session.Snapshot (Generation (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "changes route"
    [ testCase "405 first, in both modes, HEAD too" $
        forM_ [fixtureApi, api] $ \a ->
          forM_ ["POST", "HEAD", "PUT"] $ \m -> do
            r <- requestApi m a path
            (m, r.status) @?= (m, 405),
      testCase "browse mode: a plain 404" $ do
        r <- getApi fixtureApi path
        (r.status, r.body) @?= (404, "not found"),
      testCase "no pairing: the 500s" $ do
        let with p = api {diff = Just (Left p)}
        n <- getApi (with DiffNotListed) path
        (n.status, n.body) @?= (500, "cannot list files")
        p <- getApi (with (DiffNotPaired "x")) path
        (p.status, p.body) @?= (500, "cannot pair files"),
      testCase "no answer: 500, whatever the reason" $
        forM_ [ChangesNotRun, ChangesStopped, ChangesCrashed "boom"] $ \why -> do
          r <- getApi api {changes = ChangesFilled (Left why)} path
          (why, r.status, r.body) @?= (why, 500, "cannot compute changes"),
      testCase "the answer: the stored body as CBOR" $ do
        let body = encodeChanges (Generation 1) coveringChanges
        r <- getApi api {changes = ChangesFilled (Right ChangesReady {body = body})} path
        (r.status, lookup "Content-Type" r.headers) @?= (200, Just "application/cbor")
        r.body @?= body,
      testCase "modules not indexed: pending with the counts" $ do
        let watched =
              (diffApi sourceApi sourceApi)
                { workers = 0,
                  diff = Just (Right (diffReady "{}" [])),
                  changes = ChangesWatchAll
                }
        r <- getApi watched path
        (r.status, lookup "Content-Type" r.headers) @?= (200, Just "application/cbor")
        v <- cborValue r.body
        (str (field "kind" v), int (field "generation" v), int (field "ready" v))
          @?= ("pending", 1, 0)
        let total = int (field "total" v)
        assertBool (show total) (total > 0 && even total)
    ]
  where
    api = diffRouteApi [] [] []

path :: [Text]
path = ["api", "changes"]
