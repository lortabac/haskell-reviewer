-- | GET api/changes/affected through the app (Note [Affected route] in
-- "HaskellReviewer.Server.Affected"), with the Changes slot filled by
-- hand and the scan faked.
module HaskellReviewer.Server.AffectedTest (tests) where

import ApiSupport
  ( ApiResult (..),
    TestApi (..),
    TestChanges (..),
    arr,
    bool,
    diffApi,
    diffReady,
    diffRouteApi,
    field,
    fixtureApi,
    getApi,
    int,
    noDecls,
    requestApi,
    sourceApi,
    str,
  )
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (forM_)
import Data.Aeson qualified as Aeson
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import HaskellReviewer.Core.SemanticDiff.Affected (AffectedList (..), emptyPlan)
import HaskellReviewer.Effects.Log (LogLevel (..), newLogger)
import HaskellReviewer.Server.Wire.Affected (coveringAffected)
import HaskellReviewer.Session.Changes (ChangesProblem (..), newChangesReady)
import HaskellReviewer.Session.Diff (DiffProblem (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "affected route"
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
      testCase "modules not indexed: pending with the counts, as JSON" $ do
        let watched =
              (diffApi sourceApi sourceApi)
                { workers = 0,
                  diff = Just (Right (diffReady "{}" [])),
                  changes = ChangesWatchAll
                }
        r <- getApi watched path
        (r.status, lookup "Content-Type" r.headers) @?= (200, Just "application/json")
        v <- json r
        (str (field "kind" v), int (field "generation" v), int (field "ready" v))
          @?= ("pending", 1, 0),
      testCase "the answer: the list as JSON" $ do
        r <- getApi api {changes = ready, affected = \_ _ -> pure coveringAffected} path
        (r.status, lookup "Content-Type" r.headers) @?= (200, Just "application/json")
        v <- json r
        str (field "kind" v) @?= "ready"
        bool (field "partial" v) @?= True
        int (field "total" v) @?= 4
        length (arr (field "users" v)) @?= 2,
      testCase "the real scan, nothing to look for: empty, complete" $ do
        r <- getApi api {changes = ready} path
        r.status @?= 200
        v <- json r
        (bool (field "partial" v), int (field "total" v), arr (field "users" v))
          @?= (False, 0, []),
      testCase "a complete answer is cached: one scan for two requests" $ do
        (scans, count) <- counting (pure complete)
        filled <- ChangesFilled . Right <$> newChangesReady "" noDecls emptyPlan
        let a = api {changes = filled, affected = scans}
        first <- getApi a path
        second <- getApi a path
        second.body @?= first.body
        readIORef count >>= (@?= 1),
      testCase "a partial answer is not cached" $ do
        let partial = AffectedList {partial = True, total = 0, users = []}
        (scans, count) <- counting (pure partial)
        filled <- ChangesFilled . Right <$> newChangesReady "" noDecls emptyPlan
        let a = api {changes = filled, affected = scans}
        _ <- getApi a path
        r <- getApi a path
        v <- json r
        bool (field "partial" v) @?= True
        readIORef count >>= (@?= 2),
      testCase "the scan throws: one line, 500" $ do
        logged <- newIORef []
        let logger = newLogger LevelInfo (\t -> modifyIORef' logged (t :))
            boom _ _ = throwIO (ErrorCall "boom")
        r <- getApi api {changes = ready, affected = boom, logger = logger} path
        (r.status, r.body) @?= (500, "cannot find affected")
        readIORef logged >>= (@?= ["haskell-reviewer: cannot find affected: boom"])
    ]
  where
    api = diffRouteApi [] [] []
    ready = ChangesWith "" noDecls emptyPlan
    complete = AffectedList {partial = False, total = 0, users = []}

path :: [Text]
path = ["api", "changes", "affected"]

json :: ApiResult -> IO Aeson.Value
json r = maybe (assertFailure (show r.body)) pure (Aeson.decode r.body)

-- | A scan that counts its calls.
counting :: IO AffectedList -> IO (a -> b -> IO AffectedList, IORef Int)
counting answer = do
  count <- newIORef 0
  let scan _ _ = do
        atomicModifyIORef' count (\n -> (n + 1, ()))
        answer
  pure (scan, count)
