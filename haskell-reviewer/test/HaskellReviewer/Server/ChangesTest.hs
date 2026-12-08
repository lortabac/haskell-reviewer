-- | GET api/changes and api/changes/decl through the app, with the
-- slot filled by hand.
module HaskellReviewer.Server.ChangesTest (tests) where

import ApiSupport
  ( ApiResult (..),
    TestApi (..),
    TestChanges (..),
    arr,
    bool,
    cborValue,
    declsApi,
    diffApi,
    diffReady,
    diffRouteApi,
    field,
    fixtureApi,
    getApi,
    getApiQuery,
    int,
    noDecls,
    requestApi,
    sampleDecls,
    sourceApi,
    str,
  )
import Control.Exception (ErrorCall (..), throwIO)
import Control.Monad (forM_)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Decls (Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.Modules (ModuleId (..))
import HaskellReviewer.Core.Names (DeclId (..), DeclNs (..))
import HaskellReviewer.Core.RelPath (RelPath, relPathFromSegments)
import HaskellReviewer.Core.SemanticDiff (DeclRef (..), Entry (..), UnitKind (..))
import HaskellReviewer.Core.SemanticDiff.Components (MergedEntry (..))
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens (noTokens)
import HaskellReviewer.Effects.DiffLimit (GuardedDeclDiff (..))
import HaskellReviewer.Effects.Log (LogLevel (..), newLogger)
import HaskellReviewer.Server.Wire.Changes (coveringChanges, encodeChanges)
import HaskellReviewer.Session.Changes
  ( ChangesProblem (..),
    ChangesReady (..),
    FileSource (..),
    declTargets,
  )
import HaskellReviewer.Session.Diff (DiffProblem (..))
import HaskellReviewer.Session.Snapshot (Generation (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests = testGroup "changes" [routeTests, declTests]

routeTests :: TestTree
routeTests =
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
        let filled = ChangesFilled (Right ChangesReady {body = body, decls = noDecls})
        r <- getApi api {changes = filled} path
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

-- * api/changes/decl

declTests :: TestTree
declTests =
  testGroup
    "changes decl route"
    [ testCase "405 first, in both modes, HEAD too" $
        forM_ [fixtureApi, api] $ \a ->
          forM_ ["POST", "HEAD", "PUT"] $ \m -> do
            r <- requestApi m a declPath
            (m, r.status) @?= (m, 405),
      testCase "browse mode: a plain 404" $ do
        r <- getApiQuery fixtureApi declPath fQuery
        (r.status, r.body) @?= (404, "not found"),
      testCase "no pairing: the 500s" $ do
        let with p = api {diff = Just (Left p)}
        n <- getApiQuery (with DiffNotListed) declPath fQuery
        (n.status, n.body) @?= (500, "cannot list files")
        p <- getApiQuery (with (DiffNotPaired "x")) declPath fQuery
        (p.status, p.body) @?= (500, "cannot pair files"),
      testCase "bad params: 400 bad query"
        $ forM_
          [ "",
            "?module=A&decl=val:f",
            "?side=both&module=A&decl=val:f",
            "?side=head&decl=val:f",
            "?side=head&module=A",
            "?side=head&module=A&decl=%ff",
            "?side=head&module=A&decl=val:f&line=0",
            "?side=head&module=A&decl=val:f&line=-1",
            "?side=head&module=A&decl=val:f&line=x",
            "?side=head&module=A&decl=val:f&line=",
            "?side=head&module=A&decl=val:f&line=99999999999999999999"
          ]
        $ \q -> do
          r <- getApiQuery api declPath q
          (q, r.status, r.body) @?= (q, 400, "bad query"),
      testCase "bad ws: 400 bad ws" $
        forM_ ["&ws=x", "&ws=ignore&ws=ignore", "&ws"] $ \w -> do
          r <- getApiQuery api declPath (fQuery <> w)
          (w, r.status, r.body) @?= (w, 400, "bad ws"),
      testCase "no answer: 500" $
        forM_ [ChangesNotRun, ChangesStopped, ChangesCrashed "boom"] $ \why -> do
          r <- getApiQuery api {changes = ChangesFilled (Left why)} declPath fQuery
          (why, r.status, r.body) @?= (why, 500, "cannot compute changes"),
      testCase "modules not indexed: pending" $ do
        let watched =
              (diffApi sourceApi sourceApi)
                { workers = 0,
                  diff = Just (Right (diffReady "{}" [])),
                  changes = ChangesWatchAll
                }
        r <- getApiQuery watched declPath fQuery
        r.status @?= 200
        v <- cborValue r.body
        (str (field "kind" v), int (field "ready" v)) @?= ("pending", 0),
      testCase "no such entry or module: 404 with JSON"
        $ forM_
          [ "?side=head&module=A&decl=val:nope",
            "?side=head&module=Nope&decl=val:f",
            -- g is on head only.
            "?side=base&module=B&decl=val:g",
            "?side=base&module=A&decl=val:g"
          ]
        $ \q -> do
          r <- getApiQuery api declPath q
          let json = Just "application/json"
          (q, r.status, lookup "Content-Type" r.headers) @?= (q, 404, json)
          r.body @?= "{\"generation\":1,\"kind\":\"not-found\",\"what\":\"entry\"}",
      testCase "both sides: lines, elided, runs" $ do
        v <- ready fQuery
        str (field "kind" v) @?= "ready"
        bool (field "ignoreWhitespace" v) @?= False
        str (field "path" (field "base" v)) @?= "src/A.hs"
        lineKinds (field "base" v) @?= ["code 1", "elided 1", "code 3"]
        lineKinds (field "head" v) @?= ["code 1", "elided 2", "code 4"]
        str (field "kind" (field "diff" v)) @?= "lines"
        runs v @?= [("delete", 1), ("insert", 1), ("equal", 2)],
      testCase "the base side gives the same entry" $ do
        h <- getApiQuery api declPath fQuery
        b <- getApiQuery api declPath "?side=base&module=A&decl=val:f"
        b.body @?= h.body,
      testCase "added: base null, all insert; removed: head null, all delete" $ do
        a <- ready "?side=head&module=B&decl=val:g"
        field "base" a @?= Aeson.Null
        runs a @?= [("insert", 2)]
        g <- ready "?side=base&module=A&decl=val:gone"
        field "head" g @?= Aeson.Null
        runs g @?= [("delete", 2)],
      testCase "ws=ignore: spaces only are equal" $ do
        keep <- ready "?side=head&module=A&decl=val:h"
        runs keep @?= [("delete", 1), ("insert", 1)]
        ignore <- ready "?side=head&module=A&decl=val:h&ws=ignore"
        bool (field "ignoreWhitespace" ignore) @?= True
        runs ignore @?= [("equal", 1)],
      testCase "shared keys: line picks one, else the first" $ do
        let q l = "?side=head&module=A&decl=inst:Show:T" <> l
            firstLine v = lineKinds (field "head" v)
        none <- ready (q "")
        firstLine none @?= ["code 1"]
        five <- ready (q "&line=5")
        firstLine five @?= ["code 5", "code 6"]
        other <- ready (q "&line=3")
        firstLine other @?= ["code 1"],
      testCase "a raw + in decl stays a +" $ do
        v <- ready "?side=head&module=A&decl=val:+"
        lineKinds (field "head" v) @?= ["code 1"]
        r <- getApiQuery api declPath "?side=head&module=A&decl=val:%2B"
        r.status @?= 200,
      testCase "a merged entry: found through each of its modules" $ do
        let ref =
              DeclRef
                { module_ = LooseModule (pathOf "src/A.hs"),
                  path = pathOf "src/A.hs",
                  id = Named DVal "k",
                  kind = ValueUnit,
                  extent = mkExtent (part :| [])
                }
            part = Part {span = Span (Line 1) (Col 1) (Line 2) (Col 1), role = HeadPart}
            merged =
              MergedEntry
                { entry = Added ref,
                  also = Pair {base = [], head = [LooseModule (pathOf "src/B.hs")]}
                }
            texts =
              Pair
                { base = Map.empty,
                  head =
                    Map.fromList
                      [ ( LooseModule (pathOf "src/A.hs"),
                          FileSource {text = "k = 1\n", tokens = noTokens}
                        )
                      ]
                }
            two = declsApi (declTargets texts [merged])
        forM_ ["A", "B"] $ \m -> do
          r <- getApiQuery two declPath ("?side=head&module=" <> m <> "&decl=val:k")
          r.status @?= 200
          v <- cborValue r.body
          (m, str (field "path" (field "head" v)), lineKinds (field "head" v))
            @?= (m, "src/A.hs", ["code 1"]),
      testCase "too slow, lines not cut in time: no lines" $ do
        let slow = api {declDiff = \_ _ _ -> pure (DeclDiffTimedOut Nothing)}
        r <- getApiQuery slow declPath fQuery
        v <- cborValue r.body
        str (field "kind" (field "diff" v)) @?= "too-slow"
        (lineKinds (field "base" v), lineKinds (field "head" v)) @?= ([], []),
      testCase "too slow: the lines, no runs" $ do
        let slow = api {declDiff = \_ _ ls -> pure (DeclDiffTimedOut (Just ls))}
        r <- getApiQuery slow declPath fQuery
        r.status @?= 200
        v <- cborValue r.body
        str (field "kind" (field "diff" v)) @?= "too-slow"
        lineKinds (field "head" v) @?= ["code 1", "elided 2", "code 4"],
      testCase "the diff throws: one line, 500" $ do
        logged <- newIORef []
        let boom =
              api
                { declDiff = \_ _ _ -> throwIO (ErrorCall "boom"),
                  logger = newLogger LevelInfo (\l -> modifyIORef' logged (l :))
                }
        r <- getApiQuery boom declPath fQuery
        (r.status, r.body) @?= (500, "cannot diff declaration")
        out <- readIORef logged
        out @?= ["haskell-reviewer: cannot diff declaration A@val:f: boom"]
    ]
  where
    api = declsApi sampleDecls
    ready q = do
      r <- getApiQuery api declPath q
      (r.status, lookup "Content-Type" r.headers) @?= (200, Just "application/cbor")
      cborValue r.body
    lineKinds s = [lineKind l | l <- arr (field "lines" s)]
    lineKind l = case str (field "kind" l) of
      "code" -> "code " <> tshow (int (field "line" l))
      k -> k <> " " <> tshow (int (field "count" l))
    runs v = [(str k, int n) | [k, n] <- map arr (arr (field "runs" (field "diff" v)))]
    tshow = Text.pack . show

pathOf :: Text -> RelPath
pathOf p = maybe (error "pathOf") id (relPathFromSegments (Text.splitOn "/" p))

declPath :: [Text]
declPath = ["api", "changes", "decl"]

fQuery :: ByteString
fQuery = "?side=head&module=A&decl=val:f"
