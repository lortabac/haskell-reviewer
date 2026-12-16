-- | The snapshot routes, in process: status codes and containment.
module HaskellReviewer.Server.ApiTest (tests) where

import ApiSupport
  ( ApiResult (..),
    RequestBody (..),
    TestApi (..),
    cborValue,
    diffReady,
    fixtureApi,
    getApi,
    getApiQuery,
    getApiWith,
    goodOrigin,
    indexAll,
    indexed,
    pageApi,
    projectApi,
    requestApi,
    searchApi,
    sendApi,
    treeSnapshot,
  )
import Codec.Compression.GZip qualified as GZip
import Control.Concurrent.Async (mapConcurrently, wait, withAsync)
import Control.Exception (evaluate, finally)
import Control.Monad (forM, forM_, unless, (>=>))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseMaybe, withObject, (.:), (.:?))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (nub, sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Config (builtinDefaults)
import HaskellReviewer.Core.FileContent (FileContent (..), LinkInfo (..))
import HaskellReviewer.Core.FileList (CommitId (..), EntryKind (..))
import HaskellReviewer.Core.Git (ObjectId (..))
import HaskellReviewer.Core.Modules (Literate (..))
import HaskellReviewer.Core.Parser (FileKind (..), ParseSettings (..))
import HaskellReviewer.Core.Project (Extension (..), Language (..))
import HaskellReviewer.Core.RelPath (relPathFromBytes)
import HaskellReviewer.Core.Sides (Sides (..))
import HaskellReviewer.Core.Xdg (XdgProblem (..))
import HaskellReviewer.Effects.FileSystem (ListError (..), ReadError (..))
import HaskellReviewer.Effects.Log (LogLevel (..), newLogger)
import HaskellReviewer.Server.Api (cborWarmUp)
import HaskellReviewer.Server.CborJson (cborToJson)
import HaskellReviewer.Session.Diff (DiffProblem (..))
import HaskellReviewer.Session.Prefs (newPrefsStore)
import Network.HTTP.Types (Header)
import System.Directory qualified as Dir
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup "Api" $
    [ testCase "diff-files: 405 first, 404 in browse mode, 500s, 200" $ do
        let with d = fixtureApi {diff = fmap (`diffReady` []) <$> d, workers = 0}
            call method d = do
              r <- requestApi method (with d) ["api", "diff-files"]
              pure (r.status, r.body)
        call "POST" Nothing >>= (@?= (405, "method not allowed"))
        call "POST" (Just (Right "{}")) >>= (@?= (405, "method not allowed"))
        call "GET" Nothing >>= (@?= (404, "not found"))
        call "GET" (Just (Left DiffNotListed)) >>= (@?= (500, "cannot list files"))
        call "GET" (Just (Left (DiffNotPaired "x"))) >>= (@?= (500, "cannot pair files"))
        call "GET" (Just (Right "{}")) >>= (@?= (200, "{}")),
      testCase "bad paths: 404, readEntry not called" $ do
        calls <- newIORef (0 :: Int)
        let api =
              fixtureApi
                { readEntry = \s p k -> do
                    modifyIORef' calls (+ 1)
                    fixtureApi.readEntry s p k,
                  workers = 0
                }
        mapM_
          ( \path -> do
              r <- getApi api (["api", "file", "tree"] <> path)
              (path, r.status) @?= (path, 404)
              r.body @?= "not found"
              assertNoStore r
          )
          [ [],
            [""],
            ["../../etc/passwd"],
            ["..", "..", "etc", "passwd"],
            ["app", "..", "app", "Main.hs"],
            [".", "app", "Main.hs"],
            ["app/Main.hs"],
            ["", "etc", "passwd"],
            ["app", "", "Main.hs"],
            ["app", "Main.hs", ""],
            ["app\0", "Main.hs"],
            ["app"],
            ["not", "listed.hs"],
            [".env"]
          ]
        readIORef calls >>= (@?= 0),
      testCase "unknown side: 404" $ do
        r1 <- getApi fixtureApi ["api", "files", "head"]
        r1.status @?= 404
        r2 <- getApi fixtureApi ["api", "file", "base", "app", "Main.hs"]
        r2.status @?= 404
        r3 <- getApi fixtureApi ["api", "modules", "head"]
        r3.status @?= 404
        r4 <- getApi projectApi ["api", "module", "head", "Foo"]
        r4.status @?= 404
        r5 <- getApi projectApi ["api", "indexing", "head"]
        r5.status @?= 404
        r6 <- getApiQuery searchApi ["api", "search", "base"] "?q=map"
        r6.status @?= 404,
      testCase "not GET: 405, Allow: GET" $
        mapM_
          ( \(method, path) -> do
              r <- requestApi method fixtureApi path
              (method, path, r.status) @?= (method, path, 405)
              lookup "Allow" r.headers @?= Just "GET"
          )
          [ (m, p)
          | m <- ["HEAD", "POST", "PUT"],
            p <-
              [ ["api", "files", "tree"],
                ["api", "file", "tree", "app", "Main.hs"],
                ["api", "modules", "tree"],
                ["api", "module", "tree", "Foo"],
                ["api", "indexing", "tree"],
                ["api", "search", "tree"]
              ]
          ],
      testCase "CBOR with a length, no-store" $ do
        r <- getApi fixtureApi ["api", "file", "tree", "app", "Main.hs"]
        r.status @?= 200
        lookup "Content-Type" r.headers @?= Just "application/cbor"
        lookup "Content-Length" r.headers
          @?= Just (Char8.pack (show (LBS.length r.body)))
        lookup "X-Content-Type-Options" r.headers @?= Just "nosniff"
        assertNoStore r,
      testCase "symlink to a file not in the list: resolved is null" $ do
        r <- getApi fixtureApi ["api", "file", "tree", "docs", "old.md"]
        cborToJson r.body
          @?= Right
            "{\"generation\":1,\"kind\":\"symlink\",\
            \\"target\":\"gone.md\",\"resolved\":null,\"filtered\":false}",
      testCase "nested repo: a submodule with commit null" $ do
        r <- getApi fixtureApi ["api", "file", "tree", "vendor", "nested"]
        cborToJson r.body
          @?= Right
            "{\"generation\":1,\"kind\":\"submodule\",\"commit\":null,\
            \\"filtered\":false}",
      testCase "gone from disk: 404; read error: 500, reason logged" $ do
        logged <- newIORef []
        let with e =
              fixtureApi
                { readEntry = \_ _ _ -> pure (Left e),
                  logger = newLogger LevelInfo (\l -> modifyIORef' logged (<> [l])),
                  -- No worker: it would read and log too.
                  workers = 0
                }
            path = ["api", "file", "tree", "app", "Main.hs"]
        gone <- getApi (with ReadGone) path
        gone.status @?= 404
        failed <- getApi (with (ReadFailed "Permission denied")) path
        failed.status @?= 500
        failed.body @?= "cannot read file"
        readIORef logged
          >>= (@?= ["haskell-reviewer: cannot read app/Main.hs: Permission denied"]),
      testCase "blob not in the local repo: 200 not-local (D-343), logged" $ do
        logged <- newIORef []
        let api =
              fixtureApi
                { readEntry = \_ _ _ -> pure (Left (ReadMissing (ObjectId "ee"))),
                  logger = newLogger LevelInfo (\l -> modifyIORef' logged (<> [l])),
                  workers = 0
                }
        r <- getApi api ["api", "file", "tree", "app", "Main.hs"]
        r.status @?= 200
        lookup "Content-Type" r.headers @?= Just "application/cbor"
        let why = "object ee is not in the local repo"
        v <- cborValue r.body
        v
          @?= Aeson.object
            [ "generation" Aeson..= (1 :: Int),
              "kind" Aeson..= ("not-local" :: Text),
              "filtered" Aeson..= False
            ]
        readIORef logged
          >>= (@?= ["haskell-reviewer: cannot read app/Main.hs: " <> why]),
      testCase "module tree: JSON with a length, no-store" $ do
        r <- getApi fixtureApi ["api", "modules", "tree"]
        r.status @?= 200
        lookup "Content-Type" r.headers @?= Just "application/json"
        lookup "Content-Length" r.headers
          @?= Just (Char8.pack (show (LBS.length r.body)))
        assertNoStore r,
      testCase "listing failed: 500 on every route" $ do
        let api = fixtureApi {sides = BrowseSides (pure (Left (ListCrashed "boom")))}
        mapM_
          ( \path -> do
              r <- getApi api path
              r.status @?= 500
              r.body @?= "cannot list files"
              assertNoStore r
          )
          [ ["api", "files", "tree"],
            ["api", "file", "tree", "app", "Main.hs"],
            ["api", "modules", "tree"],
            ["api", "module", "tree", "Foo"],
            ["api", "indexing", "tree"],
            ["api", "search", "tree"]
          ],
      testCase "indexing: JSON with a length, no-store; done once indexed" $ do
        r <- getApi (indexed projectApi) ["api", "indexing", "tree"]
        r.status @?= 200
        lookup "Content-Type" r.headers @?= Just "application/json"
        lookup "Content-Length" r.headers
          @?= Just (Char8.pack (show (LBS.length r.body)))
        assertNoStore r
        -- pkg/src/Lexer.hs is a loose module readEntry doesn't have.
        r.body
          @?= "{\"generation\":1,\"side\":\"tree\",\
              \\"total\":9,\"ready\":8,\"failed\":1}"
    ]
      <> moduleTests
      <> [searchTests, gzipTests, warmUpTest, prefsTests]

-- | GET api/module/tree/<ref>. The fixtures cover the bodies.
moduleTests :: [TestTree]
moduleTests =
  [ testCase "module: unknown or ambiguous ref: 404 with JSON, nothing read" $ do
      api <- countingReads projectApi {workers = 0}
      mapM_
        ( \path -> do
            r <- getApi api.files (["api", "module", "tree"] <> path)
            (path, r.status) @?= (path, 404)
            lookup "Content-Type" r.headers @?= Just "application/json"
            r.body @?= moduleNotFound
            assertNoStore r
        )
        [ [],
          [""],
          ["Nope"],
          -- Four components have a Main.
          ["Main"],
          ["pkg:lib:Nope"],
          ["pkg", "src", "Foo.hs"],
          ["scripts", "nope.hs"],
          ["..", "scripts", "Tool.hs"],
          -- An escaped / in a segment: not a path.
          ["scripts/Tool.hs"],
          ["scripts/build-docs.hs"]
        ]
      readIORef api.readCount >>= (@?= 0),
    testCase "module: generated, preprocessed, no source: nothing read" $ do
      api <- countingReads projectApi {workers = 0}
      mapM_
        ( \ref -> do
            r <- getApi api.files ["api", "module", "tree", ref]
            (ref, r.status) @?= (ref, 200)
        )
        ["Lexer", "pkg:test:spec:Main", "Gone", "Gen", "Linked", "pkg:exe:outside:Main"]
      readIORef api.readCount >>= (@?= 0),
    testCase "module: component settings reach the parser" $ do
      -- Workers parse other modules too: find each one by its text.
      seen <- newIORef []
      let api =
            projectApi
              { parse = \settings t -> do
                  atomicModifyIORef' seen (\xs -> ((t, settings) : xs, ()))
                  projectApi.parse settings t
              }
      snap <- either (const (assertFailure "not listed")) pure =<< treeSnapshot api
      got <-
        forM
          [ ("Foo", "pkg/src/Foo.hs"),
            ("Lit", "pkg/src/Lit.lhs"),
            ("Sig", "pkg/src/Sig.hsig"),
            ("Tool", "scripts/Tool.hs")
          ]
          $ \(ref, path) -> do
            r <- getApi api ["api", "module", "tree", ref]
            r.status @?= 200
            p <- maybe (assertFailure "bad path") pure (relPathFromBytes path)
            api.readEntry snap p EntryFile >>= \case
              Right (TextContent t) ->
                maybe (assertFailure ("not parsed: " <> show path)) pure
                  . lookup t
                  =<< readIORef seen
              other -> assertFailure (show other)
      map (\x -> (x.language, x.literate, x.kind)) got
        @?= [ (Haskell2010, NotLiterate, ModuleFile),
              (Haskell2010, BirdOrLatex, ModuleFile),
              (Haskell2010, NotLiterate, SignatureFile),
              -- A loose file: GHC2021 and nothing else.
              (GHC2021, NotLiterate, ModuleFile)
            ]
      map (.extensions) (take 1 got)
        @?= [ [ Extension "ExplicitLevelImports" True,
                Extension "PackageImports" True,
                Extension "NoSuchThing" True
              ]
            ]
      map (.extensions) (drop 3 got) @?= [[]],
    testCase "module: a loose module by path, and preprocessed by a pragma" $ do
      r1 <- getApi projectApi ["api", "module", "tree", "scripts", "build-docs.hs"]
      r1.status @?= 200
      assertHas "\"kind\":\"parsed\"" r1
      r2 <- getApi projectApi ["api", "module", "tree", "Tool"]
      assertHas "\"reason\":{\"kind\":\"preprocessed\",\"tool\":\"hspec-discover\"}" r2,
    testCase "module: gone from disk: 404; read error: 500, reason logged" $ do
      logged <- newIORef []
      let with e =
            projectApi
              { readEntry = \_ _ _ -> pure (Left e),
                logger = newLogger LevelInfo (\l -> modifyIORef' logged (<> [l]))
              }
          path = ["api", "module", "tree", "Foo"]
      gone <- getApi (with ReadGone) path
      gone.status @?= 404
      gone.body @?= moduleNotFound
      failed <- getApi (with (ReadFailed "Permission denied")) path
      failed.status @?= 500
      failed.body @?= "cannot read file"
      -- The worker logs it, for each module it reads.
      lines' <- readIORef logged
      assertBool (show lines') $
        "haskell-reviewer: cannot read pkg/src/Foo.hs: Permission denied" `elem` lines',
    testCase "module: gone after indexing: 404, not the old parse (B-2)" $ do
      -- Indexed with the file there; the route reads it gone, or a link.
      let link = Link LinkInfo {target = "x.hs", resolved = Nothing}
      forM_ [Left ReadGone, Right link] $ \now -> do
        let api = (indexed projectApi) {readEntry = \_ _ _ -> pure now}
        r <- getApi api ["api", "module", "tree", "Foo"]
        (r.status, r.body) @?= (404, moduleNotFound),
    testCase "module: blob not in the local repo: 200 not-local (D-359), logged" $ do
      logged <- newIORef []
      let api =
            projectApi
              { readEntry = \_ _ _ -> pure (Left (ReadMissing (ObjectId "ee"))),
                logger = newLogger LevelInfo (\l -> modifyIORef' logged (<> [l]))
              }
      r <- getApi api ["api", "module", "tree", "Foo"]
      r.status @?= 200
      lookup "Content-Type" r.headers @?= Just "application/cbor"
      v <- cborValue r.body
      let parse = case v of
            Aeson.Object o -> KeyMap.lookup "parse" o
            _ -> Nothing
      parse
        @?= Just
          ( Aeson.object
              [ "kind" Aeson..= ("text-only" :: Text),
                "reason" Aeson..= Aeson.object ["kind" Aeson..= ("not-local" :: Text)],
                "warnings" Aeson..= ([] :: [Text])
              ]
          )
      lines' <- readIORef logged
      assertBool (show lines') $
        "haskell-reviewer: cannot read pkg/src/Foo.hs: object ee is not in the local repo"
          `elem` lines',
    testCase "module: indexing crashed: 500" $ do
      let api = projectApi {parse = \_ _ -> ioError (userError "boom")}
      r <- getApi api ["api", "module", "tree", "Foo"]
      r.status @?= 500
      r.body @?= "cannot index module",
    testCase "module: a listed file that became a link or a submodule: 404" $ do
      let with c = projectApi {readEntry = \_ _ _ -> pure (Right c)}
          link = Link LinkInfo {target = "elsewhere.hs", resolved = Nothing}
          commit = CommitId "0123456789abcdef0123456789abcdef01234567"
      mapM_
        ( \c -> do
            r <- getApi (with c) ["api", "module", "tree", "Foo"]
            (show c, r.status) @?= (show c, 404)
        )
        [link, Submodule commit, NestedRepo],
    testCase "module: CBOR with a length, no-store" $ do
      r <- getApi projectApi ["api", "module", "tree", "Foo"]
      r.status @?= 200
      lookup "Content-Type" r.headers @?= Just "application/cbor"
      lookup "Content-Length" r.headers
        @?= Just (Char8.pack (show (LBS.length r.body)))
      assertNoStore r
  ]

-- | api/search (Note [Search route] in "HaskellReviewer.Server.Search").
-- The fixtures cover the bodies.
searchTests :: TestTree
searchTests =
  testGroup
    "search"
    [ testCase "nothing indexed: partial, modules only" $ do
        a <- searchOk searchApi {workers = 0} "?q=map"
        a.partial @?= True
        map (.kind) a.results @?= ["module", "module"],
      testCase "indexed: not partial, with names; JSON with a length, no-store" $ do
        r <- getApiQuery (indexed searchApi) searchPath "?q=map"
        r.status @?= 200
        lookup "Content-Type" r.headers @?= Just "application/json"
        lookup "Content-Length" r.headers
          @?= Just (Char8.pack (show (LBS.length r.body)))
        assertNoStore r
        a <- decodeOr r
        a.partial @?= False
        assertBool "no names" (any (\x -> x.kind == "decl") a.results)
        a.matches @?= length a.results,
      testCase "a + stays a +, encoded or not" $
        forM_ ["?q=%3C%2B%3E", "?q=<+>"] $ \q -> do
          a <- searchOk (indexed searchApi) q
          (q, a.query) @?= (q, "<+>")
          (q, map (.anchor) (take 1 a.results)) @?= (q, [Just "val:<+>"]),
      testCase "%20 is a space, and spaces don't count" $ do
        a <- searchOk (indexed searchApi) "?q=Data.Map.%20insert"
        a.query @?= "Data.Map. insert"
        map (.ref) a.results @?= ["Data.Map", "Data.IntMap"],
      testCase "the first q counts" $ do
        a <- searchOk (indexed searchApi) "?x=1&q=fmapIt&q=map"
        a.query @?= "fmapIt"
        map (.name) a.results @?= ["fmapIt"],
      testCase "no q, or a blank one: 200, no results" $
        forM_ ["", "?", "?q", "?q=", "?q=%20%09", "?x=map"] $ \q -> do
          a <- searchOk (indexed searchApi) q
          (q, a.matches, length a.results) @?= (q, 0, 0),
      testCase "128 code points is fine, 129 is a 400" $ do
        let encoded n = "?q=" <> mconcat (replicate n "%C3%A9")
        ok <- getApiQuery searchApi {workers = 0} searchPath (encoded 128)
        ok.status @?= 200
        r <- getApiQuery searchApi {workers = 0} searchPath (encoded 129)
        r.status @?= 400
        r.body @?= "query too long",
      testCase "not UTF-8: 400" $ do
        r <- getApiQuery searchApi {workers = 0} searchPath "?q=%FF"
        r.status @?= 400
        r.body @?= "bad query",
      testCase "every name hit is a declaration on its page" $ do
        let api = indexed pageApi
            queries = ["a", "e", "i", "o", "r", "t", "x", "y", "f", "S", "%3C"]
        hits <- concat <$> forM queries (\q -> (.results) <$> searchOk api ("?q=" <> q))
        let decls = [(h.ref, a) | h <- hits, Just a <- [h.anchor]]
        assertBool "a field" (any (("field:" `Text.isPrefixOf`) . snd) decls)
        ids <- forM (nub (map fst decls)) $ \ref -> do
          r <- getApi pageApi ["api", "module", "tree", ref]
          v <- cborValue r.body
          pure (ref, pageIds v)
        forM_ decls $ \(ref, a) ->
          assertBool (show (ref, a)) (a `elem` concat (lookup ref ids)),
      testCase "searches while workers run" $ do
        snap <- either (assertFailure . show) pure =<< treeSnapshot searchApi
        let api = searchApi {sides = BrowseSides (pure (Right snap)), workers = 0}
            queries =
              concat . replicate 10 $
                ["?q=map", "?q=a", "?q=Data.Map.insert", "?q=%3C%2B%3E"]
        answers <-
          -- Wait for the workers: cancelled, they would fail the rest.
          withAsync (indexAll searchApi snap) $ \workers -> do
            rs <- mapConcurrently (searchOk api) queries
            wait workers
            pure rs
        forM_ answers $ \a ->
          unless a.partial $
            assertBool (show a.query) (not (null a.results))
        done <- searchOk api "?q=map"
        done.partial @?= False
        assertBool "no names" (any (\x -> x.kind == "decl") done.results)
    ]
  where
    searchOk api q = do
      r <- getApiQuery api searchPath q
      (q, r.status) @?= (q, 200)
      decodeOr r
    decodeOr r = maybe (assertFailure (show r.body)) pure (decodeAnswer r.body)

searchPath :: [Text]
searchPath = ["api", "search", "tree"]

-- | The parts of a search answer the tests look at.
data Answer = Answer
  { query :: Text,
    partial :: Bool,
    matches :: Int,
    results :: [Found]
  }

-- | One result.
data Found = Found
  { kind :: Text,
    name :: Text,
    ref :: Text,
    -- | Names only.
    anchor :: Maybe Text
  }

decodeAnswer :: LBS.ByteString -> Maybe Answer
decodeAnswer = Aeson.decode >=> parseMaybe answer
  where
    answer = withObject "search" $ \o ->
      Answer
        <$> o .: "query"
        <*> o .: "partial"
        <*> o .: "matches"
        <*> (mapM found =<< (o .: "results" :: Parser [Aeson.Value]))
    found = withObject "result" $ \o ->
      Found <$> o .: "kind" <*> o .: "name" <*> o .: "ref" <*> o .:? "anchor"

-- | Every declaration id on a page (its JSON dump), as text: a field's
-- is rebuilt from the idParts table (Note [Handles] in
-- "HaskellReviewer.Server.Wire.Page").
pageIds :: Aeson.Value -> [Text]
pageIds page = go page
  where
    parts = case page of
      Aeson.Object o
        | Just (Aeson.Object p) <- KeyMap.lookup "parse" o,
          Just (Aeson.Array a) <- KeyMap.lookup "idParts" p ->
            Map.fromList (zip [0 :: Int ..] [t | Aeson.String t <- toList a])
      _ -> Map.empty
    go = \case
      Aeson.Object o ->
        maybe [] idText (KeyMap.lookup "id" o) <> concatMap go (KeyMap.elems o)
      Aeson.Array a -> concatMap go (toList a)
      _ -> []
    idText = \case
      Aeson.String t -> [t]
      Aeson.Object o
        | Just (Aeson.String n) <- KeyMap.lookup (Key.fromText "field") o,
          Just (Aeson.Number i) <- KeyMap.lookup "parent" o,
          Just p <- Map.lookup (round i) parts ->
            ["field:" <> p <> "." <> n]
      _ -> []

-- | gzip (Note [Compression] in "HaskellReviewer.Server.Router"). The
-- big text is built once, before the tests share it: Note [Shared values
-- in tests] in "HaskellReviewer.Core.PackageGlobTest".
gzipTests :: TestTree
gzipTests =
  withResource (evaluate (Text.replicate 2000 "main = pure ()\n")) (const (pure ())) $
    \getBig -> testGroup "gzip" (bigTests getBig)

bigTests :: IO Text -> [TestTree]
bigTests getBig =
  [ testCase "gzip: a big file view with Accept-Encoding: gzip" $ do
      bigFile <- bigFileApi
      plain <- getApi bigFile path
      lookup "Content-Encoding" plain.headers @?= Nothing
      lookup "Vary" plain.headers @?= Just "Accept-Encoding"
      r <- getApiWith [("Accept-Encoding", "gzip, deflate")] bigFile path
      r.status @?= 200
      lookup "Content-Type" r.headers @?= Just "application/cbor"
      lookup "Content-Encoding" r.headers @?= Just "gzip"
      lookup "Content-Length" r.headers @?= Nothing
      lookup "Vary" r.headers @?= Just "Accept-Encoding"
      assertNoStore r
      assertBool "gzip didn't make it smaller" (LBS.length r.body < LBS.length plain.body)
      GZip.decompress r.body @?= plain.body,
    testCase "gzip: JSON and the module page too" $
      forM_ [["api", "modules", "tree"], ["api", "module", "tree", "Foo"]] $ \p -> do
        plain <- getApi projectApi p
        r <- getApiWith [("Accept-Encoding", "gzip")] projectApi p
        (p, lookup "Content-Encoding" r.headers) @?= (p, Just "gzip")
        GZip.decompress r.body @?= plain.body,
    testCase "gzip: small bodies, plain-text errors and q=0 are left alone" $ do
      let check api p headers = do
            plain <- getApi api p
            r <- getApiWith headers api p
            (p, lookup "Content-Encoding" r.headers) @?= (p, Nothing)
            r.body @?= plain.body
            lookup "Content-Length" r.headers @?= lookup "Content-Length" plain.headers
          gzipOk = [("Accept-Encoding", "gzip")]
      bigFile <- bigFileApi
      check fixtureApi ["api", "file", "tree", "app", "Main.hs"] gzipOk
      check projectApi ["api", "module", "tree", "Nope"] gzipOk
      check bigFile ["api", "file", "tree", "nope"] gzipOk
      check bigFile path [("Accept-Encoding", "gzip;q=0")]
  ]
  where
    path = ["api", "file", "tree", "app", "Main.hs"]
    bigFileApi = do
      big <- getBig
      pure
        fixtureApi
          { readEntry = \_ _ _ -> pure (Right (TextContent big)),
            workers = 0
          }

-- | The CBOR warm-up must take every path of encodeFileView (Note
-- [Forced snapshot] in "HaskellReviewer.Server.Api"). A new kind of
-- FileContent makes the case below incomplete: add it to cborWarmUp.
warmUpTest :: TestTree
warmUpTest =
  testCase "the CBOR warm-up has every kind of file view" $
    sort (nub (map kind cborWarmUp))
      @?= ["binary", "link", "nested-repo", "submodule", "text", "too-large"]
  where
    kind :: FileContent -> String
    kind = \case
      TextContent _ -> "text"
      Binary _ -> "binary"
      TooLarge _ -> "too-large"
      Link _ -> "link"
      Submodule _ -> "submodule"
      NestedRepo -> "nested-repo"

-- | api/prefs (Note [Prefs route] in "HaskellReviewer.Server.Prefs").
-- Each test gets its own in-memory store.
prefsTests :: TestTree
prefsTests =
  testGroup
    "Prefs API"
    [ testCase "GET: the defaults, JSON with a length, no-store; no Origin needed" $ do
        r <- getApi fixtureApi prefsPath
        r.status @?= 200
        lookup "Content-Type" r.headers @?= Just "application/json"
        lookup "Content-Length" r.headers
          @?= Just (Char8.pack (show (LBS.length r.body)))
        assertNoStore r
        r.body @?= defaults,
      testCase "POST: 200 with every preference; GET sees it" $ do
        api <- withStore
        r <- post api dark
        r.status @?= 200
        lookup "Content-Type" r.headers @?= Just "application/json"
        r.body
          @?= "{\"theme\":\"dark\",\"exportedOnly\":false,\"sidebar\":\"auto\",\
              \\"singleKeyShortcuts\":true,\"changedOnly\":false,\
              \\"diffLayout\":\"unified\",\"sidebarHidden\":false,\
              \\"sidebarWidth\":18,\"diffFollowsFocus\":false}"
        r2 <- post api "{\"sidebar\":\"files\",\"exportedOnly\":true}"
        r2.body
          @?= "{\"theme\":\"dark\",\"exportedOnly\":true,\"sidebar\":\"files\",\
              \\"singleKeyShortcuts\":true,\"changedOnly\":false,\
              \\"diffLayout\":\"unified\",\"sidebarHidden\":false,\
              \\"sidebarWidth\":18,\"diffFollowsFocus\":false}"
        g <- getApi api prefsPath
        g.body @?= r2.body
        r3 <- post api "{\"singleKeyShortcuts\":false}"
        r3.body
          @?= "{\"theme\":\"dark\",\"exportedOnly\":true,\"sidebar\":\"files\",\
              \\"singleKeyShortcuts\":false,\"changedOnly\":false,\
              \\"diffLayout\":\"unified\",\"sidebarHidden\":false,\
              \\"sidebarWidth\":18,\"diffFollowsFocus\":false}"
        g3 <- getApi api prefsPath
        g3.body @?= r3.body
        r4 <- post api "{\"changedOnly\":true,\"diffLayout\":\"unified\"}"
        r4.body
          @?= "{\"theme\":\"dark\",\"exportedOnly\":true,\"sidebar\":\"files\",\
              \\"singleKeyShortcuts\":false,\"changedOnly\":true,\
              \\"diffLayout\":\"unified\",\"sidebarHidden\":false,\
              \\"sidebarWidth\":18,\"diffFollowsFocus\":false}"
        g4 <- getApi api prefsPath
        g4.body @?= r4.body
        r5 <- post api "{\"diffLayout\":\"split\"}"
        r5.body
          @?= "{\"theme\":\"dark\",\"exportedOnly\":true,\"sidebar\":\"files\",\
              \\"singleKeyShortcuts\":false,\"changedOnly\":true,\
              \\"diffLayout\":\"split\",\"sidebarHidden\":false,\
              \\"sidebarWidth\":18,\"diffFollowsFocus\":false}"
        g5 <- getApi api prefsPath
        g5.body @?= r5.body
        r6 <- post api "{\"sidebarHidden\":true}"
        r6.body
          @?= "{\"theme\":\"dark\",\"exportedOnly\":true,\"sidebar\":\"files\",\
              \\"singleKeyShortcuts\":false,\"changedOnly\":true,\
              \\"diffLayout\":\"split\",\"sidebarHidden\":true,\
              \\"sidebarWidth\":18,\"diffFollowsFocus\":false}"
        g6 <- getApi api prefsPath
        g6.body @?= r6.body
        r7 <- post api "{\"diffFollowsFocus\":true}"
        (r7.status, r7.body) @?= (400, "unknown preference \"diffFollowsFocus\"")
        g7 <- getApi api prefsPath
        g7.body @?= r6.body
        r8 <- post api "{\"sidebarWidth\":22.5}"
        r8.body
          @?= "{\"theme\":\"dark\",\"exportedOnly\":true,\"sidebar\":\"files\",\
              \\"singleKeyShortcuts\":false,\"changedOnly\":true,\
              \\"diffLayout\":\"split\",\"sidebarHidden\":true,\
              \\"sidebarWidth\":22.5,\"diffFollowsFocus\":false}"
        g8 <- getApi api prefsPath
        g8.body @?= r8.body,
      testCase "POST: bad bodies are 400, with the reason" $ do
        api <- withStore
        mapM_
          ( \(body, why) -> do
              r <- post api body
              (body, r.status, r.body) @?= (body, 400, why)
              lookup "Content-Type" r.headers @?= Just "text/plain; charset=utf-8"
          )
          [ ("", "the body is not JSON"),
            ("{\"theme\":", "the body is not JSON"),
            ("[]", "the body is not a JSON object"),
            ("{}", "no preference to set"),
            ("{\"font\":1}", "unknown preference \"font\""),
            ( "{\"theme\":\"blue\"}",
              "theme: expected one of \"system\", \"light\", \"dark\""
            ),
            ("{\"exportedOnly\":\"yes\"}", "exportedOnly: expected true or false"),
            ( "{\"singleKeyShortcuts\":\"off\"}",
              "singleKeyShortcuts: expected true or false"
            ),
            ("{\"changedOnly\":null}", "changedOnly: expected true or false"),
            ( "{\"diffLayout\":\"wide\"}",
              "diffLayout: expected one of \"unified\", \"split\""
            ),
            ("{\"sidebarHidden\":0}", "sidebarHidden: expected true or false"),
            ( "{\"sidebarWidth\":5}",
              "sidebarWidth: expected a number from 12 to 400"
            ),
            ( "{\"sidebarWidth\":\"wide\"}",
              "sidebarWidth: expected a number from 12 to 400"
            ),
            ( "{\"diffFollowsFocus\":\"on\"}",
              "unknown preference \"diffFollowsFocus\""
            )
          ]
        getApi api prefsPath >>= \r -> r.body @?= defaults,
      testCase "POST: not application/json is 415" $ do
        api <- withStore
        mapM_
          ( \headers -> do
              r <- sendApi "POST" (goodOrigin : headers) (Sized dark) api prefsPath
              (headers, r.status) @?= (headers, 415)
          )
          [[], [("Content-Type", "text/plain")], [("Content-Type", "application/jsonx")]]
        mapM_
          ( \ct -> do
              let headers = [goodOrigin, ("Content-Type", ct)]
              r <- sendApi "POST" headers (Sized dark) api prefsPath
              (ct, r.status) @?= (ct, 200)
          )
          ["application/json; charset=utf-8", "Application/JSON"],
      testCase "POST: a body over 4 KiB is 413, with a length or chunked" $ do
        api <- withStore
        let padded n = dark <> BS.replicate (n - BS.length dark) 32
            chunked cs = sendApi "POST" jsonHeaders (Chunked cs) api prefsPath
        BS.length (padded 4096) @?= 4096
        ok <- post api (padded 4096)
        ok.status @?= 200
        big <- post api (padded 4097)
        big.status @?= 413
        big.body @?= "the body is over 4 KiB"
        r1 <- chunked (replicate 5 (BS.replicate 1000 32))
        r1.status @?= 413
        r2 <- chunked ["{\"theme\":", "\"light\"}"]
        r2.status @?= 200,
      testCase "POST: a bad Origin is 403, before anything else" $ do
        api <- withStore
        let withOrigin o =
              ("Content-Type", "application/json") : [("Origin", x) | Just x <- [o]]
        mapM_
          ( \origin -> do
              let headers = withOrigin origin
              r <- sendApi "POST" headers (Sized dark) api prefsPath
              (origin, r.status, r.body) @?= (origin, 403, "forbidden: bad Origin header")
              -- An unknown path too: 403 before 404.
              r2 <- sendApi "POST" headers (Sized "{}") api ["nope"]
              (origin, r2.status) @?= (origin, 403)
          )
          [ Nothing,
            Just "null",
            Just "http://evil.com",
            Just "http://127.0.0.1:9999",
            Just "https://127.0.0.1:8080",
            Just "http://127.0.0.1:8080/",
            Just "http://[::1]:8080"
          ]
        -- Two Origin headers, even good ones: 403.
        let twice = goodOrigin : withOrigin (Just "http://127.0.0.1:8080")
        two <- sendApi "POST" twice (Sized dark) api prefsPath
        two.status @?= 403
        getApi api prefsPath >>= \r -> r.body @?= defaults
        mapM_
          ( \origin -> do
              r <- sendApi "POST" (withOrigin (Just origin)) (Sized dark) api prefsPath
              (origin, r.status) @?= (origin, 200)
          )
          ["http://localhost:8080", "HTTP://LocalHost:8080", "http://127.0.0.1:8080"],
      testCase "other methods: 405, Allow: GET, POST" $
        mapM_
          ( \method -> do
              r <- requestApi method fixtureApi prefsPath
              (method, r.status) @?= (method, 405)
              lookup "Allow" r.headers @?= Just "GET, POST"
          )
          ["HEAD", "PUT", "DELETE", "PATCH", "OPTIONS"],
      testCase "POST: a state dir we can't write is still 200, kept for the session" $
        withSystemTempDirectory "haskell-reviewer-api" $ \dir -> do
          let silent = newLogger LevelInfo (\_ -> pure ())
              perms w =
                Dir.setOwnerWritable w $
                  Dir.setOwnerSearchable True $
                    Dir.setOwnerReadable True Dir.emptyPermissions
          let path = dir </> "s" </> "ui.json"
          store <- newPrefsStore silent builtinDefaults (Right path)
          let api = fixtureApi {prefs = pure store, workers = 0}
          flip finally (Dir.setPermissions dir (perms True)) $ do
            Dir.setPermissions dir (perms False)
            now <- Dir.getPermissions dir
            -- Root can write anyway: nothing to test then.
            unless (Dir.writable now) $ do
              r <- post api dark
              r.status @?= 200
              r.body
                @?= "{\"theme\":\"dark\",\"exportedOnly\":false,\"sidebar\":\"auto\",\
                    \\"singleKeyShortcuts\":true,\"changedOnly\":false,\
                    \\"diffLayout\":\"unified\",\"sidebarHidden\":false,\
                    \\"sidebarWidth\":18,\"diffFollowsFocus\":false}"
              g <- getApi api prefsPath
              g.body @?= r.body
    ]
  where
    prefsPath = ["api", "prefs"]
    dark = "{\"theme\":\"dark\"}"
    jsonHeaders :: [Header]
    jsonHeaders = [goodOrigin, ("Content-Type", "application/json")]
    post api body = sendApi "POST" jsonHeaders (Sized body) api prefsPath
    defaults =
      "{\"theme\":\"system\",\"exportedOnly\":false,\"sidebar\":\"auto\",\
      \\"singleKeyShortcuts\":true,\"changedOnly\":false,\"diffLayout\":\"unified\",\
      \\"sidebarHidden\":false,\"sidebarWidth\":18,\
      \\"diffFollowsFocus\":false}"
    -- One store for all the requests of a test.
    withStore = do
      let silent = newLogger LevelInfo (\_ -> pure ())
      store <- newPrefsStore silent builtinDefaults (Left HomeUnset)
      pure fixtureApi {prefs = pure store, workers = 0}

-- | The 404 body of the module route.
moduleNotFound :: LBS.ByteString
moduleNotFound = "{\"generation\":1,\"kind\":\"not-found\",\"what\":\"module\"}"

-- | An API that counts its reads.
data Counting = Counting
  { files :: TestApi,
    readCount :: IORef Int
  }

countingReads :: TestApi -> IO Counting
countingReads api = do
  count <- newIORef 0
  pure
    Counting
      { files =
          api
            { readEntry = \s p k -> do
                modifyIORef' count (+ 1)
                api.readEntry s p k
            },
        readCount = count
      }

-- | The body has this, as JSON (a CBOR body through 'cborToJson').
assertHas :: BS.ByteString -> ApiResult -> Assertion
assertHas part r = do
  body <- case lookup "Content-Type" r.headers of
    Just "application/cbor" -> either (assertFailure . show) pure (cborToJson r.body)
    _ -> pure r.body
  assertBool (show body) (part `BS.isInfixOf` LBS.toStrict body)

assertNoStore :: ApiResult -> Assertion
assertNoStore r = [v | (n, v) <- r.headers, n == "Cache-Control"] @?= ["no-store"]
