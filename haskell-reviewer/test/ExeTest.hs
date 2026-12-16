-- | Tests that run the real binary.
--
-- A normal run serves until a signal, so those tests start the binary,
-- wait for the URL line on stderr, poke it, and stop it with a signal.
-- Every run passes --no-open, except the tests of the opener, which
-- control PATH. Every run gets its own XDG dirs: Note [Isolated runs].
module ExeTest (tests) where

import Codec.Compression.GZip qualified as GZip
import Control.Concurrent (threadDelay)
import Control.Exception
  ( IOException,
    SomeAsyncException,
    bracket,
    finally,
    fromException,
    throwIO,
    try,
  )
import Control.Monad (forM_, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LChar8
import Data.Char (isDigit, toLower)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (isNothing)
import Data.Text qualified as Text
import GHC.Clock (getMonotonicTime)
import HaskellReviewer.App.Version (toolVersion)
import HaskellReviewer.Effects.Browser (openerName)
import HaskellReviewer.Server.CborJson (cborToJson, renderCborJsonError)
import Network.Socket qualified as Socket
import Network.Socket.ByteString qualified as Socket.BS
import Numeric qualified
import System.Directory qualified as Dir
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, hGetContents', hGetLine, hIsEOF, hReady, readFile')
import System.IO.Temp
  ( createTempDirectory,
    getCanonicalTemporaryDirectory,
    withSystemTempDirectory,
  )
import System.Info qualified
import System.Posix.Process (getProcessID)
import System.Posix.Resource
  ( Resource (ResourceOpenFiles),
    ResourceLimit (..),
    ResourceLimits (..),
    getResourceLimit,
  )
import System.Posix.Signals (Signal, sigINT, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (ProcessID)
import System.Process
  ( CmdSpec (..),
    CreateProcess (..),
    ProcessHandle,
    StdStream (CreatePipe),
    createProcess,
    getPid,
    getProcessExitCode,
    proc,
    readCreateProcessWithExitCode,
    readProcessWithExitCode,
    waitForProcess,
  )
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.ExpectedFailure (ignoreTestBecause)
import Test.Tasty.HUnit
  ( Assertion,
    assertBool,
    assertFailure,
    testCase,
    testCaseInfo,
    (@?=),
  )
import TestSupport
  ( assertFds,
    assertNoMarker,
    baselineFds,
    fixtureRepo,
    git,
    gitOut,
    listFdsTo,
    snapshotDir,
    withCanonicalTemp,
    writeScript,
  )

tests :: TestTree
tests =
  testGroup
    "Executable"
    [ quickExitTests,
      serverTests,
      filesTests,
      gitTests,
      diffTests,
      signalTests,
      openerTests,
      prefsTests
    ]

{- Note [Isolated runs]

D-202. The binary reads $XDG_CONFIG_HOME/haskell-reviewer/config.toml
and writes $XDG_STATE_HOME/haskell-reviewer/ui.json. A test must never
touch the user's own. So every run gets fresh, empty XDG dirs (temp,
removed after), set last, over whatever env the test passed. Tests of
the config and of ui.json pick their own dirs ('runExeXdg',
'withServerXdg').
-}

-- * Config and preferences

prefsTests :: TestTree
prefsTests =
  testGroup
    "Prefs (exe)"
    [ testCase "bad config: a warning with line:col before the URL" $
        withTemp $ \dir -> withFreshXdg $ \xdg -> do
          let config = xdg.configHome </> "haskell-reviewer" </> "config.toml"
          Dir.createDirectoryIfMissing True (takeDirectory config)
          writeFile
            config
            "[ui]\ntheme = 1\nsidebar = \"files\"\nsingle-key-shortcuts = false\n\
            \changed-only = true\ndiff-layout = \"split\"\ndiff-follows-focus = true\n\
            \sidebar-width = 30\n"
          withServerXdg xdg id [dir] $ \server -> do
            seen <- readIORef server.seen
            seen
              @?= [ "haskell-reviewer: "
                      <> config
                      <> ":2:9: ui.theme: expected a string, got an integer",
                    "haskell-reviewer: serving at " <> server.url
                  ]
            r <- getPath server "api/prefs"
            r.body
              @?= "{\"theme\":\"system\",\"exportedOnly\":false,\"sidebar\":\"files\",\
                  \\"singleKeyShortcuts\":false,\"changedOnly\":true,\
                  \\"diffLayout\":\"split\",\"sidebarHidden\":false,\
                  \\"sidebarWidth\":30,\"diffFollowsFocus\":true}",
      testCase "--verbose: which config and ui.json" $
        withTemp $ \dir -> withFreshXdg $ \xdg ->
          withServerXdg xdg id ["--verbose", dir] $ \server -> do
            seen <- readIORef server.seen
            let config = xdg.configHome </> "haskell-reviewer" </> "config.toml"
                state = xdg.stateHome </> "haskell-reviewer" </> "ui.json"
            assertBool (show seen) (("config: " <> config <> " (not found)") `elem` seen)
            assertBool (show seen) (("prefs: " <> state) `elem` seen),
      testCase "POST writes ui.json; a restart reads it" $
        withTemp $ \dir -> withFreshXdg $ \xdg -> do
          let state = xdg.stateHome </> "haskell-reviewer" </> "ui.json"
          withServerXdg xdg id [dir] $ \server -> do
            r <- postPrefs server "{\"theme\":\"dark\"}"
            r.status @?= 200
            r.body
              @?= "{\"theme\":\"dark\",\"exportedOnly\":false,\"sidebar\":\"auto\",\
                  \\"singleKeyShortcuts\":true,\"changedOnly\":false,\
                  \\"diffLayout\":\"unified\",\"sidebarHidden\":false,\
                  \\"sidebarWidth\":18,\"diffFollowsFocus\":false}"
            readFile' state >>= (@?= "{\"version\":1,\"theme\":\"dark\"}\n")
          withServerXdg xdg id [dir] $ \server -> do
            r <- getPath server "api/prefs"
            r.body
              @?= "{\"theme\":\"dark\",\"exportedOnly\":false,\"sidebar\":\"auto\",\
                  \\"singleKeyShortcuts\":true,\"changedOnly\":false,\
                  \\"diffLayout\":\"unified\",\"sidebarHidden\":false,\
                  \\"sidebarWidth\":18,\"diffFollowsFocus\":false}",
      testCase "read-only state dir, unreadable config dir: works, one line each" $
        withTemp $ \dir -> withFreshXdg $ \xdg -> do
          Dir.createDirectory xdg.configHome
          Dir.createDirectory xdg.stateHome
          let perms w =
                Dir.setOwnerWritable w $
                  Dir.setOwnerSearchable w $
                    Dir.setOwnerReadable True Dir.emptyPermissions
              unreadable = Dir.setOwnerSearchable False Dir.emptyPermissions
              restore = do
                Dir.setPermissions xdg.configHome (perms True)
                Dir.setPermissions xdg.stateHome (perms True)
          flip finally restore $ do
            Dir.setPermissions xdg.configHome unreadable
            Dir.setPermissions xdg.stateHome (Dir.setOwnerSearchable True (perms False))
            now <- Dir.getPermissions xdg.stateHome
            -- Root can write anyway: nothing to test then.
            unless (Dir.writable now) $
              withServerXdg xdg id [dir] $ \server -> do
                r1 <- postPrefs server "{\"theme\":\"dark\"}"
                r1.status @?= 200
                r2 <- postPrefs server "{\"exportedOnly\":true}"
                r2.status @?= 200
                r2.body
                  @?= "{\"theme\":\"dark\",\"exportedOnly\":true,\"sidebar\":\"auto\",\
                      \\"singleKeyShortcuts\":true,\"changedOnly\":false,\
                      \\"diffLayout\":\"unified\",\"sidebarHidden\":false,\
                      \\"sidebarWidth\":18,\"diffFollowsFocus\":false}"
                g <- getPath server "api/prefs"
                g.body @?= r2.body
                -- Logged before the first answer: on stderr by now.
                waitForLine server ("preferences won't be remembered" `isInfixOf`)
                rest <- readReady server.stderr
                seen <- readIORef server.seen
                let ls = seen <> rest
                    count p = length (filter p ls)
                let prefsLines = count ("won't be remembered" `isInfixOf`)
                    configLines = count ("config.toml" `isInfixOf`)
                (prefsLines, configLines)
                  @?= (1, 1)
                Dir.listDirectory xdg.stateHome >>= (@?= []),
      testCase "POST from another origin: 403, nothing written" $
        withTemp $ \dir -> withFreshXdg $ \xdg ->
          withServerXdg xdg id [dir] $ \server -> do
            let path = tokenPath server <> "api/prefs"
                body = "{\"theme\":\"dark\"}"
                extra =
                  "Origin: http://evil.com\r\nContent-Type: application/json\r\n\
                  \Content-Length: "
                    <> Char8.pack (show (BS.length body))
                    <> "\r\n"
            let req = requestBytes "POST" (goodHost server) path extra <> body
            r <- rawHttp server.port req
            r.status @?= 403
            Dir.doesDirectoryExist xdg.stateHome >>= (@?= False)
    ]

-- | POST a JSON body to api/prefs, from our own page's origin.
postPrefs :: Server -> ByteString -> IO HttpResponse
postPrefs server body =
  rawHttp server.port (requestBytes "POST" (goodHost server) path extra <> body)
  where
    path = tokenPath server <> "api/prefs"
    extra =
      "Origin: http://127.0.0.1:"
        <> Char8.pack (show server.port)
        <> "\r\nContent-Type: application/json\r\nContent-Length: "
        <> Char8.pack (show (BS.length body))
        <> "\r\n"

-- | The server's own Origin, as a browser sends it.
ourOrigin :: Server -> ByteString
ourOrigin server = "http://127.0.0.1:" <> Char8.pack (show server.port)

-- | POST api/reload with body {}, from this origin.
reloadRequest :: Server -> ByteString -> ByteString
reloadRequest server origin =
  requestBytes "POST" (goodHost server) (tokenPath server <> "api/reload") extra <> "{}"
  where
    extra =
      "Origin: "
        <> origin
        <> "\r\nContent-Type: application/json\r\nContent-Length: 2\r\n"

-- * Runs that exit at once

quickExitTests :: TestTree
quickExitTests =
  testGroup
    "quick exit"
    [ testCase "--help: exit 0, flags on stderr" $ do
        (code, err) <- runExe ["--help"]
        code @?= ExitSuccess
        assertContains "--port" err
        assertContains "--diff REVSPEC" err
        assertContains "working tree" (unwords (words err)),
      testCase "--version: exit 0, same version as the library" $ do
        (code, err) <- runExe ["--version"]
        code @?= ExitSuccess
        -- Catches a stale binary on PATH.
        assertContains ("haskell-reviewer " <> Text.unpack toolVersion) err
        assertContains "Haskell parser: GHC 9.14.1" err,
      testCase "--bogus: exit 2" $ do
        (code, _) <- runExe ["--bogus"]
        code @?= ExitFailure 2,
      testCase "--port abc: exit 2" $ do
        (code, _) <- runExe ["--port", "abc"]
        code @?= ExitFailure 2,
      testCase "missing ROOT: exit 2" $ do
        (code, err) <- runExe ["/no/such/dir"]
        code @?= ExitFailure 2
        assertContains "ROOT does not exist" err,
      testCase "file as ROOT: exit 2" $
        withTemp $ \dir -> do
          let file = dir </> "file"
          writeFile file ""
          (code, err) <- runExe [file]
          code @?= ExitFailure 2
          assertContains "ROOT is not a directory" err,
      testCase "unreadable ROOT: exit 2" $
        withTemp $ \dir -> do
          let sub = dir </> "locked"
              -- Give the rights back, so the temp dir can be removed.
              unlock =
                Dir.setPermissions sub $
                  Dir.setOwnerReadable True $
                    Dir.setOwnerWritable True $
                      Dir.setOwnerSearchable True Dir.emptyPermissions
          Dir.createDirectory sub
          flip finally unlock $ do
            Dir.setPermissions sub Dir.emptyPermissions
            perms <- Dir.getPermissions sub
            -- Root can read anything: nothing to test then.
            unless (Dir.readable perms) $ do
              (code, err) <- runExe [sub]
              code @?= ExitFailure 2
              assertContains "cannot read ROOT" err,
      testCase "--trace-file in a missing dir: exit 2" $
        withTemp $ \dir -> do
          (code, err) <- runExe ["--trace-file", dir </> "missing" </> "t.jsonl", dir]
          code @?= ExitFailure 2
          assertContains "cannot open trace file" err,
      testCase "non-ASCII ROOT with LC_ALL=C: exit 2, not 1" $ do
        -- "dïr" as raw UTF-8 bytes (C3 AF), written as GHC's escapes for
        -- undecodable bytes, so the test works whatever our own locale is.
        -- The binary prints them as U+FFFD.
        let root = "/no/such/d\xDCC3\xDCAFr"
        env <- getEnvironment
        let cEnv = ("LC_ALL", "C") : filter ((/= "LC_ALL") . fst) env
        (code, err) <- runExeWith (\p -> p {env = Just cEnv}) [root]
        code @?= ExitFailure 2
        assertContains "ROOT does not exist: /no/such/d" err,
      testCase "busy --port: exit 2" $
        withTemp $ \dir ->
          bracket busySocket Socket.close $ \s -> do
            port <- show <$> Socket.socketPort s
            (code, err) <- runExe ["--no-open", "--port", port, dir]
            code @?= ExitFailure 2
            assertContains
              ("haskell-reviewer: cannot listen on 127.0.0.1:" <> port <> ": ")
              err
    ]

-- * HTTP

serverTests :: TestTree
serverTests =
  testGroup
    "server"
    [ testCaseInfo "start-up: URL printed and accepting connections" $
        withTemp $ \dir -> do
          t0 <- getMonotonicTime
          withServer id [dir] $ \server -> do
            -- Connected means accepting: the URL line comes after listen.
            r <- httpGet server (goodHost server) (tokenPath server)
            t1 <- getMonotonicTime
            r.status @?= 200
            let ms = round ((t1 - t0) * 1000) :: Int
            -- The target is checked by eye (and by benchmarks later):
            -- test machines are too noisy for a hard limit. Only a hang
            -- fails.
            assertBool ("start-up took " <> show ms <> " ms") (ms < 5000)
            pure ("URL + accepting in " <> show ms <> " ms (target < 300 ms)"),
      testCase "right token: 200 with the security headers" $
        withTemp $ \dir -> withServer id [dir] $ \server -> do
          r <- httpGet server (goodHost server) (tokenPath server)
          r.status @?= 200
          lookup "content-type" r.headers @?= Just "text/html; charset=utf-8"
          assertSecurityHeaders r,
      testCase "an asset of the shell: 200, cached as immutable" $
        withTemp $ \dir -> withServer id [dir] $ \server -> do
          shell <- httpGet server (goodHost server) (tokenPath server)
          let prefix = Char8.pack (tokenPath server <> "assets/")
              (_, rest) = BS.breakSubstring prefix shell.body
              path = Char8.unpack (Char8.takeWhile (/= '"') rest)
          assertBool "no asset ref in the shell" (not (BS.null rest))
          r <- httpGet server (goodHost server) path
          r.status @?= 200
          lookup "cache-control" r.headers
            @?= Just "private, max-age=31536000, immutable"
          lookup "x-content-type-options" r.headers @?= Just "nosniff"
          lookup "content-length" r.headers
            @?= Just (Char8.pack (show (BS.length r.body)))
          h <- httpRequest server "HEAD" (goodHost server) path
          lookup "content-length" h.headers @?= lookup "content-length" r.headers
          h.body @?= "",
      testCase "localhost Host: 200" $
        withTemp $ \dir -> withServer id [dir] $ \server -> do
          r <- httpGet server (Just ("localhost:" <> show server.port)) (tokenPath server)
          r.status @?= 200,
      testCase "HEAD: 200, no body" $
        withTemp $ \dir -> withServer id [dir] $ \server -> do
          r <- httpRequest server "HEAD" (goodHost server) (tokenPath server)
          r.status @?= 200
          r.body @?= "",
      testCase "no token, wrong token, wrong length: 404" $
        withTemp $ \dir -> withServer id [dir] $ \server -> do
          let wrong = map (\c -> if c == 'A' then 'B' else 'A') server.token
          mapM_
            ( \path -> do
                r <- httpGet server (goodHost server) path
                (path, r.status) @?= (path, 404)
                r.body @?= "not found"
                assertSecurityHeaders r
            )
            [ "/",
              "/" <> wrong <> "/",
              "/" <> take 31 server.token <> "/",
              "/" <> server.token <> "A/",
              "/" <> server.token <> "/nope"
            ],
      testCase "bad Host, missing Host, other port: 403" $
        withTemp $ \dir -> withServer id [dir] $ \server -> do
          let other = show (if server.port == 65535 then 1 else server.port + 1)
          mapM_
            ( \host -> do
                r <- httpGet server host (tokenPath server)
                (host, r.status) @?= (host, 403)
                assertSecurityHeaders r
            )
            [ Just ("evil.com:" <> show server.port),
              Nothing,
              Just ("127.0.0.1:" <> other),
              Just "127.0.0.1"
            ],
      testCase "event stream: headers and hello within 5 s" $
        withTemp $ \dir -> withServer id [dir] $ \server -> do
          -- No Connection: close, like a browser. The stream never ends,
          -- so read only up to the first event.
          let req =
                "GET "
                  <> Char8.pack (tokenPath server)
                  <> "api/events HTTP/1.1\r\nHost: 127.0.0.1:"
                  <> Char8.pack (show server.port)
                  <> "\r\n\r\n"
          -- Up to the end of the first chunk. The indexing event may
          -- come in the same read: cut it off.
          let end = "data: {}\n\n\r\n"
          bytes <- rawHttpUntil server.port req end
          let firstChunk = fst (BS.breakSubstring end bytes) <> end
          -- Add the last chunk, so the body parses.
          case parseResponse (firstChunk <> "0\r\n\r\n") of
            Nothing -> assertFailure ("bad HTTP answer: " <> show bytes)
            Just r -> do
              r.status @?= 200
              lookup "content-type" r.headers @?= Just "text/event-stream"
              lookup "transfer-encoding" r.headers @?= Just "chunked"
              assertSecurityHeaders r
              r.body @?= "id: 1\nevent: hello\ndata: {}\n\n",
      testCase "warp's own error response has the security headers" $
        withTemp $ \dir -> withServer id [dir] $ \server -> do
          -- Headers over warp's 50 KiB limit: warp answers by itself.
          -- Exactly one byte over, no line end: warp reads all we send
          -- before it answers. Unread bytes would make the kernel reset
          -- the connection on close, and the reset can beat the answer
          -- (see Note [Loopback MSS]). Depends on warp's default limit
          -- (settingsMaxTotalHeaderLength, 50 KiB): if it changes,
          -- change the size here.
          let start =
                Char8.pack
                  ( "GET "
                      <> tokenPath server
                      <> " HTTP/1.1\r\nHost: 127.0.0.1:"
                      <> show server.port
                      <> "\r\nX-Big: "
                  )
              huge = start <> BS.replicate (50 * 1024 + 1 - BS.length start) 97
          r <- rawHttp server.port huge
          r.status @?= 400
          assertSecurityHeaders r
    ]

-- * File routes

filesTests :: TestTree
filesTests =
  testGroup
    "files"
    [ testCase "path escapes and unlisted files: 404, no-store, nosniff" $
        withCanonicalTemp $ \dir -> do
          git dir ["init", "-q"]
          writeFile (dir </> ".gitignore") ".env\n"
          writeFile (dir </> ".env") "SECRET=1\n"
          Dir.createDirectory (dir </> "a")
          writeFile (dir </> "a" </> "b") "b\n"
          withServer id [dir] $ \server -> do
            let base = tokenPath server <> "api/file/tree/"
            ok <- httpGet server (goodHost server) (base <> "a/b")
            ok.status @?= 200
            mapM_
              ( \path -> do
                  r <- httpGet server (goodHost server) (base <> path)
                  (path, r.status) @?= (path, 404)
                  r.body @?= "not found"
                  assertSecurityHeaders r
              )
              [ "..%2F..%2Fetc%2Fpasswd",
                "../../etc/passwd",
                "%2e%2e/%2e%2e/etc/passwd",
                "a/%2e%2e/a/b",
                "a%2Fb",
                "a%00b",
                "a/b%00",
                "/etc/passwd",
                "a//b",
                "a/b/",
                "a",
                "",
                "not/listed",
                ".env",
                ".git/config"
              ],
      testCase "a <script> file: CBOR text, nosniff" $
        withCanonicalTemp $ \dir -> do
          writeFile (dir </> "x.html") "<script>alert(1)</script>\n"
          withServer id [dir] $ \server -> do
            r <- getPath server "api/file/tree/x.html"
            r.status @?= 200
            lookup "content-type" r.headers @?= Just "application/cbor"
            cborToJson (LBS.fromStrict r.body)
              @?= Right
                "{\"generation\":1,\"kind\":\"text\",\
                \\"text\":\"<script>alert(1)</script>\\n\",\"filtered\":false}"
            assertSecurityHeaders r,
      testCase "gzip: a big file is gzipped, the event stream never" $
        withCanonicalTemp $ \dir -> do
          writeFile (dir </> "Big.hs") (concat (replicate 2000 "main = pure ()\n"))
          withServer id [dir] $ \server -> do
            let gzipOk = "Accept-Encoding: gzip\r\n"
                get p =
                  rawHttp server.port (requestBytes "GET" (goodHost server) p gzipOk)
            r <- get (tokenPath server <> "api/file/tree/Big.hs")
            r.status @?= 200
            lookup "content-encoding" r.headers @?= Just "gzip"
            lookup "transfer-encoding" r.headers @?= Just "chunked"
            lookup "vary" r.headers @?= Just "Accept-Encoding"
            assertSecurityHeaders r
            case cborToJson (GZip.decompress (LBS.fromStrict r.body)) of
              Left e -> assertFailure (Text.unpack (renderCborJsonError e))
              Right j -> assertContains "\"kind\":\"text\"" (LChar8.unpack j)
            -- No Connection: close: the stream never ends.
            let events =
                  "GET "
                    <> Char8.pack (tokenPath server)
                    <> "api/events HTTP/1.1\r\nHost: 127.0.0.1:"
                    <> Char8.pack (show server.port)
                    <> "\r\n"
                    <> gzipOk
                    <> "\r\n"
            bytes <- rawHttpUntil server.port events "data: {}\n\n"
            let (head', _) = BS.breakSubstring "\r\n\r\n" bytes
            assertBool (show head') (not ("gzip" `BS.isInfixOf` head'))
            assertContains "id: 1\nevent: hello\n" (Char8.unpack bytes),
      testCase "file list: ignored files are not in it" $
        withCanonicalTemp $ \dir -> do
          git dir ["init", "-q"]
          writeFile (dir </> ".gitignore") ".env\n"
          writeFile (dir </> ".env") ""
          writeFile (dir </> "a.hs") ""
          withServer id [dir] $ \server -> do
            r <- getPath server "api/files/tree"
            r.status @?= 200
            r.body
              @?= "{\"generation\":1,\"source\":\"git\",\"entries\":[\
                  \{\"path\":\".gitignore\",\"kind\":\"file\"},\
                  \{\"path\":\"a.hs\",\"kind\":\"file\"}],\
                  \\"skippedNames\":0,\"truncated\":false}",
      testCase "reload: a new file, POST from our origin, generation 2" $
        withCanonicalTemp $ \dir -> do
          git dir ["init", "-q"]
          writeFile (dir </> "a.hs") ""
          withServer id [dir] $ \server -> do
            before <- getPath server "api/files/tree"
            let first = "{\"generation\":1,"
            assertBool (show before.body) (first `BS.isPrefixOf` before.body)
            writeFile (dir </> "b.hs") ""
            evil <- rawHttp server.port (reloadRequest server "http://evil.com")
            evil.status @?= 403
            r <- rawHttp server.port (reloadRequest server (ourOrigin server))
            (r.status, r.body) @?= (200, "{\"generation\":2}")
            after <- getPath server "api/files/tree"
            after.body
              @?= "{\"generation\":2,\"source\":\"git\",\"entries\":[\
                  \{\"path\":\"a.hs\",\"kind\":\"file\"},\
                  \{\"path\":\"b.hs\",\"kind\":\"file\"}],\
                  \\"skippedNames\":0,\"truncated\":false}",
      testCase "module tree: stack.yaml only gives the stack notice" $
        withCanonicalTemp $ \dir -> do
          writeFile (dir </> "stack.yaml") "resolver: lts-22.0\n"
          writeFile (dir </> "Foo.hs") "module Foo where\n"
          withServer id [dir] $ \server -> do
            r <- getPath server "api/modules/tree"
            r.status @?= 200
            r.body
              @?= "{\"generation\":1,\
                  \\"notices\":[{\"kind\":\"stack\"},{\"kind\":\"implicit\"}],\
                  \\"packages\":[],\"broken\":[],\
                  \\"other\":[{\"kind\":\"module\",\"path\":\"Foo.hs\",\
                  \\"name\":\"Foo\",\"id\":\"Foo.hs\",\"ref\":\"Foo\",\
                  \\"change\":null,\"settingsChanged\":false}],\
                  \\"warnings\":[]}",
      testCase "module: a CBOR page, gzipped too; a symlink is never read" $
        withCanonicalTemp $ \dir -> do
          writeFile (dir </> "Foo.hs") "module Foo (x) where\nx = 1\n"
          writeFile (dir </> "secret.txt") "module Secret where\n"
          Dir.createFileLink "secret.txt" (dir </> "Bar.hs")
          withServer id [dir] $ \server -> do
            r <- getPath server "api/module/tree/Foo"
            r.status @?= 200
            lookup "content-type" r.headers @?= Just "application/cbor"
            let asJson bytes = case cborToJson bytes of
                  Left e -> assertFailure (Text.unpack (renderCborJsonError e))
                  Right j -> pure (LChar8.unpack j)
            j <- asJson (LBS.fromStrict r.body)
            assertContains "\"kind\":\"parsed\"" j
            assertContains "\"occ\":\"x\"" j
            assertContains
              "\"source\":[{\"span\":[2,1,2,6],\"role\":\"body\",\"text\":\"x = 1\"}]"
              j
            z <-
              rawHttp
                server.port
                ( requestBytes
                    "GET"
                    (goodHost server)
                    (tokenPath server <> "api/module/tree/Foo")
                    "Accept-Encoding: gzip\r\n"
                )
            lookup "content-encoding" z.headers @?= Just "gzip"
            jz <- asJson (GZip.decompress (LBS.fromStrict z.body))
            jz @?= j
            -- Symlinks are only in the file tree: not a module.
            gone <- getPath server "api/module/tree/Bar"
            gone.status @?= 404,
      testCase "indexing: done line, progress endpoint, indexing event" $
        withCanonicalTemp $ \dir -> do
          writeFile (dir </> "Foo.hs") "module Foo (x) where\nx = 1\n"
          writeFile (dir </> "Bar.hs") "module Bar where\n"
          withServer id ["--verbose", dir] $ \server -> do
            let doneLine = "indexing: done, 2 modules (2 ready, 0 failed, 0 text only)"
            waitForLine server (doneLine `isPrefixOf`)
            let done =
                  "{\"generation\":1,\"side\":\"tree\",\
                  \\"total\":2,\"ready\":2,\"failed\":0}"
            r <- getPath server "api/indexing/tree"
            r.status @?= 200
            r.body @?= done
            -- Browse mode has no base or head side.
            noBase <- getPath server "api/files/base"
            noBase.status @?= 404
            noHead <- getPath server "api/indexing/head"
            noHead.status @?= 404
            session <- getPath server "api/session"
            session.status @?= 200
            session.body @?= "{\"mode\":\"browse\"}"
            let req =
                  "GET "
                    <> Char8.pack (tokenPath server)
                    <> "api/events HTTP/1.1\r\nHost: 127.0.0.1:"
                    <> Char8.pack (show server.port)
                    <> "\r\n\r\n"
            bytes <- rawHttpUntil server.port req ("data: " <> done)
            assertContains "id: 2\nevent: indexing\n" (Char8.unpack bytes)
    ]

-- * git

gitTests :: TestTree
gitTests =
  testGroup
    "git"
    [ testCase "git planted in ROOT, only one on PATH: not run, from disk" $
        withCanonicalTemp $ \dir -> do
          let marker = dir </> "marker"
              root = dir </> "root"
          Dir.createDirectoryIfMissing True (root </> "bin")
          plantGit (root </> "bin") marker
          env <- envWith [("PATH", root </> "bin")] []
          withServer (withEnv env) [root] $ \server -> do
            r <- getPath server "api/files/tree"
            assertContains "\"source\":\"disk\"" (Char8.unpack r.body)
          assertNoMarker marker,
      testCase "git planted in ROOT, real git after it: real one used" $
        withCanonicalTemp $ \dir -> do
          let marker = dir </> "marker"
              root = dir </> "root"
          Dir.createDirectoryIfMissing True (root </> "bin")
          git root ["init", "-q"]
          plantGit (root </> "bin") marker
          gitDir <- realGitDir
          env <- envWith [("PATH", root </> "bin" <> ":" <> gitDir)] []
          withServer (withEnv env) [root] $ \server -> do
            r <- getPath server "api/files/tree"
            assertContains "\"source\":\"git\"" (Char8.unpack r.body)
          assertNoMarker marker,
      testCase "git too old: exit 2" $
        withCanonicalTemp $ \dir -> do
          let bin = dir </> "bin"
          Dir.createDirectory bin
          exe <- writeScript bin "git" ["echo 'git version 2.43.0'"]
          env <- envWith [("PATH", bin)] []
          Dir.createDirectory (dir </> "root")
          (code, err) <- runExeWith (withEnv env) ["--no-open", dir </> "root"]
          code @?= ExitFailure 2
          assertContains
            ( "haskell-reviewer: git at "
                <> exe
                <> " is version 2.43.0; need 2.44.1 or newer"
            )
            err,
      testCase "git version unreadable: exit 2" $
        withCanonicalTemp $ \dir -> do
          let bin = dir </> "bin"
          Dir.createDirectory bin
          exe <- writeScript bin "git" ["echo 'not git'"]
          env <- envWith [("PATH", bin)] []
          Dir.createDirectory (dir </> "root")
          (code, err) <- runExeWith (withEnv env) ["--no-open", dir </> "root"]
          code @?= ExitFailure 2
          assertContains
            ("haskell-reviewer: cannot read the version of git at " <> exe <> ": not git")
            err,
      testCase "hardened env and flags reach git" $
        withCanonicalTemp $ \dir -> do
          let bin = dir </> "bin"
              root = dir </> "root"
              envLog = dir </> "env.log"
              argLog = dir </> "args.log"
          Dir.createDirectory bin
          Dir.createDirectory root
          git root ["init", "-q"]
          writeFile (root </> "a.hs") ""
          real <- realGit
          _ <-
            writeScript
              bin
              "git"
              [ "/usr/bin/env >> '" <> envLog <> "'",
                "echo \"$*\" >> '" <> argLog <> "'",
                "exec '" <> real <> "' \"$@\""
              ]
          gitDir <- realGitDir
          env <-
            envWith
              [("PATH", bin <> ":" <> gitDir)]
              [ ("GIT_DIR", "/nope"),
                ("GIT_WORK_TREE", "/nope"),
                ("GIT_CONFIG_PARAMETERS", "'core.fsmonitor=touch /tmp/x'"),
                ("GIT_CONFIG_COUNT", "1"),
                ("GIT_CONFIG_KEY_0", "core.pager"),
                ("GIT_CONFIG_VALUE_0", "touch /tmp/x"),
                ("GIT_INDEX_FILE", "/nope"),
                ("LANG", "fr_FR.UTF-8"),
                ("PAGER", "touch /tmp/x")
              ]
          withServer (withEnv env) [root] $ \server -> do
            r <- getPath server "api/files/tree"
            assertContains "\"path\":\"a.hs\"" (Char8.unpack r.body)
          envs <- lines <$> readFile envLog
          args <- lines <$> readFile argLog
          let names = map (takeWhile (/= '=')) envs
          mapM_
            (\bad -> assertBool (bad <> " reached git") (bad `notElem` names))
            [ "GIT_DIR",
              "GIT_WORK_TREE",
              "GIT_CONFIG_PARAMETERS",
              "GIT_CONFIG_COUNT",
              "GIT_CONFIG_KEY_0",
              "GIT_INDEX_FILE",
              "LANG",
              "PAGER"
            ]
          mapM_
            (\good -> assertBool (good <> " missing") (good `elem` envs))
            [ "LC_ALL=C",
              "GIT_OPTIONAL_LOCKS=0",
              "GIT_NO_LAZY_FETCH=1",
              "GIT_NO_REPLACE_OBJECTS=1",
              "GIT_TERMINAL_PROMPT=0"
            ]
          -- --version, rev-parse, two ls-files.
          length args @?= 4
          mapM_
            ( \a ->
                assertBool
                  ("flags missing: " <> a)
                  ( "--no-pager -c core.fsmonitor=false -c core.untrackedCache=false \
                    \-c core.hooksPath=/dev/null -c safe.bareRepository=explicit "
                      `isPrefixOf` a
                  )
            )
            args,
      -- See Note [No inherited fds] in "HaskellReviewer.Effects.Spawn".
      -- We start the binary through bash, with close_fds off, a soft fd
      -- limit of 8192 and a plain fd 5000 open (above the cap). Its gits
      -- must still see only what a clean child sees ('baselineFds': 0-2
      -- plus ls's own) and a soft limit of at most 4096. Fails if main skips prepareSpawning.
      -- bash, not sh: dash (Ubuntu's sh) only takes one-digit fds in
      -- redirections.
      testCaseInfo "git inherits no fds and a capped limit" $ do
        lim <- getResourceLimit ResourceOpenFiles
        hasBash <- Dir.doesFileExist "/bin/bash"
        let room = case lim.hardLimit of
              ResourceLimit h -> h >= 8192
              ResourceLimitInfinity -> True
              ResourceLimitUnknown -> False
        if not hasBash || not room
          then
            pure $
              if hasBash
                then "skipped: hard fd limit below 8192"
                else "skipped: no /bin/bash"
          else withCanonicalTemp $ \dir -> do
            let bin = dir </> "bin"
                root = dir </> "root"
                -- One file per call: the two ls-files run at once.
                fdDir = dir </> "fds"
            Dir.createDirectory bin
            Dir.createDirectory fdDir
            Dir.createDirectory root
            git root ["init", "-q"]
            writeFile (root </> "a.hs") ""
            real <- realGit
            _ <-
              writeScript
                bin
                "git"
                -- One command per line, each with its own redirect: no
                -- group redirect, so the shell itself holds no extra fd
                -- while ls runs. lsof (if there) shows what the shell
                -- holds, for the failure message.
                [ "log='" <> fdDir <> "'/$$",
                  "ulimit -n > \"$log.limit\"",
                  listFdsTo "\"$log.fds\"",
                  "for l in /usr/sbin/lsof /usr/bin/lsof; do",
                  "  if [ -x \"$l\" ]; then \"$l\" -p $$ > \"$log.lsof\" 2>&1; break; fi",
                  "done",
                  "exec '" <> real <> "' \"$@\""
                ]
            gitDir <- realGitDir
            env <- envWith [("PATH", bin <> ":" <> gitDir)] []
            let shell = "ulimit -S -n 8192; exec 5000</dev/null; exec \"$0\" \"$@\""
                viaShell p = case p.cmdspec of
                  RawCommand exe given ->
                    p {cmdspec = RawCommand "/bin/bash" (["-c", shell, exe] <> given)}
                  ShellCommand _ -> p
                tweak p = viaShell (withEnv env p) {close_fds = False}
                args = ["--trace-file", dir </> "trace.jsonl", root]
            withServer tweak args $ \server -> do
              r <- getPath server "api/files/tree"
              assertContains "\"path\":\"a.hs\"" (Char8.unpack r.body)
            files <- Dir.listDirectory fdDir
            let logs = [fdDir </> takeWhile (/= '.') f | f <- files, ".fds" `isSuffixOf` f]
            -- --version, rev-parse, two ls-files.
            length logs @?= 4
            baseline <- baselineFds dir root
            mapM_ (checkFdLog baseline) logs
            pure "",
      testCase "hostile repo config: nothing runs, .git unchanged" $
        withCanonicalTemp $ \dir -> do
          let root = dir </> "root"
              hooks = dir </> "hooks"
              marker = dir </> "marker"
          Dir.createDirectory root
          Dir.createDirectory hooks
          touch <- writeScript dir "touch-marker" ["echo \"$0 $*\" >> '" <> marker <> "'"]
          mapM_
            (\h -> writeScript hooks h ["echo hook " <> h <> " >> '" <> marker <> "'"])
            [ "pre-commit",
              "post-checkout",
              "post-index-change",
              "fsmonitor-watchman",
              "reference-transaction",
              "post-merge"
            ]
          git root ["init", "-q"]
          writeFile (root </> "a.hs") "a\n"
          writeFile (root </> "b.hs") "b\n"
          git root ["add", "a.hs", "b.hs"]
          mapM_
            (\(k, v) -> git root ["config", k, v])
            [ ("core.fsmonitor", touch),
              ("core.hooksPath", hooks),
              ("core.pager", touch),
              ("pager.ls-files", touch),
              ("alias.ls-files", "!" <> touch),
              ("diff.external", touch),
              ("core.untrackedCache", "true"),
              ("core.splitIndex", "true"),
              ("core.sshCommand", touch),
              ("core.askPass", touch)
            ]
          -- A stale index: git status would refresh it.
          threadDelay 1_100_000
          writeFile (root </> "a.hs") "changed\n"
          writeFile (root </> "new.hs") ""
          before <- snapshotDir (root </> ".git")
          withServer id [root] $ \server -> do
            r <- getPath server "api/files/tree"
            r.status @?= 200
            assertContains "\"path\":\"new.hs\"" (Char8.unpack r.body)
            f <- getPath server "api/file/tree/a.hs"
            f.status @?= 200
          after <- snapshotDir (root </> ".git")
          assertNoMarker marker
          after @?= before
          lock <- Dir.doesPathExist (root </> ".git" </> "index.lock")
          assertBool "index.lock left" (not lock)
    ]

-- * Diff mode

-- | @--diff@ end to end (D-316). The fixtures are built once for the
-- group: Note [Shared values in tests] in
-- "HaskellReviewer.Core.PackageGlobTest".
diffTests :: TestTree
diffTests =
  withResource makeDiffRepos Dir.removeDirectoryRecursive $ \get ->
    testGroup
      "diff (exe)"
      [ testCase "no git on PATH: exit 2" $ do
          t <- get
          env <- envWith [("PATH", t </> "empty")] []
          exit2With (withEnv env) [t </> "repo", "--diff", "a..b"] $
            "haskell-reviewer: --diff needs git, and there is none on PATH",
        testCase "ROOT not in a repo, or in .git: exit 2" $ do
          t <- get
          forM_ [t </> "plain", t </> "repo" </> ".git"] $ \root ->
            exit2With id [root, "--diff", "a..b"] $
              "haskell-reviewer: --diff needs ROOT in a git work tree: " <> root,
        testCase "ROOT a bare repo: exit 2" $ do
          t <- get
          (code, err) <- runExe ["--no-open", t </> "bare.git", "--diff", "a..b"]
          code @?= ExitFailure 2
          assertContains "cannot use bare repository" err,
        testCase "bad syntax: usage error, exit 2" $ do
          t <- get
          forM_ ["a....b", "", ".."] $ \d -> do
            (code, err) <- runExe ["--no-open", t </> "repo", "--diff", d]
            code @?= ExitFailure 2
            assertContains "option --diff: " err
            assertContains "Usage:" err,
        testCase "unknown revision, not a commit: exit 2" $ do
          t <- get
          forM_ ["nope", "blobtag", "--output=x", "^main"] $ \rev -> do
            exit2With id [t </> "repo", "--diff=" <> rev <> "..HEAD"] $
              "haskell-reviewer: --diff: unknown revision or not a commit: " <> rev
          -- A control character is escaped: still one line.
          exit2With id [t </> "repo", "--diff", "a\nb\ESC..HEAD"] $
            "haskell-reviewer: --diff: unknown revision or not a commit: a\\nb\\ESC"
          -- Never read as an option of git.
          here <- Dir.doesPathExist "x"
          inRepo <- Dir.doesPathExist (t </> "repo" </> "x")
          (here, inRepo) @?= (False, False),
        testCase "git fails with no stderr: the call and the code, exit 2" $ do
          t <- get
          exit2With id [t </> "repo", "--diff", "HEAD@{500}..HEAD"] $
            "haskell-reviewer: git failed in ROOT: git rev-parse --verify --quiet \
            \--end-of-options HEAD@{500}^{commit} exited with 128",
        testCase "no merge base: exit 2" $ do
          t <- get
          exit2With id [t </> "repo", "--diff", "main...lonely"] $
            "haskell-reviewer: --diff: no merge base for main...lonely",
        testCase "shallow clone: exit 2 with the hint" $ do
          t <- get
          exit2With id [t </> "shallow", "--diff", "HEAD~1..HEAD"] $
            "haskell-reviewer: --diff: unknown revision or not a commit: HEAD~1; \
            \this is a shallow clone, its history may be cut"
          exit2With id [t </> "shallow", "--diff", "main...origin/feature"] $
            "haskell-reviewer: --diff: no merge base for main...origin/feature; \
            \this is a shallow clone: fetch more history",
        testCase "--diff REV: unknown revision, exit 2" $ do
          t <- get
          exit2With id [t </> "edits", "--diff", "nope"] $
            "haskell-reviewer: --diff: unknown revision or not a commit: nope",
        testCase "--diff REV: head the working tree, base the commit" $ do
          t <- get
          let root = t </> "edits"
          short <- take 7 <$> gitOut root ["rev-parse", "HEAD"]
          withServer id ["--verbose", root, "--diff", "HEAD"] $ \server -> do
            waitForLine server ("indexing: done, " `isPrefixOf`)
            let cborAt route side p = do
                  r <- getPath server ("api/" <> route <> "/" <> side <> "/" <> p)
                  (route, side, p, r.status) @?= (route, side, p, 200)
                  either
                    (assertFailure . Text.unpack . renderCborJsonError)
                    (pure . LChar8.unpack)
                    (cborToJson (LBS.fromStrict r.body))
                file = cborAt "file"
            -- Edited, staged-only, LFS (filtered on head only).
            file "head" "src/A.hs" >>= assertContains "a = 2\\n"
            file "base" "src/A.hs" >>= assertContains "a = 1\\n"
            file "head" "src/S.hs" >>= assertContains "s = 2\\n"
            file "base" "src/S.hs" >>= assertContains "s = 1\\n"
            file "head" "data.bin"
              >>= assertContains "\"text\":\"big data\\n\",\"filtered\":true}"
            file "base" "data.bin" >>= assertContains "\"filtered\":false}"
            file "head" "src/B.hs" >>= assertContains "\"filtered\":false}"
            cborAt "source" "head" "data.bin" >>= assertContains "\"filtered\":true"
            cborAt "source" "head" "src/A.hs" >>= assertContains "\"filtered\":false"
            files <- getPath server "api/files/head"
            assertContains "\"path\":\"src/New.hs\"" (Char8.unpack files.body)
            base <- getPath server "api/files/base"
            let baseBody = Char8.unpack base.body
            assertBool baseBody (not ("src/New.hs" `isInfixOf` baseBody))
            noTree <- getPath server "api/modules/tree"
            noTree.status @?= 404
            session <- getPath server "api/session"
            full <- gitOut root ["rev-parse", "HEAD"]
            Char8.unpack session.body
              @?= "{\"mode\":\"diff\",\"spec\":\"HEAD\",\"base\":{\"label\":\"HEAD\",\
                  \\"commit\":\""
                <> takeWhile (/= '\n') full
                <> "\"},\"head\":{\"label\":\"working tree\",\"commit\":null},\
                   \\"mergeBases\":null}"
            (_, err) <- stopServer server sigTERM
            assertContains "diff: HEAD (against the working tree)\n" err
            assertContains "head: working tree\n" err
            assertContains ("base: HEAD = " <> short <> "\n") err
            assertContains "changed: 3 on head, 2 on base, indexed first\n" err,
        testCase "--diff HEAD: reload, both sides at generation 2, the new change" $
          withCanonicalTemp $ \tmp -> do
            -- Its own copy: the shared one must not change.
            let root = tmp </> "edits"
            fixtureRepo "edits" [root]
            withServer id ["--verbose", root, "--diff", "HEAD"] $ \server -> do
              waitForLine server ("indexing: done, " `isPrefixOf`)
              let gen2 = "{\"generation\":2,"
              writeFile (root </> "src" </> "B.hs") "module B (b) where\n\nb = 7\n"
              r <- rawHttp server.port (reloadRequest server (ourOrigin server))
              (r.status, r.body) @?= (200, "{\"generation\":2}")
              forM_ ["api/files/head", "api/files/base", "api/diff-files"] $ \p -> do
                x <- getPath server p
                (p, x.status) @?= (p, 200)
                assertBool (show x.body) (gen2 `BS.isPrefixOf` x.body)
              files <- getPath server "api/diff-files"
              assertContains "\"path\":\"src/B.hs\"" (Char8.unpack files.body)
              -- Logged after the answer: wait for it.
              waitForLine server ("reload: generation 2 in " `isPrefixOf`)
              (_, err) <- stopServer server sigTERM
              assertContains "base: files: 6 kept\n" err,
        testCase "BASE..HEAD: both sides served, tree 404, one done line" $ do
          t <- get
          let root = t </> "repo" </> "pkg"
          withServer id ["--verbose", root, "--diff", "light..feature"] $ \server -> do
            waitForLine server ("indexing: done, " `isPrefixOf`)
            forM_ ["head", "base"] $ \side -> do
              r <- getPath server ("api/modules/" <> side)
              (side, r.status) @?= (side, 200)
            noTree <- getPath server "api/modules/tree"
            noTree.status @?= 404
            files <- getPath server "api/files/head"
            let body = Char8.unpack files.body
            assertContains "\"path\":\"src/H.hs\"" body
            assertBool body (not ("README" `isInfixOf` body))
            base <- getPath server "api/files/base"
            let baseBody = Char8.unpack base.body
            assertBool baseBody (not ("src/F.hs" `isInfixOf` baseBody))
            (_, err) <- stopServer server sigTERM
            assertContains "diff: light..feature\n" err
            length (filter ("indexing: done" `isPrefixOf`) (lines err)) @?= 1,
        testCase "api/diff-files and api/diff: a rename with its score; 405" $ do
          t <- get
          let root = t </> "renames" </> "pkg"
          withServer id [root, "--diff", "HEAD~1..HEAD"] $ \server -> do
            r <- getPath server "api/diff-files"
            r.status @?= 200
            lookup "content-type" r.headers @?= Just "application/json"
            let body = Char8.unpack r.body
            assertContains
              "{\"path\":\"sim60/new.txt\",\"oldPath\":\"sim60/old.txt\",\
              \\"status\":\"renamed\",\"similarity\":60,\"note\":null}"
              body
            assertContains "\"outside\":{\"total\":3," body
            -- A commit range has no reload (D-352).
            noReload <- rawHttp server.port (reloadRequest server (ourOrigin server))
            noReload.status @?= 404
            let origin =
                  "Origin: " <> ourOrigin server <> "\r\nContent-Length: 0\r\n"
                path = tokenPath server <> "api/diff-files"
            post <-
              rawHttp server.port (requestBytes "POST" (goodHost server) path origin)
            post.status @?= 405
            -- api/diff: CBOR for a changed file, 405 for POST.
            d <- getPath server "api/diff/sim60/new.txt"
            d.status @?= 200
            lookup "content-type" d.headers @?= Just "application/cbor"
            dump <-
              either
                (assertFailure . Text.unpack . renderCborJsonError)
                (pure . LChar8.unpack)
                (cborToJson (LBS.fromStrict d.body))
            assertContains "\"runs\":[[\"equal\",6],[\"delete\",4],[\"insert\",4]]" dump
            let diffPath = tokenPath server <> "api/diff/sim60/new.txt"
            postDiff <-
              rawHttp server.port (requestBytes "POST" (goodHost server) diffPath origin)
            postDiff.status @?= 405,
        testCase "api/changes: the verbose line, CBOR with an entry; 405" $ do
          t <- get
          let args = ["--verbose", t </> "changes", "--diff", "HEAD~1..HEAD"]
          withServer id args $ \server -> do
            waitForLine server ("changes: " `isPrefixOf`)
            r <- getPath server "api/changes"
            r.status @?= 200
            lookup "content-type" r.headers @?= Just "application/cbor"
            dump <-
              either
                (assertFailure . Text.unpack . renderCborJsonError)
                (pure . LChar8.unpack)
                (cborToJson (LBS.fromStrict r.body))
            assertContains "\"kind\":\"ready\"" dump
            assertContains "\"change\":\"signature\"" dump
            assertContains "\"id\":\"val:f\"" dump
            let origin =
                  "Origin: " <> ourOrigin server <> "\r\nContent-Length: 0\r\n"
                path = tokenPath server <> "api/changes"
            post <-
              rawHttp server.port (requestBytes "POST" (goodHost server) path origin)
            post.status @?= 405
            (_, err) <- stopServer server sigTERM
            let line l = "changes: 10 entries, 0 notices, 4 other in " `isPrefixOf` l
            assertBool err (length (filter line (lines err)) == 1),
        testCase "api/changes/affected: verbose line, JSON with a user; 405" $ do
          t <- get
          let args = ["--verbose", t </> "changes", "--diff", "HEAD~1..HEAD"]
          withServer id args $ \server -> do
            waitForLine server ("changes: " `isPrefixOf`)
            -- Asks again while indexing isn't done: a partial answer.
            let complete = do
                  r <- getPath server "api/changes/affected"
                  let body = Char8.unpack r.body
                  if "\"partial\":false" `isInfixOf` body
                    then pure (r, body)
                    else threadDelay 100_000 >> complete
            found <- timeout 10_000_000 complete
            (r, body) <- maybe (assertFailure "still partial after 10 s") pure found
            r.status @?= 200
            lookup "content-type" r.headers @?= Just "application/json"
            assertContains "\"kind\":\"ready\"" body
            assertContains "\"id\":\"val:main\"" body
            assertContains "\"id\":\"val:f\"" body
            let origin =
                  "Origin: " <> ourOrigin server <> "\r\nContent-Length: 0\r\n"
                path = tokenPath server <> "api/changes/affected"
            post <-
              rawHttp server.port (requestBytes "POST" (goodHost server) path origin)
            post.status @?= 405
            (_, err) <- stopServer server sigTERM
            let line l = "affected: " `isPrefixOf` l && "; partial no" `isSuffixOf` l
            assertBool err (length (filter line (lines err)) == 1),
        testCase "BASE...HEAD: base is the merge base" $ do
          t <- get
          let root = t </> "repo" </> "pkg"
          [mergeBase, feature] <-
            lines <$> gitOut (t </> "repo") ["rev-parse", "feature~1", "feature"]
          let f2 = take 7 mergeBase
          withServer id ["--verbose", root, "--diff", "main...feature"] $ \server -> do
            -- Labels as typed, base's commit the merge base.
            diff <- getPath server "api/diff-files"
            assertContains
              ( "\"base\":{\"label\":\"main\",\"commit\":\""
                  <> mergeBase
                  <> "\"},\"head\":{\"label\":\"feature\",\"commit\":\""
                  <> feature
                  <> "\"}"
              )
              (Char8.unpack diff.body)
            session <- getPath server "api/session"
            Char8.unpack session.body
              @?= "{\"mode\":\"diff\",\"spec\":\"main...feature\",\
                  \\"base\":{\"label\":\"main\",\"commit\":\""
                <> mergeBase
                <> "\"},\"head\":{\"label\":\"feature\",\"commit\":\""
                <> feature
                <> "\"},\"mergeBases\":1}"
            base <- getPath server "api/files/base"
            let body = Char8.unpack base.body
            assertContains "\"path\":\"src/G.hs\"" body
            assertBool body (not (any (`isInfixOf` body) ["src/C.hs", "src/H.hs"]))
            (_, err) <- stopServer server sigTERM
            assertContains ("base: merge base of main and feature = " <> f2 <> "\n") err,
        testCase "planted repo: commit reads run nothing" $ do
          t <- get
          let p = t </> "planted"
          env <-
            envWith [("PATH", p </> "bin" <> ":/usr/bin:/bin"), ("HOME", p </> "home")] []
          withServer (withEnv env) [p </> "repo", "--verbose", "--diff", "HEAD~1..HEAD"] $
            \server -> do
              waitForLine server ("indexing: done, " `isPrefixOf`)
              forM_ ["head", "base"] $ \side ->
                forM_ ["a.x", "a.bin", "a.txt", "a.cl"] $ \f -> do
                  r <- getPath server ("api/file/" <> side <> "/" <> f)
                  (side, f, r.status) @?= (side, f, 200)
              (code, _) <- stopServer server sigTERM
              code @?= ExitSuccess
          markers <- Dir.listDirectory (p </> "markers")
          markers @?= []
      ]

-- | The revspecs repo, a shallow clone of it with every branch tip, a
-- bare clone, a plain dir, an empty dir, the planted repos, and the
-- edits repo (changes not committed).
makeDiffRepos :: IO FilePath
makeDiffRepos = do
  tmp <- getCanonicalTemporaryDirectory
  t <- createTempDirectory tmp "exe-diff" >>= Dir.canonicalizePath
  fixtureRepo "revspecs" [t </> "repo"]
  mapM_ (Dir.createDirectory . (t </>)) ["plain", "empty", "planted"]
  let url = "file://" <> t </> "repo"
  git t ["clone", "-q", "--depth", "1", "--no-single-branch", url, "shallow"]
  git t ["clone", "-q", "--bare", url, "bare.git"]
  fixtureRepo "planted" [t </> "planted"]
  fixtureRepo "edits" [t </> "edits"]
  fixtureRepo "renames" [t </> "renames"]
  fixtureRepo "changes" [t </> "changes"]
  pure t

-- | Exit 2, and stderr is this one line.
exit2With :: (CreateProcess -> CreateProcess) -> [String] -> String -> Assertion
exit2With tweak args msg = do
  (code, err) <- runExeWith tweak ("--no-open" : args)
  (code, err) @?= (ExitFailure 2, msg <> "\n")

-- | Check one call of the fake git in "git inherits no fds and a capped
-- limit": soft fd limit at most 4096, and the fds of a clean child.
checkFdLog :: [Int] -> FilePath -> Assertion
checkFdLog baseline logFile = do
  limit <- filter (/= '\n') <$> readFile (logFile <> ".limit")
  assertBool ("fd limit " <> limit) (read limit <= (4096 :: Int))
  assertFds baseline (logFile <> ".fds")

-- | A git script that writes the marker if run.
plantGit :: FilePath -> FilePath -> IO ()
plantGit bin marker = do
  _ <-
    writeScript
      bin
      "git"
      [ "echo planted >> '" <> marker <> "'",
        "echo 'git version 2.99.0'"
      ]
  pure ()

-- | The real git, from our PATH.
realGit :: IO FilePath
realGit =
  Dir.findExecutable "git"
    >>= maybe (assertFailure "git not found on PATH") Dir.canonicalizePath

realGitDir :: IO FilePath
realGitDir = takeDirectory <$> realGit

-- | Our environment, plus the given variables. Both lists win over
-- ours; they are two only to keep the call sites readable (what we
-- replace, what we add).
envWith :: [(String, String)] -> [(String, String)] -> IO [(String, String)]
envWith set extra = do
  env <- getEnvironment
  let names = map fst (set <> extra)
  pure (set <> extra <> filter ((`notElem` names) . fst) env)

-- * Signals and trace file

signalTests :: TestTree
signalTests =
  testGroup
    "signals"
    -- --verbose in the stop tests: on failure, stderr shows how far
    -- start-up and the shutdown got (the "stop:" lines).
    [ skipOnMacOS busy "SIGTERM: exit 0" $
        withTemp $ \dir -> withServer id ["--verbose", dir] $ \server -> do
          (code, _) <- stopServer server sigTERM
          code @?= ExitSuccess,
      skipOnMacOS busy "SIGINT: exit 0" $
        withTemp $ \dir -> withServer id ["--verbose", dir] $ \server -> do
          (code, _) <- stopServer server sigINT
          code @?= ExitSuccess,
      -- See Note [Blocked signals] in "HaskellReviewer.Effects.Shutdown".
      skipOnMacOS busy "started with SIGINT and SIGTERM blocked: SIGINT stops it" $
        withTemp $ \dir ->
          withServer withSignalsBlocked ["--verbose", dir] $ \server -> do
            (code, _) <- stopServer server sigINT
            code @?= ExitSuccess,
      -- Q-MACOS-SIGINT: a stop right after the URL line, while the
      -- listing runs, could hang on macOS. Repeated to make it likely.
      skipOnMacOS busy "a stop right after the URL, 20 times: exit 0" $
        withTemp $ \dir ->
          forM_ (take 20 (cycle [sigTERM, sigINT])) $ \sig ->
            withServer id ["--verbose", dir] $ \server -> do
              (code, _) <- stopServer server sig
              code @?= ExitSuccess,
      skipOnMacOS busy "two quick SIGTERMs: exit 0" $
        withTemp $ \dir -> withServer id ["--verbose", dir] $ \server -> do
          -- The second one may hit the forced exit path. Both exit 0.
          getPid server.process >>= mapM_ (signalProcess sigTERM)
          (code, _) <- stopServer server sigTERM
          code @?= ExitSuccess,
      testCase "--trace-file: startup, files, project, warm-up and indexing spans" $
        withTemp $ \dir -> do
          let file = dir </> "t.jsonl"
              root = dir </> "root"
          Dir.createDirectory root
          withServer id ["--trace-file", file, root] $ \server -> do
            r <- getPath server "api/files/tree"
            r.status @?= 200
            -- The spans are written just after the snapshot is ready.
            _ <- waitForFile' file ((== 5) . length . lines)
            (code, _) <- stopServer server sigTERM
            code @?= ExitSuccess
          contents <- readFile file
          case lines contents of
            [startup, files, project, warmUp, indexing] -> do
              assertContains "\"name\":\"startup\"" startup
              assertContains "\"name\":\"files\"" files
              assertContains "\"name\":\"project\"" project
              assertContains "\"name\":\"parser-warm-up\"" warmUp
              assertContains "\"name\":\"indexing\"" indexing
            ls -> assertFailure ("expected five lines, got " <> show ls),
      testCase "--trace-file /dev/full: exit 0 with a warning" $ do
        -- Linux only: elsewhere, nothing to do.
        hasDevFull <- Dir.doesPathExist "/dev/full"
        when hasDevFull $
          withTemp $ \dir ->
            withServer id ["--trace-file", "/dev/full", dir] $ \server -> do
              -- Wait for a 200: the listing only starts once `ready` has
              -- written the startup span (and hit the warning), so this
              -- avoids a race where SIGTERM lands first.
              r <- getPath server "api/files/tree"
              r.status @?= 200
              (code, err) <- stopServer server sigTERM
              code @?= ExitSuccess
              assertContains "haskell-reviewer: warning: trace file:" err
    ]

-- * Browser opener

openerTests :: TestTree
openerTests =
  testGroup
    "opener"
    [ skipOnMacOS busy "opens the URL, opener output not on our stdout" $
        withTemp $ \dir -> do
          let bin = dir </> "bin"
              root = dir </> "root"
              marker = dir </> "marker"
          Dir.createDirectory bin
          Dir.createDirectory root
          writeOpener bin marker
          withServerOpen bin [root] $ \server -> do
            opened <- waitForFile marker server.url
            opened @?= server.url
            (code, _) <- stopServer server sigTERM
            code @?= ExitSuccess,
      skipOnMacOS busy "opener inside ROOT is not run" $
        withTemp $ \root -> do
          let bin = root </> "bin"
              marker = root </> "marker"
          Dir.createDirectory bin
          writeOpener bin marker
          withServerOpen bin [root] $ \server -> do
            waitForLine
              server
              ("haskell-reviewer: warning: cannot open the browser:" `isPrefixOf`)
            (code, _) <- stopServer server sigTERM
            code @?= ExitSuccess
          ran <- Dir.doesPathExist marker
          assertBool "planted opener ran" (not ran)
    ]

-- | An opener script that writes junk on stdout and stderr, and its
-- first argument to the marker file.
writeOpener :: FilePath -> FilePath -> IO ()
writeOpener bin marker =
  void $
    writeScript
      bin
      openerName
      [ "echo opener stdout",
        "echo opener stderr >&2",
        "printf '%s' \"$1\" > '" <> marker <> "'"
      ]

-- | Run without --no-open, with only the given dir on PATH.
withServerOpen :: FilePath -> [String] -> (Server -> IO a) -> IO a
withServerOpen bin args action = do
  env <- getEnvironment
  let env' = ("PATH", bin) : filter ((/= "PATH") . fst) env
  withServerRaw (\p -> p {env = Just env'}) args action

-- | Wait up to 5 s for the file's text to pass the check. Gives back
-- what it holds at the end.
waitForFile' :: FilePath -> (String -> Bool) -> IO String
waitForFile' file ok = go (50 :: Int)
  where
    go n = do
      exists <- Dir.doesPathExist file
      contents <- if exists then Char8.unpack <$> BS.readFile file else pure ""
      if ok contents || n == 0
        then pure contents
        else threadDelay 100000 >> go (n - 1)

-- | Wait up to 5 s for the file to hold the expected text. Gives back
-- what it holds at the end.
waitForFile :: FilePath -> String -> IO String
waitForFile file expected = waitForFile' file (== expected)

-- * Running the binary

-- | A running server.
data Server = Server
  { process :: ProcessHandle,
    port :: Int,
    token :: String,
    url :: String,
    stdout :: Handle,
    stderr :: Handle,
    -- | stderr lines read so far, oldest first.
    seen :: IORef [String],
    -- | 'getMonotonicTime' just before the spawn.
    startedAt :: Double
  }

-- | Start the binary with --no-open, wait for the URL line, run the
-- action. The process is killed at the end if still there. The tweak
-- goes last, so it can turn close_fds off (it must keep the pipes).
withServer :: (CreateProcess -> CreateProcess) -> [String] -> (Server -> IO a) -> IO a
withServer tweak args = withServerRaw tweak ("--no-open" : args)

withServerRaw :: (CreateProcess -> CreateProcess) -> [String] -> (Server -> IO a) -> IO a
withServerRaw tweak args action =
  withFreshXdg $ \xdg -> withServerRawXdg xdg tweak args action

-- | 'withServer' with these XDG dirs. See Note [Isolated runs].
withServerXdg ::
  Xdg -> (CreateProcess -> CreateProcess) -> [String] -> (Server -> IO a) -> IO a
withServerXdg xdg tweak args = withServerRawXdg xdg tweak ("--no-open" : args)

withServerRawXdg ::
  Xdg -> (CreateProcess -> CreateProcess) -> [String] -> (Server -> IO a) -> IO a
withServerRawXdg xdg tweak args action = do
  exe <- findExe
  cp <-
    withXdg xdg $
      tweak
        (proc exe args)
          { std_out = CreatePipe,
            std_err = CreatePipe,
            close_fds = True
          }
  startedAt <- getMonotonicTime
  bracket (createProcess cp) kill $ \case
    (_, Just out, Just err, ph) -> do
      seen <- newIORef []
      found <- timeout 10000000 (readUrl err seen)
      url <- case found of
        Just (Just url) -> pure url
        Just Nothing -> do
          ls <- readIORef seen
          assertFailure ("exited before the URL line; stderr: " <> show ls)
        Nothing -> assertFailure "no URL line within 10 s"
      (port, token) <- case parseUrl url of
        Just pt -> pure pt
        Nothing -> assertFailure ("bad URL: " <> url)
      action
        Server
          { process = ph,
            port = port,
            token = token,
            url = url,
            stdout = out,
            stderr = err,
            seen = seen,
            startedAt = startedAt
          }
    _ -> assertFailure "no pipes"
  where
    kill (_, _, _, ph) = do
      pid <- getPid ph
      mapM_ (\p -> try @IOException (signalProcess sigKILL p)) pid
      void (waitForProcess ph)

-- | Read stderr up to the URL line. 'Nothing' at end of file.
readUrl :: Handle -> IORef [String] -> IO (Maybe String)
readUrl h seen = do
  line <- nextLine h seen
  case line of
    Nothing -> pure Nothing
    Just l -> case stripPrefix' urlPrefix l of
      Just url -> pure (Just url)
      Nothing -> readUrl h seen

urlPrefix :: String
urlPrefix = "haskell-reviewer: serving at "

-- | Read stderr until a line matches, for up to 10 s.
waitForLine :: Server -> (String -> Bool) -> Assertion
waitForLine server match = do
  found <- timeout 10000000 go
  case found of
    Just True -> pure ()
    _ -> do
      ls <- readIORef server.seen
      assertFailure ("line not found on stderr: " <> show ls)
  where
    go = do
      line <- nextLine server.stderr server.seen
      case line of
        Nothing -> pure False
        Just l | match l -> pure True
        Just _ -> go

nextLine :: Handle -> IORef [String] -> IO (Maybe String)
nextLine h seen = do
  eof <- hIsEOF h
  if eof
    then pure Nothing
    else do
      l <- hGetLine h
      modifyIORef' seen (<> [l])
      pure (Just l)

-- | Send a signal, wait for the exit (10 s at most). Checks that stdout
-- is empty. Gives back the exit code and all of stderr.
stopServer :: Server -> Signal -> IO (ExitCode, String)
stopServer server sig = do
  pid <- getPid server.process
  p <- maybe (assertFailure "process already gone") pure pid
  sentAt <- getMonotonicTime
  signalProcess sig p
  code <- timeout 10000000 (waitForProcess server.process)
  case code of
    Nothing -> hungReport server p sentAt >>= assertFailure
    Just c -> do
      rest <- hGetContents' server.stderr
      out <- hGetContents' server.stdout
      out @?= ""
      before <- readIORef server.seen
      pure (c, unlines before <> rest)

-- | What we know about a server that didn't exit: enough to fix it from
-- a CI log. All clues, best effort: each step has a time limit, and if
-- one fails we say so and go on.
--
-- Last, a second SIGINT: our handler then calls exitImmediately, so an
-- exit tells us Haskell signal handlers still run.
hungReport :: Server -> ProcessID -> Double -> IO String
hungReport server p sentAt = do
  now <- getMonotonicTime
  alive <- isNothing <$> getProcessExitCode server.process
  more <- readReady server.stderr
  before <- readIORef server.seen
  self <- getProcessID
  child <- psOutput (masks p)
  parent <- psOutput (masks self)
  -- Threads, on macOS (Linux ps reads -M as something else).
  threads <- onMacOS (psOutput ["-M", "-p", show p])
  stacks <- onMacOS (bestEffort (sampleStacks p))
  second <- bestEffort (secondSignal server p)
  pure . unlines $
    [ "no exit within 10 s of the signal",
      "still running: " <> show alive,
      "seconds since spawn: " <> showSecs (now - server.startedAt),
      "seconds since signal: " <> showSecs (now - sentAt),
      "stderr: " <> show (before <> more),
      "ps (server):",
      child,
      "ps (test process):",
      parent,
      "ps -M (server threads, macOS):",
      threads,
      "sample (native stacks, macOS):",
      stacks,
      "second SIGINT:",
      second
    ]
  where
    showSecs d = Numeric.showFFloat (Just 2) d ""
    masks q = ["-o", psColumns, "-p", show q]
    -- macOS ps has no caught or ignored.
    psColumns
      | macOS = "pid,stat,blocked,pending"
      | otherwise = "pid,stat,blocked,pending,caught,ignored"
    onMacOS act = if macOS then act else pure "  (macOS only)"

macOS :: Bool
macOS = System.Info.os == "darwin"

-- | 'testCase', but IGNORED on macOS, with this reason.
skipOnMacOS :: String -> String -> Assertion -> TestTree
skipOnMacOS reason name body
  | macOS = ignoreTestBecause reason (testCase name body)
  | otherwise = testCase name body

-- | Why the tests that signal a busy server are skipped on macOS.
busy :: String
busy =
  "macOS: GHC can delay a signal that arrives while the process is busy \
  \(Q-MACOS-SIGINT)"

-- | Run it; if it throws (not async), say so instead.
bestEffort :: IO String -> IO String
bestEffort act =
  try act >>= \case
    Right s -> pure s
    Left e
      | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
      | otherwise -> pure ("  failed: " <> show e)

-- | Send SIGINT again, wait up to 3 s for the exit.
secondSignal :: Server -> ProcessID -> IO String
secondSignal server p = do
  signalProcess sigINT p
  code <- timeout 3000000 (waitForProcess server.process)
  later <- readReady server.stderr
  -- With --verbose, the handler's lines tell where the first signal is.
  -- Two "got" lines now: it waited until this one woke the timer manager.
  let gots = length (filter ("stop: got" `isInfixOf`) later)
      first
        | gots >= 2 = "the first signal waited until the second woke the timer manager"
        | any ("stop: second signal" `isInfixOf`) later =
            "the first signal reached our handler, the shutdown is stuck"
        | gots == 1 = "the first signal never reached our handler"
        | otherwise = "no stop: lines (no --verbose?)"
      verdict = case code of
        Just c -> "  exited (" <> show c <> "): Haskell handlers run; " <> first
        Nothing -> "  still running after 3 s: Haskell handlers don't run"
  pure (verdict <> "\n  stderr since: " <> show later)

-- | Native stacks of all threads, from macOS's @sample@ (1 s). For each
-- thread, its name and deepest frames (where it sleeps), then the
-- "top of stack" summary.
sampleStacks :: ProcessID -> IO String
sampleStacks p = withSystemTempDirectory "hung" $ \dir -> do
  let file = dir </> "sample.txt"
      args = [show p, "1", "-mayDie", "-file", file]
  r <- timeout 20000000 (readProcessWithExitCode "sample" args "")
  case r of
    Nothing -> pure "  sample timed out"
    Just (code, out, err) -> do
      report <- try @IOException (readFile' file)
      pure $ case report of
        Right txt -> trimSample txt
        Left _ -> "  no report, " <> show code <> ": " <> take 1000 (out <> err)

-- | Keep the useful part of a @sample@ report, about 150 lines at most.
trimSample :: String -> String
trimSample txt =
  unlines . map (("  " <>) . take 160) . take 150 $
    concatMap thread (threadBlocks callGraph)
      <> ["top of stack:"]
      <> take 30 (drop 1 topOfStack)
  where
    ls = lines txt
    callGraph =
      takeWhile (not . null) (drop 1 (dropWhile (not . isPrefixOf "Call graph:") ls))
    topOfStack =
      takeWhile (not . null) (dropWhile (not . isPrefixOf "Sort by top of stack") ls)
    -- The thread's line, then its last frames: the deepest ones.
    thread (header, frames) =
      header : map (("  .. " <>) . dropWhile (`elem` treeChars)) (lastN 8 frames)
    treeChars = " +!:|" :: String
    lastN n xs = drop (length xs - n) xs

-- | Split the call graph at each thread's line.
threadBlocks :: [String] -> [(String, [String])]
threadBlocks = \case
  [] -> []
  (l : rest) ->
    let (frames, others) = break isThread rest
     in (dropWhile (== ' ') l, map (dropWhile (== ' ')) frames) : threadBlocks others
  where
    isThread l = "Thread_" `isPrefixOf` dropWhile (\c -> c == ' ' || isDigit c) l

-- | Run ps with these args for up to 5 s. Short output, or why not.
psOutput :: [String] -> IO String
psOutput args = do
  r <- try @IOException (timeout 5000000 (readProcessWithExitCode "ps" args ""))
  pure $ case r of
    Left e -> "  ps failed: " <> show e
    Right Nothing -> "  ps timed out"
    Right (Just (_, out, err)) -> unlines (map ("  " <>) (take 20 (lines (out <> err))))

-- | The lines that can be read now, without waiting.
readReady :: Handle -> IO [String]
readReady h = do
  ready <- try @IOException (hReady h)
  case ready of
    Right True -> (:) <$> hGetLine h <*> readReady h
    _ -> pure []

-- | Start the binary through perl, with SIGINT and SIGTERM blocked: the
-- mask goes through exec. Like a parent that left them blocked.
withSignalsBlocked :: CreateProcess -> CreateProcess
withSignalsBlocked p = case p.cmdspec of
  RawCommand exe given ->
    p {cmdspec = RawCommand "perl" (["-MPOSIX", "-e", script, exe] <> given)}
  ShellCommand _ -> error "withSignalsBlocked: RawCommand only"
  where
    script =
      "sigprocmask(SIG_BLOCK, POSIX::SigSet->new(SIGINT, SIGTERM)) or die;"
        <> " exec @ARGV or die"

-- | Split the session URL (@http:\/\/127.0.0.1:PORT\/TOKEN\/@) into port
-- and token.
parseUrl :: String -> Maybe (Int, String)
parseUrl url = do
  rest <- stripPrefix' "http://127.0.0.1:" url
  let (digits, afterPort) = span isDigit rest
  path <- stripPrefix' "/" afterPort
  let (token, end) = break (== '/') path
  if null digits || end /= "/" then Nothing else Just (read digits, token)

stripPrefix' :: String -> String -> Maybe String
stripPrefix' prefix s
  | prefix `isPrefixOf` s = Just (drop (length prefix) s)
  | otherwise = Nothing

-- | GET a path under the token.
getPath :: Server -> String -> IO HttpResponse
getPath server p = httpGet server (goodHost server) (tokenPath server <> p)

-- | Run with this environment.
withEnv :: [(String, String)] -> CreateProcess -> CreateProcess
withEnv env p = p {env = Just env}

tokenPath :: Server -> String
tokenPath server = "/" <> server.token <> "/"

goodHost :: Server -> Maybe String
goodHost server = Just ("127.0.0.1:" <> show server.port)

-- | A socket listening on a free port of 127.0.0.1.
busySocket :: IO Socket.Socket
busySocket = do
  s <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
  Socket.bind s (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
  Socket.listen s 1
  pure s

-- * Raw HTTP

data HttpResponse = HttpResponse
  { status :: Int,
    -- | Names in lower case.
    headers :: [(String, ByteString)],
    body :: ByteString
  }

httpGet :: Server -> Maybe String -> String -> IO HttpResponse
httpGet server = httpRequest server "GET"

httpRequest :: Server -> ByteString -> Maybe String -> String -> IO HttpResponse
httpRequest server method host path =
  rawHttp server.port (requestBytes method host path "")

-- | An HTTP/1.1 request with @Connection: close@, plus extra header lines.
requestBytes :: ByteString -> Maybe String -> String -> ByteString -> ByteString
requestBytes method host path extra =
  method
    <> " "
    <> Char8.pack path
    <> " HTTP/1.1\r\n"
    <> maybe "" (\h -> "Host: " <> Char8.pack h <> "\r\n") host
    <> extra
    <> "Connection: close\r\n\r\n"

-- | Send the bytes, read the answer up to EOF (10 s at most).
rawHttp :: Int -> ByteString -> IO HttpResponse
rawHttp port req = do
  result <- timeout 10000000 $
    bracket open Socket.close $ \s -> do
      Socket.BS.sendAll s req
      readAll s mempty
  case result of
    Nothing -> assertFailure "no HTTP answer within 10 s"
    Just bytes -> case parseResponse bytes of
      Just r -> pure r
      Nothing -> assertFailure ("bad HTTP answer: " <> show bytes)
  where
    open = do
      s <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
      Socket.connect s addr
      pure s
    addr =
      Socket.SockAddrInet
        (fromIntegral port)
        (Socket.tupleToHostAddress (127, 0, 0, 1))
    readAll s acc = do
      chunk <- Socket.BS.recv s 65536
      if BS.null chunk then pure acc else readAll s (acc <> chunk)

-- | Send the bytes, read until the answer holds the text (5 s at most).
-- For answers that don't end, like the event stream.
rawHttpUntil :: Int -> ByteString -> ByteString -> IO ByteString
rawHttpUntil port req needle = do
  result <- timeout 5000000 $
    bracket open Socket.close $ \s -> do
      Socket.BS.sendAll s req
      readUntil s mempty
  case result of
    Nothing -> assertFailure ("not seen within 5 s: " <> show needle)
    Just bytes -> pure bytes
  where
    open = do
      s <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
      Socket.connect s addr
      pure s
    addr =
      Socket.SockAddrInet
        (fromIntegral port)
        (Socket.tupleToHostAddress (127, 0, 0, 1))
    readUntil s acc
      | needle `BS.isInfixOf` acc = pure acc
      | otherwise = do
          chunk <- Socket.BS.recv s 65536
          if BS.null chunk
            then assertFailure ("closed before " <> show needle <> ": " <> show acc)
            else readUntil s (acc <> chunk)

-- | Status line, headers and body (chunked or not).
parseResponse :: ByteString -> Maybe HttpResponse
parseResponse bytes = do
  let (head', rest) = BS.breakSubstring "\r\n\r\n" bytes
  statusLine : headerLines <- Just (splitCrlf head')
  _ : code : _ <- Just (Char8.words statusLine)
  (status, _) <- Char8.readInt code
  let headers = map header headerLines
      raw = BS.drop 4 rest
  body <- case lookup "transfer-encoding" headers of
    Just "chunked" -> dechunk raw
    _ -> Just raw
  pure HttpResponse {status = status, headers = headers, body = body}
  where
    dechunk s = do
      let (sizeLine, afterSize) = BS.breakSubstring "\r\n" s
      size <- readHex (Char8.unpack sizeLine)
      let chunk = BS.take size (BS.drop 2 afterSize)
      if size == 0
        then Just ""
        else (chunk <>) <$> dechunk (BS.drop (size + 4) afterSize)
    readHex str = case Numeric.readHex str of
      [(n, "")] -> Just n
      _ -> Nothing
    header l =
      let (name, value) = Char8.break (== ':') l
       in (map toLower (Char8.unpack name), Char8.dropWhile (== ' ') (BS.drop 1 value))
    splitCrlf s
      | BS.null s = []
      | otherwise =
          let (l, r) = BS.breakSubstring "\r\n" s
           in l : splitCrlf (BS.drop 2 r)

assertSecurityHeaders :: HttpResponse -> Assertion
assertSecurityHeaders r = do
  lookup "content-security-policy" r.headers
    @?= Just
      "default-src 'self'; img-src 'self' data:; connect-src 'self'; \
      \script-src 'self'; object-src 'none'; base-uri 'none'; \
      \form-action 'none'; frame-ancestors 'none'"
  lookup "referrer-policy" r.headers @?= Just "no-referrer"
  lookup "x-content-type-options" r.headers @?= Just "nosniff"
  lookup "cache-control" r.headers @?= Just "no-store"

-- * Helpers

withTemp :: (FilePath -> IO a) -> IO a
withTemp = withSystemTempDirectory "haskell-reviewer-test"

-- | The XDG dirs of one run. See Note [Isolated runs].
data Xdg = Xdg
  { configHome :: FilePath,
    stateHome :: FilePath
  }

-- | Fresh XDG dirs, removed after. They don't exist yet: the binary
-- makes the state one when it saves.
withFreshXdg :: (Xdg -> IO a) -> IO a
withFreshXdg k =
  withSystemTempDirectory "haskell-reviewer-xdg" $ \d ->
    k Xdg {configHome = d </> "config", stateHome = d </> "state"}

-- | Set the XDG dirs, over the env the process would get.
withXdg :: Xdg -> CreateProcess -> IO CreateProcess
withXdg xdg cp = do
  base <- maybe getEnvironment pure cp.env
  let ours = [("XDG_CONFIG_HOME", xdg.configHome), ("XDG_STATE_HOME", xdg.stateHome)]
  pure cp {env = Just (ours <> filter ((`notElem` map fst ours) . fst) base)}

runExe :: [String] -> IO (ExitCode, String)
runExe = runExeWith id

-- | Run the binary, check that stdout is empty, give back the exit code
-- and stderr. Fails (and kills it) after 10 s. Fresh XDG dirs.
runExeWith :: (CreateProcess -> CreateProcess) -> [String] -> IO (ExitCode, String)
runExeWith tweak args = withFreshXdg $ \xdg -> runExeXdg xdg tweak args

-- | 'runExeWith' with these XDG dirs.
runExeXdg :: Xdg -> (CreateProcess -> CreateProcess) -> [String] -> IO (ExitCode, String)
runExeXdg xdg tweak args = do
  exe <- findExe
  cp <- withXdg xdg ((tweak (proc exe args)) {close_fds = True})
  result <- timeout 10000000 (readCreateProcessWithExitCode cp "")
  case result of
    Nothing -> assertFailure ("no exit within 10 s: " <> show args)
    Just (code, out, err) -> do
      out @?= ""
      pure (code, err)

-- | @HASKELL_REVIEWER_EXE@ if set, else the binary on PATH (cabal puts it
-- there through build-tool-depends).
findExe :: IO FilePath
findExe = do
  override <- lookupEnv "HASKELL_REVIEWER_EXE"
  case override of
    Just exe -> pure exe
    Nothing -> do
      found <- Dir.findExecutable "haskell-reviewer"
      case found of
        Just exe -> pure exe
        Nothing ->
          assertFailure
            "haskell-reviewer not found: run through cabal test, \
            \or set HASKELL_REVIEWER_EXE"

assertContains :: String -> String -> Assertion
assertContains needle haystack =
  assertBool
    (show needle <> " not found in " <> show haystack)
    (needle `isInfixOf` haystack)
