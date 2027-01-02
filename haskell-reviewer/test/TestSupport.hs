-- | Helpers shared by several test modules: temp dirs, git repos,
-- scripts.
module TestSupport
  ( -- * Temp dirs
    withCanonicalTemp,
    warmUpTempDirs,
    isRootUser,

    -- * git
    git,
    gitOut,
    gitBytes,
    gitBytesEnv,
    GitRun (..),
    gitSetup,
    realGitAt,
    fixtureRepo,

    -- * Checks
    FileState (..),
    snapshotDir,
    assertNoMarker,

    -- * Scripts
    writeScript,
    writeExecutable,

    -- * Fds
    withFdLock,
    listFdsTo,
    baselineFds,
    assertFds,
    cancelledManyTimes,

    -- * Package macros
    LocalPackage (..),
    localFacts,

    -- * Test order
    linearTimeGate,
    afterLinearTimeGate,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel, wait, withAsync)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (IOException, bracket, evaluate, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (isPrefixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import HaskellReviewer.Core.Cpp.Facts (PackageFacts, componentFacts)
import HaskellReviewer.Core.Project
  ( Component (..),
    ComponentName,
    Language (..),
    Package (..),
    PackageName (..),
  )
import HaskellReviewer.Core.RelPath (relPathFromSegments)
import HaskellReviewer.Core.Root (Root (..))
import HaskellReviewer.Effects.Clock (Microseconds)
import HaskellReviewer.Effects.Git
  ( Git,
    GitSetup (..),
    Listing (..),
    gitProbeTimeLimit,
    probeGitWith,
  )
import HaskellReviewer.Effects.Log (LogLevel (..), newLogger)
import System.Directory qualified as Dir
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (splitSearchPath, (</>))
import System.IO (IOMode (ReadMode), hClose, hGetContents', readFile', withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (deviceID, fileID, getFdStatus, readSymbolicLink)
import System.Posix.IO
  ( OpenFileFlags (..),
    OpenMode (ReadOnly, WriteOnly),
    closeFd,
    defaultFileFlags,
    openFd,
  )
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.User (getEffectiveUserID)
import System.Process
  ( CreateProcess (..),
    StdStream (CreatePipe, UseHandle),
    createProcess,
    proc,
    waitForProcess,
  )
import Test.Tasty (DependencyType (..), TestTree)
-- Qualified: a local name below is also called after.
import Test.Tasty qualified as Tasty (after)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

-- * Temp dirs

-- | A fresh temp dir, with symlinks resolved (macOS has /tmp ->
-- /private/tmp).
withCanonicalTemp :: (FilePath -> IO a) -> IO a
withCanonicalTemp action =
  withSystemTempDirectory "haskell-reviewer-test" $ \tmp ->
    Dir.canonicalizePath tmp >>= action

-- | Make and remove one temp dir. Temp dir names go through
-- 'Text.Printf.printf' (in temporary), and printf has shared values:
-- build them once, before tests make temp dirs in parallel. See Note
-- [Shared values in tests] in "HaskellReviewer.Core.PackageGlobTest".
warmUpTempDirs :: IO ()
warmUpTempDirs = withCanonicalTemp (\_ -> pure ())

-- | Root can read anything: tests of unreadable files make no sense.
isRootUser :: IO Bool
isRootUser = (== 0) <$> getEffectiveUserID

-- * git

-- | Run the git on PATH in a dir, for test set-up. Fails the test if
-- git fails. Author and dates are fixed, and the user's config is not
-- read, so set-up is the same everywhere.
git :: FilePath -> [String] -> IO ()
git dir args = void (gitOut dir args)

-- | Like 'git', and gives back stdout. Read as bytes and decoded
-- leniently: a path with a non-UTF-8 byte must not fail on the
-- locale (macOS CI).
gitOut :: FilePath -> [String] -> IO String
gitOut dir args = do
  r <- gitBytesEnv setUpEnv dir args ""
  case r.code of
    ExitSuccess -> pure (decode r.out)
    ExitFailure _ -> assertFailure ("git " <> unwords args <> " failed: " <> decode r.err)
  where
    decode = Text.unpack . Text.Encoding.decodeUtf8Lenient
    setUpEnv =
      [ ("GIT_AUTHOR_NAME", "Test"),
        ("GIT_AUTHOR_EMAIL", "test@example.com"),
        ("GIT_AUTHOR_DATE", "2026-01-01T00:00:00Z"),
        ("GIT_COMMITTER_NAME", "Test"),
        ("GIT_COMMITTER_EMAIL", "test@example.com"),
        ("GIT_COMMITTER_DATE", "2026-01-01T00:00:00Z")
      ]

-- | What 'gitBytes' gives.
data GitRun = GitRun
  { code :: ExitCode,
    out :: ByteString,
    err :: ByteString
  }

-- | Like 'gitOut', with raw bytes on stdin and out, and no failure on
-- a non-zero exit. stdin is written from its own thread, so big inputs
-- and outputs can't block.
gitBytes :: FilePath -> [String] -> ByteString -> IO GitRun
gitBytes = gitBytesEnv []

-- | 'gitBytes' with more environment variables.
gitBytesEnv :: [(String, String)] -> FilePath -> [String] -> ByteString -> IO GitRun
gitBytesEnv extra dir args input = do
  path <- fromMaybe "/usr/bin:/bin" <$> lookupEnv "PATH"
  let cp =
        (proc "git" args)
          { cwd = Just dir,
            env =
              Just $
                [ ("PATH", path),
                  ("HOME", dir),
                  ("GIT_CONFIG_NOSYSTEM", "1"),
                  ("GIT_CONFIG_GLOBAL", "/dev/null")
                ]
                  <> extra
          }
  runBytes cp input

-- | Run a process with raw bytes on stdin, stdout and stderr (the
-- locale can't fail on a non-UTF-8 name).
runBytes :: CreateProcess -> ByteString -> IO GitRun
runBytes cp0 input =
  bracket (createProcess cp) cleanup $ \case
    (Just hIn, Just hOut, Just hErr, ph) ->
      withAsync (BS.hPut hIn input >> hClose hIn) $ \_ ->
        withAsync (BS.hGetContents hErr) $ \errA -> do
          out <- BS.hGetContents hOut
          err <- wait errA
          code <- waitForProcess ph
          pure GitRun {code = code, out = out, err = err}
    _ -> assertFailure "runBytes: no pipes"
  where
    cp = cp0 {close_fds = True, std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}
    cleanup (i, o, e, ph) = do
      mapM_ (void . try @IOException . hClose) i
      mapM_ hClose o
      mapM_ hClose e
      void (try @IOException (waitForProcess ph))

-- | How the program would find git, but with HOME and XDG_CONFIG_HOME
-- in the given (empty) dir: the developer's own git config can't change
-- the tests.
gitSetup :: FilePath -> Microseconds -> IO GitSetup
gitSetup home limit = do
  path <- fromMaybe "/usr/bin:/bin" <$> lookupEnv "PATH"
  pure
    GitSetup
      { searchPath = splitSearchPath path,
        inherited =
          [ ("PATH", path),
            ("HOME", home),
            ("XDG_CONFIG_HOME", home </> ".config")
          ],
        probeTimeLimit = limit,
        listTimeLimit = limit
      }

-- | The real git, found as the program finds it, with ROOT at the
-- second dir and HOME in the first (an empty dir). Fails the test if
-- git doesn't list ROOT.
realGitAt :: FilePath -> FilePath -> IO Git
realGitAt home root = do
  setup <- gitSetup home gitProbeTimeLimit
  probeGitWith setup (newLogger LevelInfo (\_ -> pure ())) (Root root) >>= \case
    Right (ListFromGit g) -> pure g
    Right (ListFromDisk _) -> assertFailure "git not used"
    Left e -> assertFailure ("git error (git 2.44.1 or newer needed): " <> show e)

-- | Build a fixture repo: run @fixtures/repos/<name>.sh@ with the
-- given args (the first is the dir to make), with only PATH from our
-- environment. Fails the test if the script fails.
fixtureRepo :: String -> [String] -> IO ()
fixtureRepo name args = do
  path <- fromMaybe "/usr/bin:/bin" <$> lookupEnv "PATH"
  let cp =
        (proc "/bin/sh" (("../fixtures/repos" </> name <> ".sh") : args))
          { close_fds = True,
            env = Just [("PATH", path)]
          }
  r <- runBytes cp ""
  case r.code of
    ExitSuccess -> pure ()
    ExitFailure _ ->
      assertFailure (name <> ".sh failed: " <> Text.unpack (Text.Encoding.decodeUtf8Lenient r.err))

-- * Checks

-- | One file, as seen by 'snapshotDir'.
data FileState = FileState
  { path :: FilePath,
    size :: Integer,
    mtime :: String,
    contents :: ByteString
  }
  deriving (Eq, Show)

-- | Every file and dir under a dir. A dir is its path with a trailing
-- slash and nothing else, so a new empty dir shows too.
snapshotDir :: FilePath -> IO [FileState]
snapshotDir dir = do
  entries <- Dir.listDirectory dir
  concat
    <$> mapM
      ( \name -> do
          let p = dir </> name
          isLink <- Dir.pathIsSymbolicLink p
          isDir <- Dir.doesDirectoryExist p
          if isDir && not isLink
            then (dirState p :) <$> snapshotDir p
            else do
              size <- Dir.getFileSize p
              mtime <- show <$> Dir.getModificationTime p
              bytes <- BS.readFile p
              pure [FileState {path = p, size = size, mtime = mtime, contents = bytes}]
      )
      (sort entries)
  where
    dirState p = FileState {path = p <> "/", size = 0, mtime = "", contents = ""}

-- | The marker file must not exist. Shows what it holds if it does.
assertNoMarker :: FilePath -> Assertion
assertNoMarker marker = do
  ran <- Dir.doesPathExist marker
  when ran $ do
    what <- readFile marker
    assertFailure ("something ran: " <> what)

-- * Scripts

-- | Write an executable shell script. Gives back its path.
writeScript :: FilePath -> String -> [String] -> IO FilePath
writeScript dir name body = do
  let file = dir </> name
  writeExecutable file (unlines ("#!/bin/sh" : body))
  pure file

-- | Write an executable file through a close-on-exec fd. A plain
-- write fd could leak into a child forked meanwhile by another test;
-- the kernel then refuses to run the file (ETXTBSY) while it's open.
writeExecutable :: FilePath -> String -> IO ()
writeExecutable file text =
  bracket open closeFd $ \fd -> writeAll fd (Text.Encoding.encodeUtf8 (Text.pack text))
  where
    open =
      openFd
        file
        WriteOnly
        defaultFileFlags {creat = Just 0o755, trunc = True, cloexec = True}
    writeAll fd bytes =
      unless (BS.null bytes) $ do
        n <- fdWrite fd bytes
        writeAll fd (BS.drop (fromIntegral n) bytes)

-- * Fds

-- | Tests run in parallel. The Spawn tests change the fd limit and
-- open a plain fd above the cap for a moment; the tests that check
-- what a child inherits must not run meanwhile. Both take this lock.
withFdLock :: IO a -> IO a
withFdLock action = withMVar fdLock (const action)

fdLock :: MVar ()
fdLock = unsafePerformIO (newMVar ())
{-# NOINLINE fdLock #-}

-- | Run the action once in full (it must not throw), then 400 times,
-- each one cancelled after a different short delay (0 to 400 us). The
-- first run also forces shared values on one thread, so no cancel
-- freezes one half-done (Q-RTS-BLACKHOLE). Then no fd may still point
-- into the dir (a leak), and an fd we keep open must still be ours (a
-- stray second close would take it). A double close that hits another
-- thread's fd isn't caught for sure: the timing is luck.
--
-- The leak check needs /proc/self/fd (Linux). Without it only the kept
-- fd is checked, and the result says so (for 'testCaseInfo').
cancelledManyTimes :: FilePath -> IO a -> IO String
cancelledManyTimes dir act = do
  let kept = dir </> "kept-open"
  writeFile kept "k"
  _ <- act >>= evaluate
  bracket (openFd kept ReadOnly defaultFileFlags) closeFd $ \fd -> do
    before <- getFdStatus fd
    forM_ [0 .. 399 :: Int] $ \i ->
      withAsync act $ \a -> threadDelay ((i * 37) `mod` 400) >> cancel a
    after <- getFdStatus fd
    (fileID after, deviceID after) @?= (fileID before, deviceID before)
    fdsInto dir >>= \case
      Nothing -> pure "no /proc/self/fd: leak check skipped"
      Just leaked -> "" <$ (filter (/= kept) leaked @?= [])

-- | Where the open fds that point into the dir point. 'Nothing'
-- without /proc.
fdsInto :: FilePath -> IO (Maybe [FilePath])
fdsInto dir = do
  listed <- try @IOException (Dir.listDirectory "/proc/self/fd")
  case listed of
    Left _ -> pure Nothing
    Right names -> Just <$> pointing names
  where
    pointing names = do
      targets <- forM names $ \n ->
        -- An fd may be gone by now: skip it.
        either (const Nothing) Just
          <$> try @IOException (readSymbolicLink ("/proc/self/fd" </> n))
      pure [t | t <- catMaybes targets, t == dir || (dir <> "/") `isPrefixOf` t]

-- | A shell line that writes @ls -l /dev/fd/@ to the file (a shell
-- word, quoted by the caller). One command, its own redirect: the shell
-- holds no extra fd while ls runs.
listFdsTo :: String -> String
listFdsTo word = "/bin/ls -l /dev/fd/ > " <> word

-- | The fds a clean child sees with 'listFdsTo', run from a /bin/sh
-- script in the given dir: what a fake git should see too. ls itself
-- holds some (Linux: /dev/fd; macOS: also the cwd, to get back to it).
-- The script and its output go in the first dir.
baselineFds :: FilePath -> FilePath -> IO [Int]
baselineFds tmp dir = do
  let out = tmp </> "baseline.fds"
  script <- writeScript tmp "baseline" [listFdsTo ("'" <> out <> "'")]
  -- createProcess closes devNull for us.
  withBinaryFile "/dev/null" ReadMode $ \devNull -> do
    let cp =
          (proc script [])
            { cwd = Just dir,
              std_in = UseHandle devNull,
              std_out = CreatePipe,
              std_err = CreatePipe,
              close_fds = True
            }
    (_, hOut, hErr, ph) <- createProcess cp
    mapM_ hGetContents' hOut
    mapM_ hGetContents' hErr
    void (waitForProcess ph)
  fst <$> readFds out

-- | The fds in a 'listFdsTo' file must be the baseline. On failure, show
-- the listing, and @<file without .fds>.lsof@ if there.
assertFds :: [Int] -> FilePath -> IO ()
assertFds baseline file = do
  (fds, listing) <- readFds file
  let lsofFile = take (length file - length (".fds" :: String)) file <> ".lsof"
  lsof <- either (const "(none)") id <$> try @IOException (readFile' lsofFile)
  unless (fds == baseline) $
    assertFailure $
      "fds seen: "
        <> show fds
        <> ", clean child: "
        <> show baseline
        <> "\nls -l /dev/fd/:\n"
        <> listing
        <> "lsof of the shell:\n"
        <> lsof

-- | Sorted fd numbers, and the raw listing.
readFds :: FilePath -> IO ([Int], String)
readFds file = do
  listing <- readFile' file
  let entries = filter (not . ("total" `isPrefixOf`)) (lines listing)
  pure (sort (map fdOf entries), listing)
  where
    -- The name is before "->" if it's a link (Linux), else last (macOS).
    fdOf line = case break (== "->") (words line) of
      (before@(_ : _), _ : _) -> read (last before)
      (ws, _) -> read (last ws)

-- * Test order

-- | Waits for every test but the "Linear time" ones. Must be the last
-- test of the suite: workers scan the waiting tests in list order
-- (D-321). See Note [Linear time tests] in
-- "HaskellReviewer.Core.DeclsTest".
linearTimeGate :: TestTree
linearTimeGate =
  Tasty.after AllFinish "!/Linear time/" $
    testCase "Linear time gate" (pure ())

-- | Run after 'linearTimeGate', so after every other test. One pattern
-- with one match: cheap for tasty, unlike @!/Linear time/@ on each
-- group (D-378).
afterLinearTimeGate :: TestTree -> TestTree
afterLinearTimeGate = Tasty.after AllFinish "/Linear time gate/"

-- * Package macros

-- | A package of the project.
data LocalPackage = LocalPackage
  { name :: PackageName,
    version :: Text
  }
  deriving (Eq, Show)

-- | The package macros of a component of the first package, with these
-- other local packages and build-depends.
localFacts ::
  LocalPackage -> [LocalPackage] -> ComponentName -> [PackageName] -> PackageFacts
localFacts own others component depends =
  componentFacts
    (Map.fromList [(p.name, p.version) | p <- own : others])
    Package
      { name = own.name,
        version = own.version,
        cabalFile = maybe (error "bad path") id (relPathFromSegments ["p.cabal"]),
        flags = [],
        components = []
      }
    Component
      { name = component,
        buildable = True,
        sourceDirs = [],
        language = Haskell2010,
        extensions = [],
        buildDepends = depends,
        libraryDepends = [],
        mainIs = Nothing,
        modules = [],
        ghcOptions = [],
        cppOptions = [],
        includeDirs = []
      }
