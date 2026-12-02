-- | The working-tree side's listing: which files are clean (read from
-- the index blob) and which are read from disk (D-75, D-311, D-318).
-- See Note [Working-tree listing].
module HaskellReviewer.Effects.WorkTree
  ( -- * Listing
    WorkTreeFiles (..),
    listWorkTree,
    hashCap,

    -- * Internal (for tests)
    stripPrefixLevels,
    Walker,
    withWalker,
    lookPath,
    withDirOf,
    ReadResult (..),
    readForHash,
  )
where

import Control.Concurrent.Async (concurrently)
import Control.Exception
  ( IOException,
    bracket,
    evaluate,
    mask_,
    throwIO,
    try,
  )
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (lefts)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import Foreign.C.Types (CTime (..))
import GHC.Clock (getMonotonicTimeNSec)
import HaskellReviewer.Core.BlobId (blobId, emptyBlobId)
import HaskellReviewer.Core.CommitFiles (OutsideRows (..), mkOutsideRows)
import HaskellReviewer.Core.Eol
  ( AttrState (..),
    Attrs (..),
    CleanEol (..),
    CleanForms (..),
    CoreConfig (..),
    EolRule (..),
    ExecBit (..),
    Filtering (..),
    attrNames,
    cleanForms,
    cleanWith,
    eolRule,
    eolSure,
    filtering,
    hasCrlfInIndex,
    parseCheckAttr,
    parseCoreConfig,
  )
import HaskellReviewer.Core.FileContent (FileSize (..))
import HaskellReviewer.Core.FileList
  ( CommitId (..),
    EntryKind (..),
    FileList (..),
    ListSource (FromGit),
    fileListCap,
    mkFileList,
  )
import HaskellReviewer.Core.Git
  ( BlobItem (..),
    Exec (..),
    ObjectId (..),
    OtherEntry (..),
    RepoInfo (..),
    TreeItem (..),
    TreeSize (..),
    parseOthers,
  )
import HaskellReviewer.Core.RelPath
  ( BadPath (..),
    RelPath,
    parseRelPath,
    relPathBytes,
    relPathSegments,
  )
import HaskellReviewer.Core.Renames (Blob (..), DiffEntry (..))
import HaskellReviewer.Core.Root (CanonicalRoot (..))
import HaskellReviewer.Core.WorkTree
  ( CheckSettings (..),
    DiskFile (..),
    FullStat (..),
    IndexEntry (..),
    IndexKind (..),
    IndexTime (..),
    Look (..),
    Seconds (..),
    StatKind (..),
    Verdict (..),
    WorkFile (..),
    checkEntry,
    execOfMode,
    isIntentToAdd,
    parseDebugEntries,
    sizeChanged,
    statKind,
  )
import HaskellReviewer.Effects.FileSystem
  ( ListError (..),
    dirFlags,
    fileFlags,
    gone,
    logSome,
    reasonOf,
  )
import HaskellReviewer.Effects.Git
  ( Git,
    LsFilesOutput (..),
    atTop,
    checkAttr,
    coreConfig,
    gitIndexPath,
    lsFilesDebug,
    renderGitError,
  )
import HaskellReviewer.Effects.GitObjects (BlobBytes (..), ObjectReader, readBlob)
import HaskellReviewer.Effects.Log (Logger, logVerbose)
import HaskellReviewer.Effects.PosixAt (listDirFd, lstatAt, readLinkAt, withFileAt)
import System.FilePath (takeDirectory)
import System.Posix.Files.ByteString qualified as PosixFiles
import System.Posix.IO.ByteString (OpenMode (ReadOnly), closeFd, openFdAt)
import System.Posix.Types (Fd)

{- Note [Working-tree listing]

The working-tree side lists ROOT as git sees it, and decides per file
whether to read the index blob (clean) or the disk (dirty). It runs in
the listing thread, after the URL. In order:

1. @config -z --get-regexp@ for the core keys, and @rev-parse
   --git-path index@.
2. The index file's mtime, and that of each @sharedindex.*@ next to
   it: the oldest. Before ls-files: a rewrite in between can only make
   more entries racy. If we can't stat it, unknown: every entry is
   racy.
3. @ls-files --stage --debug@ and @--others@, at once. If ROOT has a
   prefix, the same two again from the top, for the changes outside
   ROOT (Note [Working tree outside ROOT]).
4. lstat of every entry, walking down from ROOT with an fd per
   directory level ('Walker'): one openat per directory, never through
   a symlink. Then the pure check (Note [Stat check] in
   "HaskellReviewer.Core.WorkTree").
5. One @check-attr@ over every path we will read from disk.
6. Read and hash the candidates and the modified files: open with
   O_NOFOLLOW|O_NONBLOCK, fstat, and it must be a regular file with the
   same inode and device as the lstat; else it changed under us: dirty,
   blob unknown. Over 'hashCap': dirty, blob unknown. The hash is of
   git's clean bytes (Note [Clean step] in "HaskellReviewer.Core.Eol").
   Same id as the index: clean, unless the file is filtered or its
   line-end rule is unsure ('decide'): then dirty, blob unknown.
7. The list, with each 'WorkFile' forced: request threads and workers
   read them (Q-RTS-BLACKHOLE). And each path's 'DiffEntry' for
   pairing (D-324): the exec bit is the index's for a clean file, or
   with core.filemode off; else lstat's (an untracked file with
   core.filemode off is not executable, as @git add@ does).

Only the first 'fileListCap' entries by path are hashed. A dirty file
under text=auto with CRLF needs its index blob, to know if git keeps
the CRs (has_crlf_in_index): read through the object reader.
-}

-- | What the working-tree side found. Every file and symlink of the
-- list has an entry in 'work', and nothing else does: submodules and
-- nested repos are not read.
data WorkTreeFiles = WorkTreeFiles
  { files :: FileList,
    -- | How to read each file and symlink of the list.
    work :: Map RelPath WorkFile,
    -- | Every path of the list but nested repos, for pairing. The blob
    -- is the 'work' one; sizes are not known.
    diffEntries :: Map RelPath DiffEntry,
    -- | Disk files with an unknown blob that pairing may hash: untracked
    -- and intent-to-add ones (no index blob to tell the line ends) with
    -- no @text@ or @crlf@ set or unset (check-attr can't tell those from
    -- literal values: 'HaskellReviewer.Core.Eol.eolSure'). The others
    -- were left unknown on purpose (a doubt about the line-end rule, a
    -- read that changed, an index blob we couldn't read, an unmerged
    -- path whose stages git may read): pairing must not guess their
    -- clean bytes.
    hashable :: Set RelPath,
    -- | The paths outside ROOT, to compare with the base's rows (D-329).
    -- Empty when ROOT is at the top. 'Nothing': not known, so no count.
    outside :: Maybe OutsideRows
  }

-- | Files bigger than this are not hashed: dirty, blob unknown. It
-- bounds the memory of the listing: 64 MiB.
hashCap :: Int
hashCap = 64 * 1024 * 1024

-- | List ROOT's working tree. See Note [Working-tree listing].
listWorkTree ::
  Logger ->
  Git ->
  RepoInfo ->
  ObjectReader ->
  CanonicalRoot ->
  IO (Either ListError WorkTreeFiles)
listWorkTree logger git info reader canon = do
  (cfgOut, indexOut) <- concurrently (coreConfig git) (gitIndexPath git)
  andThen (gitStep cfgOut >>= parsed parseCoreConfig) $ \cfg ->
    andThen (gitStep indexOut) $ \indexPath -> do
      mtime <- indexTime canon indexPath
      let settings =
            CheckSettings
              { indexMtime = mtime,
                execBit = cfg.fileMode,
                symlinks = cfg.symlinks,
                emptyBlob = emptyBlobId info.format
              }
      -- The count outside ROOT runs next to the rest.
      (outside, inRoot) <-
        concurrently
          (outsideStep logger git reader info canon cfg settings)
          (listInRoot cfg settings)
      andThen (pure inRoot) $ \(checked, attrs, hashed) -> do
        let wt = finish cfg checked attrs hashed outside
        mapM_ forceOutside outside
        _ <- evaluate (Map.size wt.files.entries)
        mapM_ forceWorkFile (Map.elems wt.work)
        _ <- evaluate (Map.foldl' (\() e -> e `seq` ()) () wt.diffEntries)
        logVerbose logger $
          "files: working tree: "
            <> showText (Map.size wt.files.entries)
            <> " entries, "
            <> showText (Map.size hashed)
            <> " hashed, "
            <> showText (Map.size (Map.filter isDisk wt.work))
            <> " read from disk"
        pure (Right wt)
  where
    -- Steps 3 to 6, for ROOT.
    listInRoot cfg settings = do
      out <- lsFilesDebug git
      andThen (gitStep out) $ \ls ->
        andThen (parsed parseDebugEntries (Right ls.staged)) $ \entries -> do
          let paths = parsePaths entries (parseOthers ls.others)
          logSome (logVerbose logger) "files: skipped bad path " "bad paths" paths.bad
          logSome (logVerbose logger) "files: skipped " "unknown modes" paths.oddModes
          checked <- checkPaths canon settings paths
          andThen (attributes git (diskPaths checked)) $ \attrs -> do
            hashed <- hashFiles reader info cfg canon (hashJobs checked attrs)
            pure (Right (checked, attrs, hashed))
    gitStep = pure . either (Left . ListGitFailed) Right
    parsed f = pure . (>>= either (Left . ListBadGitOutput) Right . f)
    isDisk = \case
      FromDisk _ -> True
      FromIndex _ -> False
    showText = Text.pack . show

-- * Steps

-- | The entries by path, with what was skipped.
data ParsedPaths = ParsedPaths
  { tracked :: Map RelPath IndexEntry,
    untracked :: Map RelPath OtherEntry,
    notUtf8 :: Int,
    bad :: [Text],
    oddModes :: [Text]
  }

-- | Paths as 'RelPath', one entry per tracked path. Bad paths and
-- unknown modes are dropped, as in browse mode.
parsePaths :: [IndexEntry] -> [OtherEntry] -> ParsedPaths
parsePaths entries others =
  ParsedPaths
    { tracked = tracked,
      untracked =
        Map.fromList
          [(p, o) | (Right p, o) <- parsedOthers, not (Map.member p tracked)],
      notUtf8 =
        length [() | (Left NotUtf8, _) <- parsedTracked]
          + length [() | (Left NotUtf8, _) <- parsedOthers],
      bad =
        [decode e.path | (Left BadSegment, e) <- parsedTracked]
          <> [decode (otherPath o) | (Left BadSegment, o) <- parsedOthers],
      oddModes =
        [ decode e.path <> " (mode " <> decode m <> ")"
        | (Right _, e) <- parsedTracked,
          IndexOther m <- [e.kind]
        ]
    }
  where
    reps = map representative (NonEmpty.groupWith (.path) entries)
    parsedTracked = [(parseRelPath e.path, e) | e <- reps]
    parsedOthers = [(parseRelPath (otherPath o), o) | o <- others]
    tracked = Map.fromList [(p, e) | (Right p, e) <- parsedTracked, known e.kind]
    decode = Text.Encoding.decodeUtf8Lenient
    otherPath = \case
      OtherFile p -> p
      OtherRepo p -> p
    known = \case
      IndexOther _ -> False
      _ -> True

-- | One tracked entry, what lstat said, and the check's verdict.
data Checked = Checked
  { entry :: IndexEntry,
    look :: Look,
    verdict :: Verdict
  }

-- | Steps 4 and the first part of 7: lstat every path, check the
-- tracked ones, make the list. Only what is on the list is kept.
data CheckedPaths = CheckedPaths
  { -- | Tracked and on the list.
    tracked :: Map RelPath Checked,
    -- | Untracked files on the list (not nested repos), with lstat's
    -- exec bit.
    untrackedFiles :: Map RelPath Exec,
    list :: FileList
  }

-- | Step 4: lstat each path in sorted order, through one 'Walker',
-- then the pure check (Note [Stat check] in
-- "HaskellReviewer.Core.WorkTree").
checkPaths :: CanonicalRoot -> CheckSettings -> ParsedPaths -> IO CheckedPaths
checkPaths canon settings paths = do
  let everyPath = Map.union (() <$ paths.tracked) (() <$ paths.untracked)
  looks <- withWalker canon $ \w -> Map.traverseWithKey (\p () -> lookPath w p) everyPath
  let checked =
        Map.intersectionWith
          (\e l -> Checked {entry = e, look = l, verdict = checkEntry settings e l})
          paths.tracked
          looks
      untrackedLooks = Map.intersectionWith (,) paths.untracked looks
      execOf = \case
        LookFound st
          | settings.execBit == TrustExecBit -> execOfMode st.mode
        _ -> NotExecutable
      trackedKinds = Map.mapMaybe (\c -> kindFor c.entry c.verdict c.look) checked
      untrackedKinds = Map.mapMaybe (uncurry untrackedKind) untrackedLooks
      fl =
        mkFileList
          FromGit
          paths.notUtf8
          (Map.toList trackedKinds <> Map.toList untrackedKinds)
      kept = Map.keysSet fl.entries
      isFile = \case
        (OtherFile _, _) -> True
        (OtherRepo _, _) -> False
  pure
    CheckedPaths
      { tracked = Map.restrictKeys checked kept,
        untrackedFiles =
          execOf . snd <$> Map.restrictKeys (Map.filter isFile untrackedLooks) kept,
        list = fl
      }

-- | The paths we read from disk, so the ones check-attr must tell
-- about: tracked and not clean by stat, and untracked files.
diskPaths :: CheckedPaths -> [RelPath]
diskPaths c =
  Set.toAscList
    ( Map.keysSet (Map.filter (fromDisk . (.verdict)) c.tracked)
        <> Map.keysSet c.untrackedFiles
    )
  where
    fromDisk v = v `elem` [Candidate, Modified, Unhashed]

-- | Step 5: one check-attr over these paths. Each one must come back.
attributes :: Git -> [RelPath] -> IO (Either ListError (Map RelPath Attrs))
attributes _ [] = pure (Right Map.empty)
attributes git paths = do
  result <- checkAttr git attrNames (map relPathBytes paths)
  pure $ case result of
    Left e -> Left (ListGitFailed e)
    Right out -> case parseCheckAttr out of
      Left e -> Left (ListBadGitOutput e)
      Right attrs ->
        case traverse (\p -> (p,) <$> Map.lookup (relPathBytes p) attrs) paths of
          Nothing -> Left (ListBadGitOutput "check-attr: a path is missing")
          Just found -> Right (Map.fromList found)

-- | A file or symlink to read and hash.
data HashJob = HashJob
  { entry :: IndexEntry,
    verdict :: Verdict,
    stat :: FullStat,
    attrs :: Attrs
  }

-- | The candidates and modified entries that lstat saw as a file or
-- symlink. A candidate always is one: its type matched the index.
hashJobs :: CheckedPaths -> Map RelPath Attrs -> Map RelPath HashJob
hashJobs c attrs = Map.mapMaybe id (Map.intersectionWith job c.tracked attrs)
  where
    job ch a = case ch.look of
      LookFound st
        | ch.verdict `elem` [Candidate, Modified],
          statKind st `elem` [StatRegular, StatSymlink] ->
            Just HashJob {entry = ch.entry, verdict = ch.verdict, stat = st, attrs = a}
      _ -> Nothing

-- | Step 6: read and hash, walking again in sorted order.
hashFiles ::
  ObjectReader ->
  RepoInfo ->
  CoreConfig ->
  CanonicalRoot ->
  Map RelPath HashJob ->
  IO (Map RelPath (HashJob, WorkFile))
hashFiles reader info cfg canon jobs =
  withWalker canon $ \w ->
    Map.traverseWithKey
      ( \p j -> do
          r <- withDirOf w p (\fd name -> readForHash fd name j.stat)
          (j,) <$> decide reader info cfg j r
      )
      jobs

-- | Step 7: the work map, and the list with dirty kinds from disk.
finish ::
  CoreConfig ->
  CheckedPaths ->
  Map RelPath Attrs ->
  Map RelPath (HashJob, WorkFile) ->
  Maybe OutsideRows ->
  WorkTreeFiles
finish cfg c attrs hashed outside =
  WorkTreeFiles
    { files = list,
      work = work,
      diffEntries =
        Map.union
          (Map.mapMaybeWithKey diffEntry work)
          (Map.mapMaybe submodule list.entries),
      outside = outside,
      hashable =
        Map.keysSet
          ( Map.filter
              sureRule
              ( Map.restrictKeys
                  attrs
                  ( Map.keysSet c.untrackedFiles
                      <> Map.keysSet (Map.filter intentToAdd c.tracked)
                  )
              )
          )
    }
  where
    list = c.list {entries = Map.union diskKinds c.list.entries}
    diffEntry p wf =
      let blob = Blob {oid = workBlob wf, size = Nothing, statDirty = sizeOnly p wf}
       in case Map.lookup p list.entries of
            Just EntrySymlink -> Just (Symlink blob)
            Just EntryFile -> Just (File (execAt p wf) blob)
            _ -> Nothing
    -- A new size but the index's clean bytes: git says modified, so we
    -- do too (D-318). Any other dirty file has its own id to compare.
    sizeOnly p wf = case (Map.lookup p c.tracked, wf) of
      (Just ch, FromDisk d)
        | ch.verdict == Modified,
          LookFound st <- ch.look ->
            sizeChanged ch.entry st && d.blob == Just ch.entry.oid
      _ -> False
    workBlob = \case
      FromIndex o -> Just o
      FromDisk d -> d.blob
    submodule = \case
      EntrySubmodule (CommitId o) -> Just (Submodule (ObjectId o))
      _ -> Nothing
    -- See step 7 of Note [Working-tree listing].
    execAt p wf = case (Map.lookup p c.tracked, wf) of
      (Just ch, FromIndex _) -> indexExec ch.entry
      (Just ch, FromDisk _)
        | cfg.fileMode == TrustExecBit,
          LookFound st <- ch.look,
          statKind st == StatRegular ->
            execOfMode st.mode
        | otherwise -> indexExec ch.entry
      (Nothing, _) -> Map.findWithDefault NotExecutable p c.untrackedFiles
    intentToAdd ch =
      ch.verdict == Unhashed && ch.entry.stage == 0 && isIntentToAdd ch.entry
    sureRule a = all (`notElem` [AttrSet, AttrUnset]) [a.text, a.crlf]
    indexExec e = case e.kind of
      IndexRegular x -> x
      _ -> NotExecutable
    unhashed a =
      FromDisk
        DiskFile
          { blob = Nothing,
            eol = eolOf (eolRule cfg.autocrlf a),
            filtered = filtering cfg a
          }
    clean = Map.mapMaybe cleanFile c.tracked
    cleanFile ch
      | ch.verdict == StatClean && fileLike ch.entry = Just (FromIndex ch.entry.oid)
      | otherwise = Nothing
    -- Unhashed, and modified ones we can't read (a FIFO, say): the
    -- modified ones we could read are in 'hashed', which wins.
    notHashed =
      Map.intersectionWith
        (\_ a -> unhashed a)
        (Map.filter ((`elem` [Modified, Unhashed]) . (.verdict)) c.tracked)
        attrs
    work =
      Map.unions
        [ snd <$> hashed,
          clean,
          notHashed,
          unhashed <$> Map.restrictKeys attrs (Map.keysSet c.untrackedFiles)
        ]
    -- A clean symlink entry that is a plain file on disk (core.symlinks
    -- off) shows as a file once dirty. Keys are on the list already.
    diskKinds = Map.mapMaybe diskKindOf hashed
    diskKindOf (j, wf) = case wf of
      FromDisk _ -> Just (diskKind j.stat)
      FromIndex _ -> Nothing
    fileLike e = case e.kind of
      IndexRegular _ -> True
      IndexSymlink -> True
      _ -> False

-- * Outside ROOT

{- Note [Working tree outside ROOT]

When ROOT is in a subdir, the changes outside it are only counted (D-43,
D-329). The same two ls-files calls run once more with cwd at the top of
the work tree (ROOT minus the prefix levels), at the same time as the
ones in ROOT (step 3 of Note [Working-tree listing]). Rows under the
prefix are dropped. The rest are lstat'ed with a 'Walker' from the top
and the same 'checkEntry' (at most 'fileListCap' + 1 tracked paths).

The result is 'OutsideRows' like a commit side's, to be compared with
the base's:

- a clean entry: its index (mode, oid) row;
- a Modified or Unhashed entry, and an untracked file: a dirty path;
- a deleted entry: nothing, so it counts only if the base has the path;
- a Candidate (racy, or the stat differs: all of them after a clone) is
  hashed as in ROOT: check-attr from the top, the same clean step. Clean
  by hash: an index row. Filtered, unsure or unreadable: dirty. At most
  'outsideBudgetFiles' files and 'outsideBudgetBytes' bytes; the
  Candidates past that are dirty, so the count may be too high (logged);
- a tracked path that is not UTF-8: its index row. The walker only
  takes UTF-8 segments, so an edit of such a file is missed.

A failure of the top-level calls (a time limit, a bad output), or a ROOT
that does not end with the prefix (a Unicode form, a case): not known,
'Nothing', logged. It never fails the listing.

The rows keep slices of the whole ls-files output alive for the session,
as the commit side's do with ls-tree.
-}

-- | At most this many Candidates outside ROOT are hashed: 10,000.
outsideBudgetFiles :: Int
outsideBudgetFiles = 10_000

-- | At most this many bytes of them (by lstat size): 64 MiB.
outsideBudgetBytes :: Int64
outsideBudgetBytes = 64 * 1024 * 1024

-- | The top of the work tree: ROOT without as many levels as the
-- prefix (like @libs/a/@) has. 'Nothing' if ROOT does not end with it.
stripPrefixLevels :: ByteString -> CanonicalRoot -> Maybe CanonicalRoot
stripPrefixLevels prefix canon
  | BS.null prefix = Just canon
  | not (("/" <> BS.init prefix) `BS.isSuffixOf` canon.bytes) = Nothing
  | otherwise =
      Just
        CanonicalRoot
          { path = iterate takeDirectory canon.path !! levels,
            bytes = iterate parentOf canon.bytes !! levels
          }
  where
    levels = length (BS.split 0x2f (BS.init prefix))
    parentOf b = case BS.breakEnd (== 0x2f) b of
      (d, _) | BS.length d > 1 -> BS.init d
      _ -> "/"

-- | What one tracked path outside ROOT is, as far as the count goes.
data Standing = Same | Changed | Gone
  deriving (Eq, Show)

-- | The rows outside ROOT, if ROOT has a prefix: ls-files from the
-- top, lstat, check-attr and hashing of the Candidates. 'Nothing': not
-- known. Timed as a whole.
outsideStep ::
  Logger ->
  Git ->
  ObjectReader ->
  RepoInfo ->
  CanonicalRoot ->
  CoreConfig ->
  CheckSettings ->
  IO (Maybe OutsideRows)
outsideStep logger git reader info canon cfg settings
  | BS.null info.prefix = pure (Just (mkOutsideRows False Map.empty Set.empty))
  | otherwise = do
      t0 <- getMonotonicTimeNSec
      result <- run
      t1 <- getMonotonicTimeNSec
      case result of
        Left why -> do
          logVerbose logger ("files: outside ROOT not known: " <> why)
          pure Nothing
        Right (rows, left) -> do
          logVerbose logger $
            "files: outside ROOT: "
              <> showText (Map.size rows.rows + Set.size rows.dirty)
              <> " rows, "
              <> showText left
              <> " racy not hashed, "
              <> showText ((t1 - t0) `div` 1_000_000)
              <> " ms"
          pure (Just rows)
  where
    run = case stripPrefixLevels info.prefix canon of
      Nothing -> pure (Left "ROOT does not end with the prefix")
      Just top ->
        lsFilesDebug (atTop top.path git) >>= \case
          Left e -> pure (Left (renderGitError e))
          Right ls -> case parseDebugEntries ls.staged of
            Left e -> pure (Left e)
            Right entries -> countOutside git reader info cfg settings top entries ls
    showText :: (Show a) => a -> Text
    showText = Text.pack . show

-- | Count the changes outside ROOT, and how many Candidates were left
-- unhashed (counted as changed).
countOutside ::
  Git ->
  ObjectReader ->
  RepoInfo ->
  CoreConfig ->
  CheckSettings ->
  CanonicalRoot ->
  [IndexEntry] ->
  LsFilesOutput ->
  IO (Either Text (OutsideRows, Int))
countOutside git reader info cfg settings top entries ls = do
  looks <-
    withWalker top $ \w ->
      Map.traverseWithKey (\r _ -> lookPath w r) utf8
  let checked =
        Map.intersectionWith (\e l -> (e, l, checkEntry settings e l)) utf8 looks
      racy =
        [ (r, (e, st))
        | (r, (e, LookFound st, Candidate)) <- Map.toList checked,
          statKind st `elem` [StatRegular, StatSymlink]
        ]
      chosen = withinBudget racy
  attrs <- attributes (atTop top.path git) (map fst chosen)
  case attrs of
    Left e -> pure (Left (renderListError e))
    Right as -> do
      hashed <-
        hashFiles reader info cfg top $
          Map.fromList
            [ (r, HashJob {entry = e, verdict = Candidate, stat = st, attrs = a})
            | (r, (e, st)) <- chosen,
              Just a <- [Map.lookup r as]
            ]
      pure (Right (counted checked racy hashed))
  where
    renderListError = \case
      ListGitFailed g -> renderGitError g
      ListBadGitOutput t -> t
      ListCrashed t -> t
    counted checked racy hashed =
      ( outsideFromStandings tooMany (standings checked hashed) untracked,
        length racy - Map.size hashed
      )
    standing hashed r (_, _, v) = case v of
      Deleted -> Gone
      StatClean -> Same
      Candidate -> case Map.lookup r hashed of
        Just (_, FromIndex _) -> Same
        _ -> Changed
      _ -> Changed
    standings checked hashed =
      Map.fromList $
        [ (relPathBytes r, (e, standing hashed r c))
        | (r, c@(e, _, _)) <- Map.toList checked
        ]
          <> [(e.path, (e, Same)) | e <- odd']
    outsideOf p = not (info.prefix `BS.isPrefixOf` p)
    allTracked =
      Map.fromList
        [ (e.path, e)
        | g <- NonEmpty.groupWith (.path) (filter (outsideOf . (.path)) entries),
          let e = representative g
        ]
    tooMany = Map.size allTracked > fileListCap
    -- Only the first paths can be in the result.
    parsed =
      [(parseRelPath p, e) | (p, e) <- Map.toList (Map.take (fileListCap + 1) allTracked)]
    utf8 = Map.fromList [(r, e) | (Right r, e) <- parsed]
    odd' = [e | (Left _, e) <- parsed]
    untracked =
      [ p
      | o <- parseOthers ls.others,
        let p = otherPath o,
        outsideOf p,
        Map.notMember p allTracked
      ]
    otherPath = \case
      OtherFile p -> p
      OtherRepo p -> p

-- | The Candidates to hash: the first ones that fit the budget.
withinBudget :: [(a, (IndexEntry, FullStat))] -> [(a, (IndexEntry, FullStat))]
withinBudget = go (0 :: Int) 0
  where
    go _ _ [] = []
    go n bytes (x@(_, (_, st)) : rest)
      | n >= outsideBudgetFiles = []
      -- Too big: counted as changed, and the next ones may fit.
      | tooBig bytes st = go n bytes rest
      | otherwise = x : go (n + 1) (bytes + st.size) rest
    tooBig bytes st =
      st.size > fromIntegral hashCap || bytes + st.size > outsideBudgetBytes

-- | The rows from what each tracked path is, and the untracked files.
-- The flag says the caller cut the tracked paths already.
outsideFromStandings ::
  Bool -> Map ByteString (IndexEntry, Standing) -> [ByteString] -> OutsideRows
outsideFromStandings cut standings untracked =
  mkOutsideRows cut rows (Set.fromList (changed <> map BS.copy untracked))
  where
    -- Copied, so the whole ls-files output is not kept alive.
    rows = Map.mapKeysMonotonic BS.copy (Map.mapMaybe sameRow standings)
    sameRow (e, s) = if s == Same then Just (indexItem e) else Nothing
    changed = [BS.copy p | (p, (_, Changed)) <- Map.toList standings]

-- | The row of a clean entry: the index's mode and blob.
indexItem :: IndexEntry -> TreeItem
indexItem e = case e.kind of
  IndexRegular x -> ItemBlob x (blob e.oid)
  IndexSymlink -> ItemSymlink (blob e.oid)
  IndexGitlink -> ItemGitlink e.oid
  IndexOther m -> ItemOther (BS.copy m)
  where
    blob o = BlobItem {oid = o, size = SizeNotListed}

-- | Force the rows before the fill: request threads read them
-- (Q-RTS-BLACKHOLE).
forceOutside :: OutsideRows -> IO ()
forceOutside o = do
  _ <- evaluate o.truncated
  _ <- evaluate (Set.size o.dirty)
  () <$ evaluate (Map.foldl' (\() i -> forceItem i) () o.rows)
  where
    forceItem = \case
      ItemBlob x b -> x `seq` oidOf b.oid
      ItemSymlink b -> oidOf b.oid
      ItemGitlink i -> oidOf i
      ItemOther m -> m `seq` ()
    oidOf (ObjectId i) = i `seq` ()

-- * Helpers

-- | One entry per path: an unmerged path has several. Prefer stage 2
-- ("ours"), as git does for the index blob of a conflict.
representative :: NonEmpty IndexEntry -> IndexEntry
representative (e :| []) = e
representative g@(e :| _) = case filter ((== 2) . (.stage)) (NonEmpty.toList g) of
  o : _ -> o
  [] -> e

-- | The list kind of a tracked entry, or 'Nothing' if it is not on the
-- side. Clean: from the index. Dirty: from disk.
kindFor :: IndexEntry -> Verdict -> Look -> Maybe EntryKind
kindFor e v look = case v of
  Deleted -> Nothing
  StatClean -> Just (indexKind e)
  Candidate -> Just (indexKind e)
  _ -> case look of
    LookFound st -> Just (diskKind st)
    _ -> Just (indexKind e)

indexKind :: IndexEntry -> EntryKind
indexKind e = case e.kind of
  IndexSymlink -> EntrySymlink
  IndexGitlink -> let ObjectId o = e.oid in EntrySubmodule (CommitId o)
  _ -> EntryFile

-- | A dirty entry's kind. Not a file or symlink (a FIFO, say): a file,
-- which can't be read (a 404).
diskKind :: FullStat -> EntryKind
diskKind st = case statKind st of
  StatSymlink -> EntrySymlink
  _ -> EntryFile

-- | An untracked entry, if it is still there and of a kind we list.
untrackedKind :: OtherEntry -> Look -> Maybe EntryKind
untrackedKind o look = case (o, look) of
  (OtherRepo _, LookFound st) | statKind st == StatDir -> Just EntryNestedRepo
  (OtherFile _, LookFound st) -> case statKind st of
    StatRegular -> Just EntryFile
    StatSymlink -> Just EntrySymlink
    _ -> Nothing
  -- Doubt: listed. A read then fails.
  (OtherFile _, LookFailed _) -> Just EntryFile
  _ -> Nothing

-- | How to clean a dirty file when we don't know the index blob.
eolOf :: EolRule -> CleanEol
eolOf = \case
  EolKeep -> KeepRaw
  EolText -> DropCrBeforeLf
  EolAuto -> AutoOnRead

-- | Step 6 for one entry: clean, or how to read it from disk. Doubt
-- is dirty: a filtered file is never clean by hash (we can't run its
-- filter), nor is one whose line-end rule we can't be sure of
-- ('eolSure'). When only the index blob can settle the rule, we read
-- it (B-4).
decide :: ObjectReader -> RepoInfo -> CoreConfig -> HashJob -> ReadResult -> IO WorkFile
decide reader info cfg j = \case
  ReadLinkTarget t -> do
    let oid = blobId info.format t
    pure $
      if candidate && oid == j.entry.oid
        then FromIndex j.entry.oid
        else FromDisk DiskFile {blob = Just oid, eol = KeepRaw, filtered = Unfiltered}
  ReadBytes b
    | filt == Filtered -> pure unknown
    | sure Nothing -> case cleanForms rule b of
        OneForm f -> do
          let oid = blobId info.format f
          pure $
            if candidate && oid == j.entry.oid
              then FromIndex j.entry.oid
              else known oid (eolOf rule)
        AutoForms raw converted
          | candidate && j.entry.oid `elem` map (blobId info.format) [raw, converted] ->
              pure (FromIndex j.entry.oid)
          -- Dirty: git keeps the CRs if the index blob has CRLF.
          | otherwise -> maybe noBlob (settled b) <$> indexCrlf
    | any (sure . Just) [True, False] -> do
        crlf <- indexCrlf
        pure $ case crlf of
          Just c | sure (Just c) -> settled b c
          _ -> unknown
    | otherwise -> pure unknown
    where
      sure c = eolSure cfg.autocrlf j.attrs c b
  ReadTooBig -> pure unknown
  ReadChanged _ -> pure unknown
  where
    candidate = j.verdict == Candidate
    rule = eolRule cfg.autocrlf j.attrs
    filt = filtering cfg j.attrs
    known oid eol = FromDisk DiskFile {blob = Just oid, eol = eol, filtered = filt}
    unknown = FromDisk DiskFile {blob = Nothing, eol = eolOf rule, filtered = filt}
    noBlob = FromDisk DiskFile {blob = Nothing, eol = KeepRaw, filtered = filt}
    sizeOf bb = let FileSize n = bb.size in n
    -- 'hasCrlfInIndex' of the index blob; 'Nothing' if we can't read it.
    indexCrlf = do
      blob <- readBlob reader hashCap j.entry.oid
      pure $ case blob of
        Right bb | BS.length bb.bytes == sizeOf bb -> Just (hasCrlfInIndex bb.bytes)
        _ -> Nothing
    -- The rule is sure once we know the index blob.
    settled b c =
      let oid = blobId info.format (cleanWith c (cleanForms rule b))
          eol = case rule of
            EolAuto | c -> KeepRaw
            _ -> eolOf rule
       in if candidate && oid == j.entry.oid
            then FromIndex j.entry.oid
            else known oid eol

-- | Force a work file and everything in it.
forceWorkFile :: WorkFile -> IO ()
forceWorkFile = \case
  FromIndex (ObjectId o) -> () <$ evaluate o
  FromDisk d -> do
    _ <- evaluate d
    case d.blob of
      Just (ObjectId o) -> () <$ evaluate o
      Nothing -> pure ()

-- | The oldest mtime of the index file and its shared index files.
-- Unknown if any of it fails. The path is relative to ROOT, or
-- absolute.
indexTime :: CanonicalRoot -> ByteString -> IO IndexTime
indexTime canon raw = do
  result <- try @IOException $ do
    st <- PosixFiles.getFileStatus path
    names <- bracket (openFdAt Nothing dir ReadOnly dirFlags) closeFd listDirFd
    shared <-
      mapM
        (\n -> PosixFiles.getFileStatus (dir <> "/" <> n))
        (filter ("sharedindex." `BS.isPrefixOf`) names)
    pure (IndexTime (minimum (map seconds (st : shared))))
  pure (either (const IndexTimeUnknown) id result)
  where
    path
      | "/" `BS.isPrefixOf` raw = raw
      | otherwise = canon.bytes <> "/" <> raw
    dir = case BS.breakEnd (== 0x2f) path of
      (d, _) | BS.length d > 1 -> BS.init d
      _ -> "/"
    -- Cut to 32 bits, as git keeps it.
    seconds st = let CTime t = PosixFiles.modificationTime st in Seconds (fromIntegral t)

-- * Walking

-- | Open directories along a walk, one fd per level, never through a
-- symlink (Note [Posix at] in "HaskellReviewer.Effects.PosixAt"). Paths
-- in sorted order reuse the open ones.
newtype Walker = Walker (IORef [Frame])

-- | One open (or failed) directory, from ROOT.
data Frame = Frame
  { dir :: [Text],
    fd :: Either IOException Fd
  }

-- | Open ROOT, run, close every fd.
withWalker :: CanonicalRoot -> (Walker -> IO a) -> IO a
withWalker canon = bracket open close
  where
    open = mask_ $ do
      r <- try @IOException (openFdAt Nothing canon.bytes ReadOnly dirFlags)
      Walker <$> newIORef [Frame {dir = [], fd = r}]
    close (Walker ref) = readIORef ref >>= closeFrames

-- | Close every frame, even if one close throws; then throw the first
-- error. See Note [Fd ownership] in "HaskellReviewer.Effects.PosixAt".
closeFrames :: [Frame] -> IO ()
closeFrames frames = do
  rs <- mapM (try @IOException . closeFrame) frames
  mapM_ throwIO (take 1 (lefts rs))
  where
    closeFrame f = either (const (pure ())) closeFd f.fd

-- | The fd of a directory under ROOT.
dirFd :: Walker -> [Text] -> IO (Either IOException Fd)
dirFd (Walker ref) want = do
  frames <- readIORef ref
  let (done, kept) = span (\f -> not (f.dir `isPrefixOf` want)) frames
  -- Out of the ref first, masked: a cancel must not leave a closed fd
  -- for withWalker to close again. See Note [Fd ownership] in
  -- "HaskellReviewer.Effects.PosixAt".
  mask_ (writeIORef ref kept >> closeFrames done)
  descend
  where
    descend =
      readIORef ref >>= \case
        [] -> pure (Left (userError "no root"))
        top : _ -> case top.fd of
          Left e -> pure (Left e)
          Right fd -> case drop (length top.dir) want of
            [] -> pure (Right fd)
            next : _ -> do
              mask_ $ do
                r <-
                  try @IOException $
                    openFdAt (Just fd) (Text.Encoding.encodeUtf8 next) ReadOnly dirFlags
                modifyRef (Frame {dir = top.dir <> [next], fd = r} :)
              descend
    modifyRef f = readIORef ref >>= writeIORef ref . f

-- | Run with the fd of the path's directory and its last name. A
-- failure to get there is given to the action as an error.
withDirOf ::
  Walker -> RelPath -> (Fd -> ByteString -> IO ReadResult) -> IO ReadResult
withDirOf w p k = do
  let (dirs, name) = splitPath p
  r <- dirFd w dirs
  case r of
    Left e -> pure (ReadChanged (reasonOf e))
    Right fd -> k fd name

-- | lstat a path under ROOT. See 'Look'.
lookPath :: Walker -> RelPath -> IO Look
lookPath w p = do
  let (dirs, name) = splitPath p
  r <- dirFd w dirs
  case r of
    Left e -> pure (failed e)
    Right fd -> either failed LookFound <$> try @IOException (lstatAt fd name)
  where
    failed e
      | gone e = LookGone
      | otherwise = LookFailed (reasonOf e)

-- | The directories of a path, and its last name.
splitPath :: RelPath -> ([Text], ByteString)
splitPath p = case reverse (relPathSegments p) of
  name : dirs -> (reverse dirs, Text.Encoding.encodeUtf8 name)
  -- A RelPath has at least one segment.
  [] -> error "splitPath: a RelPath with no segment"

-- * Reading

-- | What a read for hashing gave.
data ReadResult
  = -- | A regular file's bytes, all of them.
    ReadBytes ByteString
  | -- | A symlink's target.
    ReadLinkTarget ByteString
  | -- | Over 'hashCap'.
    ReadTooBig
  | -- | Not the file the lstat saw, or gone, or an error.
    ReadChanged Text
  deriving (Eq, Show)

-- | Read a name in a directory for hashing. It must still be what the
-- lstat saw: a regular file with the same inode and device, or a
-- symlink.
readForHash :: Fd -> ByteString -> FullStat -> IO ReadResult
readForHash dir name st = case statKind st of
  StatSymlink ->
    either (ReadChanged . reasonOf) ReadLinkTarget
      <$> try @IOException (readLinkAt dir name)
  StatRegular -> do
    result <- try @IOException . withFileAt dir name fileFlags same $ \h now -> do
      let size = fromIntegral (PosixFiles.fileSize now) :: Int
      if size > hashCap
        then pure ReadTooBig
        else do
          -- The fstat size, not the cap: hGet allocates all it may
          -- read up front.
          bytes <- BS.hGet h size
          more <- BS.hGetSome h 1
          pure $
            if BS.length bytes /= size || not (BS.null more)
              then ReadChanged "size changed while reading"
              else ReadBytes bytes
    pure (either (ReadChanged . reasonOf) (fromMaybe (ReadChanged "swapped")) result)
  _ -> pure (ReadChanged "not a file")
  where
    same now =
      PosixFiles.isRegularFile now
        && fromIntegral (PosixFiles.fileID now) == st.ino
        && fromIntegral (PosixFiles.deviceID now) == st.dev

-- * Internal

-- | Run the next step on success.
andThen :: IO (Either e a) -> (a -> IO (Either e b)) -> IO (Either e b)
andThen m k = m >>= either (pure . Left) k
