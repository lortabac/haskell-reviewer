-- | A start-up run (plan §2.1): from the spawn to "UI usable", one
-- on-demand module page while indexing, the end of indexing, idle
-- memory, stop. In diff mode (D-357) the UI's first page is on head,
-- and @api\/session@ is part of "UI usable". Diff mode also waits for
-- the Changes answer (D-395). Results are forced as they are made: see
-- Note [Keep no bodies] in "Bench.Run".
module Bench.Startup
  ( -- * Types
    StartupRun (..),
    UiParts (..),
    StartupChanges (..),
    ChangesSpans (..),
    OnDemand (..),
    FileList (..),
    FileSource (..),

    -- * Running
    runStartup,
  )
where

import Bench.Changes (ChangesKind (..), Pending, parseChangesKind)
import Bench.ChangesRun (checkChangesKind)
import Bench.Http (Gzip (..), HttpResponse (..))
import Bench.IndexLog (DiffLog, IndexDone)
import Bench.Machine (LoadAvg, getLoadAvg)
import Bench.Mode (Mode (..), Side, diffSide, modeSides)
import Bench.ModuleList
  ( OnDemandStatus,
    OnDemandTimes (..),
    Sample (..),
    onDemandStatus,
    parseModuleList,
  )
import Bench.Queries (SearchAnswer (..), parseSearchAnswer, queries)
import Bench.RtsStats (RtsStats)
import Bench.Run
  ( ChangesAt (..),
    DoneAt (..),
    Ended (..),
    ProcMemory (..),
    RunError,
    Session (..),
    SessionConfig,
    Timed (..),
    awaitChanges,
    awaitDone,
    failWith,
    getApi,
    getPath,
    procMemory,
    readDiffLog,
    requireRts,
    traceSpans,
    withSession,
  )
import Bench.Shell (assetPaths)
import Bench.Url
  ( changesPath,
    diffFilesPath,
    filesPath,
    indexingPath,
    modulePath,
    modulesPath,
    searchPath,
    sessionPath,
  )
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async
  ( Async,
    Concurrently (..),
    mapConcurrently,
    race,
    wait,
    withAsync,
  )
import Control.Concurrent.MVar (readMVar)
import Control.Monad (unless, when)
import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Server.CborJson (cborToJson, renderCborJsonError)
import System.Timeout (timeout)

-- * Types

-- | Everything one start-up run measures. @...Us@ fields are
-- microseconds since right before the spawn (exec and RTS init
-- included, D-85), unless they say otherwise.
data StartupRun = StartupRun
  { urlUs :: Integer,
    -- | First 200 on @GET \/\<token\>\/@: "accepting".
    serveUs :: Integer,
    filesUs :: Integer,
    -- | The last of: the shell, its assets, the preferences, the module
    -- tree, the first search, the module page. See 'UiParts'. Over
    -- HTTP only, so a lower bound for a real browser (D-215).
    uiUsableUs :: Integer,
    parts :: UiParts,
    -- | Bytes on the wire for all of "UI usable" (gzipped where the
    -- server gzips).
    uiWireBytes :: Int,
    -- | Was the first search's answer partial?
    searchPartial :: Bool,
    -- | 'Nothing' if the project has no module we parse.
    onDemand :: Maybe OnDemand,
    -- | When the done line came.
    doneUs :: Integer,
    done :: IndexDone,
    startupSpanUs :: Maybe Integer,
    filesSpanUs :: Maybe Integer,
    indexingSpanUs :: Maybe Integer,
    -- | Diff mode only: the @pairing@ span.
    pairingSpanUs :: Maybe Integer,
    -- | 1 s after the done line; Linux only.
    idleRssBytes :: Maybe Integer,
    hwmBytes :: Maybe Integer,
    loadAvg :: Maybe LoadAvg,
    -- | From the stop signal to exit.
    stopUs :: Integer,
    rts :: RtsStats,
    files :: FileList,
    -- | The diff-mode log lines (D-358); all 'Nothing' in browse mode.
    diffLog :: DiffLog,
    -- | Diff mode only (D-395).
    changes :: Maybe StartupChanges
  }

-- | When the Changes answer was there (D-395). The run waits for the
-- product's @changes:@ line, then asks @api\/changes@: a lower bound,
-- as the client asks again at most once a second (D-286).
data StartupChanges = StartupChanges
  { -- | @api\/changes@ sent with the UI's first requests: 'Nothing' if
    -- it was ready already, else how far the changed modules were.
    atUi :: Maybe Pending,
    -- | When the line came, since start.
    lineUs :: !Integer,
    -- | The end of the fetch after it, since start.
    readyUs :: !Integer,
    -- | The fetch, from request to the last byte.
    requestUs :: !Integer,
    wireBytes :: !Int,
    spans :: !ChangesSpans
  }

-- | The changes job's trace spans (D-386).
data ChangesSpans = ChangesSpans
  { waited :: Maybe Integer,
    total :: Maybe Integer,
    lines :: Maybe Integer,
    match :: Maybe Integer,
    renames :: Maybe Integer,
    other :: Maybe Integer,
    encode :: Maybe Integer
  }

-- | When each part of "UI usable" was there. The assets go out right
-- after the shell; the API requests after a look at @api\/indexing@,
-- all at once, like a browser's requests.
data UiParts = UiParts
  { assetsUs :: !Integer,
    prefsUs :: !Integer,
    -- | Diff mode only: the client waits for it (D-332).
    sessionUs :: !(Maybe Integer),
    modulesUs :: !Integer,
    searchUs :: !Integer,
    moduleUs :: !(Maybe Integer),
    -- | Diff mode only. Sent with the others (the client asks at once),
    -- but not part of "UI usable".
    diffFilesUs :: !(Maybe Integer),
    -- | Its own request time, from request to the last byte.
    diffFilesRequestUs :: !(Maybe Integer),
    -- | The side of the module page; 'Nothing' in browse mode or with
    -- no page. In diff mode UI usable is over head's runs (D-395).
    moduleSide :: !(Maybe Side)
  }

-- | The module page asked for while indexing.
data OnDemand = OnDemand
  { sample :: !Sample,
    -- | From request to the last byte (not since start).
    us :: !Integer,
    status :: !OnDemandStatus,
    -- | ready + failed from @api\/indexing@ just before, of total. Both
    -- sides summed in diff mode.
    doneBefore :: !Int,
    total :: !Int
  }

-- | @api\/files@ of the first side: how many entries, and where from.
data FileList = FileList
  { count :: !Int,
    source :: FileSource
  }

-- | Where the product read the file list from (@api\/files\/tree@'s
-- @source@ field).
data FileSource = FromGit | FromDisk
  deriving (Eq, Show)

-- * Running

-- | One run. The sample is the module page to ask for while indexing.
runStartup :: SessionConfig -> Mode -> Maybe Sample -> IO (Either RunError StartupRun)
runStartup cfg mode sample = (>>= finish) <$> withSession cfg (steps mode sample)
  where
    finish (build, ended) = build ended <$> requireRts ended

-- | What the API part of "UI usable" got back.
data ApiAnswers = ApiAnswers
  { progress :: Progress,
    prefs :: Timed,
    modules :: Timed,
    search :: Timed,
    modulePage :: Maybe Timed,
    files :: Timed,
    -- | Diff mode only.
    session :: Maybe Timed,
    -- | Diff mode only.
    diffFiles :: Maybe Timed,
    -- | Diff mode only: as the client's docs page asks (D-395).
    changes :: Maybe Timed
  }

steps :: Mode -> Maybe Sample -> Session -> IO (Ended -> RtsStats -> StartupRun)
steps mode sample s = do
  shell <- getApi s Gzip ""
  ok "/" shell
  let assets = assetPaths shell.response.body
  when (null assets) $ failWith "/: no assets in the shell"

  -- The assets go out at once, like a browser's. Next to them, first
  -- a look at indexing (if it's done already, the module page below is
  -- not on demand; this waits for the file list, like every API
  -- route), then the API requests the first page needs.
  (assetTs, api) <-
    runConcurrently $
      (,)
        <$> Concurrently (mapConcurrently (getPath s Gzip) assets)
        <*> Concurrently (apiRequests mode sample s)

  mapM_ (\(p, t) -> ok p t) (zip assets assetTs)
  mapM_ (\t -> unless (BS.length t.response.body > 0) (failWith "empty asset")) assetTs
  ok "prefs" api.prefs
  _ <- decodeJson "prefs" api.prefs
  ok "modules" api.modules
  either
    (failWith . ("modules: " <>) . show)
    (const (pure ()))
    (parseModuleList api.modules.response.body)
  ok "search" api.search
  answer <-
    either (failWith . ("search: " <>) . show) pure $
      parseSearchAnswer api.search.response.body
  sequence_ (checkModulePage <$> sample <*> api.modulePage)
  ok "files" api.files
  fileList <- checkFilesBody api.files.response.body
  mapM_ (\t -> ok "session" t >> decodeJson "session" t) api.session
  mapM_ (\t -> ok "diff-files" t >> decodeJson "diff-files" t) api.diffFiles
  mapM_ (ok "changes") api.changes

  let uiSet =
        [shell, api.prefs, api.modules, api.search]
          <> assetTs
          <> maybe [] pure api.modulePage
          <> maybe [] pure api.session
      assetsUs = maximum (map (.endUs) assetTs)
      !parts =
        UiParts
          { assetsUs = assetsUs,
            prefsUs = api.prefs.endUs,
            sessionUs = fmapStrict (.endUs) api.session,
            modulesUs = api.modules.endUs,
            searchUs = api.search.endUs,
            moduleUs = fmapStrict (.endUs) api.modulePage,
            diffFilesUs = fmapStrict (.endUs) api.diffFiles,
            diffFilesRequestUs = fmapStrict (.us) api.diffFiles,
            moduleSide = do
              m <- sample
              _ <- api.modulePage
              diffSide m.side
          }

  -- Diff mode: the Changes answer, fetched once the line comes. The
  -- fetch can fall in the idle window below; the sample is still 1 s
  -- after done. The 120 s limit counts from done, as in the other runs:
  -- wait for the line or done, whichever comes first.
  let fetchChanges = do
        _ <- race (readMVar s.changes) (awaitDone s)
        c <- awaitChanges s
        t <- getApi s Gzip changesPath
        pure (c, t)
      later = case mode of
        Browse -> Nothing
        _ -> Just fetchChanges
  withMaybeAsync later $ \fetch -> do
    doneAt <- awaitDone s
    let !onDemand = do
          m <- sample
          t <- api.modulePage
          let status =
                onDemandStatus
                  api.progress.finished
                  OnDemandTimes {startUs = t.endUs - t.us, doneUs = doneAt.atUs}
          Just $!
            OnDemand
              { sample = m,
                us = t.us,
                status = status,
                doneBefore = api.progress.doneCount,
                total = api.progress.total
              }
    -- Pairing: diff mode only (D-358). The span has the exact time; the
    -- log line has whole ms.
    let pairingName = case mode of
          Browse -> []
          _ -> ["pairing"]
    spans <- traceSpans s (["startup", "files", "indexing"] <> pairingName)
    (startupSpan, filesSpan, indexingSpan, pairingSpan) <- case spans of
      [a, b, c] -> pure (a, b, c, Nothing)
      [a, b, c, d] -> pure (a, b, c, d)
      _ -> failWith "trace spans: wrong count"
    -- Idle memory: indexing is over, the server waits.
    threadDelay 1_000_000
    mem <- procMemory s
    load <- getLoadAvg
    -- Late: the pairing line can come after the done line.
    diffLog <- readDiffLog s
    changes <- traverse (changesOf api.changes) fetch

    -- Forced now: the closure below must not read a 'Timed'. See
    -- Note [Keep no bodies] in "Bench.Run".
    let !serveUs = shell.endUs
        !filesUs = api.files.endUs
        !uiUsable = maximum (map (.endUs) uiSet)
        !uiWire = sum (map (.response.wireBytes) uiSet)
        !searchPartial = answer.partial
        !urlUs = s.urlUs
    pure $ \ended rts ->
      StartupRun
        { urlUs = urlUs,
          serveUs = serveUs,
          filesUs = filesUs,
          uiUsableUs = uiUsable,
          parts = parts,
          uiWireBytes = uiWire,
          searchPartial = searchPartial,
          onDemand = onDemand,
          doneUs = doneAt.atUs,
          done = doneAt.line,
          startupSpanUs = startupSpan,
          filesSpanUs = filesSpan,
          indexingSpanUs = indexingSpan,
          pairingSpanUs = pairingSpan,
          idleRssBytes = mem.rssBytes,
          hwmBytes = mem.hwmBytes,
          loadAvg = load,
          stopUs = ended.stopUs,
          rts = rts,
          files = fileList,
          diffLog = diffLog,
          changes = changes
        }
  where
    -- The fetch, its spans, and what the UI's ask got. Only the kinds:
    -- the body is big.
    changesOf atUiT fetch = do
      (c, t) <- wait fetch
      checkChangesKind t
      atUi <- case atUiT of
        Nothing -> pure Nothing
        Just u -> case parseChangesKind u.response.body of
          Left e -> failWith ("changes: " <> e)
          Right (KindPending p) -> pure (Just p)
          Right KindReady -> pure Nothing
      sp <-
        traceSpans s changesSpanNames >>= \case
          [a, b, c', d, e, f, g] ->
            pure
              ChangesSpans
                { waited = a,
                  total = b,
                  lines = c',
                  match = d,
                  renames = e,
                  other = f,
                  encode = g
                }
          _ -> failWith "changes spans: wrong count"
      pure $!
        StartupChanges
          { atUi = atUi,
            lineUs = c.atUs,
            readyUs = t.endUs,
            requestUs = t.us,
            wireBytes = t.response.wireBytes,
            spans = sp
          }
    checkModulePage m t = do
      ok (Text.unpack m.ref) t
      case cborToJson (LBS.fromStrict t.response.body) of
        Left e ->
          failWith (Text.unpack m.ref <> ": " <> Text.unpack (renderCborJsonError e))
        Right _ -> pure ()

-- | The indexing look, then the API requests in parallel. @api\/prefs@
-- is there because the app waits for it before its first render. The
-- tree, search and files are the first side's (head in diff mode); the
-- module page is the sample's side.
apiRequests :: Mode -> Maybe Sample -> Session -> IO ApiAnswers
apiRequests mode sample s = do
  -- Both sides at once: one round trip, as in browse mode.
  progress <- sumProgress <$> mapConcurrently (indexingProgress s) (NE.toList sides)
  runConcurrently $
    ApiAnswers progress
      <$> Concurrently (getApi s Gzip "api/prefs")
      <*> Concurrently (getApi s Gzip (modulesPath first))
      <*> Concurrently (getApi s Gzip (searchPath first (NE.head queries)))
      <*> Concurrently (traverse (\m -> getApi s Gzip (modulePath m.side m.ref)) sample)
      <*> Concurrently (getApi s Gzip (filesPath first))
      <*> Concurrently (diffOnly (getApi s Gzip sessionPath))
      <*> Concurrently (diffOnly (getApi s Gzip diffFilesPath))
      <*> Concurrently (diffOnly changesAtUi)
  where
    sides = modeSides mode
    first = NE.head sides
    diffOnly act = case mode of
      Browse -> pure Nothing
      _ -> Just <$> act
    -- The server holds it once the changed modules are indexed, until
    -- the answer is there: bounded, so a stuck job breaks the run.
    changesAtUi =
      timeout 120_000_000 (getApi s Gzip changesPath)
        >>= maybe (failWith "changes: no answer within 120 s") pure

-- | The changes job's spans (D-386), in 'ChangesSpans' order.
changesSpanNames :: [Text]
changesSpanNames =
  [ "changes-wait",
    "changes",
    "changes-lines",
    "changes-match",
    "changes-renames",
    "changes-other",
    "changes-encode"
  ]

-- | 'fmap' that forces the result inside the 'Just'. A strict field
-- forces only the 'Just', so 'UiParts' needs this.
fmapStrict :: (a -> b) -> Maybe a -> Maybe b
fmapStrict f = maybe Nothing (\x -> Just $! f x)

-- | 'withAsync' if there is something to run.
withMaybeAsync :: Maybe (IO a) -> (Maybe (Async a) -> IO b) -> IO b
withMaybeAsync Nothing k = k Nothing
withMaybeAsync (Just act) k = withAsync act (k . Just)

-- | Fail the run unless it's a 200.
ok :: String -> Timed -> IO ()
ok what t =
  unless (t.response.status == 200) $
    failWith (what <> ": expected 200, got " <> show t.response.status)

decodeJson :: String -> Timed -> IO Aeson.Value
decodeJson what t =
  either (failWith . ((what <> ": ") <>)) pure (Aeson.eitherDecodeStrict t.response.body)

-- | @api\/indexing\/\<side\>@ (D-160).
data Progress = Progress
  { doneCount :: Int,
    total :: Int,
    -- | ready + failed = total.
    finished :: Bool
  }

indexingProgress :: Session -> Side -> IO Progress
indexingProgress s side = do
  t <- getApi s NoGzip (indexingPath side)
  ok "indexing" t
  v <- decodeJson "indexing" t
  either (failWith . ("indexing: " <>)) pure (Aeson.Types.parseEither parser v)
  where
    parser = Aeson.withObject "indexing" $ \o -> do
      total <- o .: "total"
      ready <- o .: "ready"
      failed <- o .: "failed"
      let n = ready + failed
      pure Progress {doneCount = n, total = total, finished = n == total}

-- | Both sides as one.
sumProgress :: [Progress] -> Progress
sumProgress ps =
  Progress {doneCount = n, total = t, finished = all (.finished) ps}
  where
    n = sum (map (.doneCount) ps)
    t = sum (map (.total) ps)

checkFilesBody :: ByteString -> IO FileList
checkFilesBody body = case Aeson.eitherDecodeStrict body of
  Left e -> failWith ("files: cannot decode JSON: " <> e)
  Right v -> case Aeson.Types.parseEither parser v of
    Left e -> failWith ("files: " <> e)
    Right r -> pure r
  where
    parser = Aeson.withObject "files" $ \o -> do
      entries <- o .: "entries" :: Aeson.Types.Parser [Aeson.Value]
      srcText <- o .: "source" :: Aeson.Types.Parser Text
      truncated <- o .: "truncated"
      src <- case srcText of
        "git" -> pure FromGit
        "disk" -> pure FromDisk
        other -> fail ("unknown source: " <> Text.unpack other)
      if null entries
        then fail "entries is empty"
        else
          if truncated
            then fail "truncated is true"
            else do
              -- Forced: a lazy count would keep the entries alive.
              let !n = length entries
              pure FileList {count = n, source = src}
