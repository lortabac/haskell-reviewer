-- | A changes run (D-395): after indexing and the Changes answer,
-- @api\/changes@ a few times, then rounds of @api\/changes\/decl@ over
-- the picked entries, then Affected: the first ask cold (a scan), then
-- cached ones. With @+RTS -S@, for the GC per phase. Apart from the
-- steady runs, so those stay as in M3 (D-362). The times of the
-- changes and decl asks are targets (D-410); the rest is report only.
-- Results are forced as they are made: see Note [Keep no bodies] in
-- "Bench.Run".
module Bench.ChangesRun
  ( -- * Types
    ChangesPlan (..),
    DeclTime (..),
    AffectedCold (..),
    ChangesRun (..),

    -- * Running
    runChanges,
    timeDecl,

    -- * The Changes answer
    getChangesReady,
    checkChangesKind,
  )
where

import Bench.Changes
  ( AffectedAnswer (..),
    AffectedReady,
    ChangesAnswer (..),
    ChangesKind (..),
    ChangesReady,
    DeclCandidate (..),
    parseAffectedAnswer,
    parseChangesAnswer,
    parseChangesKind,
  )
import Bench.DiffAnswer (DiffKind, parseDiffAnswer)
import Bench.GcLog (GcLog, GcLogError, PhaseMark (..))
import Bench.Http (Gzip (..), HttpResponse (..))
import Bench.IndexLog (IndexDone)
import Bench.Machine (LoadAvg, getLoadAvg)
import Bench.Mode (Side (..))
import Bench.RtsStats (RtsStats)
import Bench.Run
  ( ChangesAt (..),
    DoneAt (..),
    Ended (..),
    ProcMemory (..),
    RunError,
    Session,
    SessionConfig,
    Timed (..),
    awaitChanges,
    awaitDone,
    elapsedUs,
    failWith,
    forceList,
    getApi,
    procMemory,
    requireRts,
    traceSpans,
    traceSpansNow,
    withSession,
  )
import Bench.Url (affectedPath, changesDeclPath, changesPath)
import Control.Concurrent (threadDelay)
import Control.Monad (replicateM, unless)
import Data.Text qualified as Text

-- * Types

-- | What a changes run does.
data ChangesPlan = ChangesPlan
  { -- | @api\/changes@ asks.
    changesRounds :: Int,
    -- | The list session's pick.
    decls :: [DeclCandidate],
    declRounds :: Int,
    -- | Affected asks after the cold one.
    affectedRounds :: Int
  }

-- | One @api\/changes\/decl@ request.
data DeclTime = DeclTime
  { candidate :: DeclCandidate,
    -- | From request to the last byte.
    us :: !Integer,
    wireBytes :: !Int,
    -- | Too-slow (D-331) is the one to look at.
    kind :: !DiffKind
  }

-- | The first Affected ask: it scans, then fills the cache.
data AffectedCold = AffectedCold
  { -- | From request to the last byte.
    us :: !Integer,
    wireBytes :: !Int,
    answer :: !AffectedReady,
    -- | The D-393 spans: the scan, and each side's (none for a side
    -- with no targets).
    spanUs :: !(Maybe Integer),
    headSpanUs :: !(Maybe Integer),
    baseSpanUs :: !(Maybe Integer),
    -- | The D-400 spans: the whole request in the product (scan,
    -- encode, cache write; not the send), and the encode.
    requestSpanUs :: !(Maybe Integer),
    encodeSpanUs :: !(Maybe Integer)
  }

-- | Everything one changes run measures.
data ChangesRun = ChangesRun
  { doneUs :: Integer,
    done :: IndexDone,
    -- | When the @changes:@ line came, since start.
    changesLineUs :: Integer,
    -- | @api\/changes@ request times.
    changesTimes :: [Integer],
    -- | Of the last one.
    changesWireBytes :: Int,
    declTimes :: [DeclTime],
    affectedCold :: AffectedCold,
    -- | Affected request times after the cold one.
    affectedCached :: [Integer],
    -- | When each phase started, the first at the done line.
    phases :: [PhaseMark],
    -- | See 'Ended'.
    gc :: Maybe (Either GcLogError GcLog),
    rts :: RtsStats,
    -- | Linux only. RSS 1 s after the last request, and the peak RSS.
    idleRssBytes :: Maybe Integer,
    hwmBytes :: Maybe Integer,
    loadAvg :: Maybe LoadAvg
  }

-- * Running

-- | One run. The config should ask for 'GcStats'.
runChanges :: SessionConfig -> ChangesPlan -> IO (Either RunError ChangesRun)
runChanges cfg plan = (>>= finish) <$> withSession cfg (steps plan)
  where
    finish (build, ended) = build ended <$> requireRts ended

-- | One entry's diff, asked as the client asks (head side). Fails the
-- run unless it's a 200 with a diff.
timeDecl :: Session -> DeclCandidate -> IO DeclTime
timeDecl s c = do
  t <- getApi s Gzip (changesDeclPath Head c.moduleRef c.declId c.line)
  let what = "changes/decl " <> Text.unpack c.moduleRef <> " " <> Text.unpack c.declId
  unless (t.response.status == 200) $
    failWith (what <> ": expected 200, got " <> show t.response.status)
  case parseDiffAnswer t.response.body of
    Left e -> failWith (what <> ": " <> show e)
    Right k ->
      pure $!
        DeclTime {candidate = c, us = t.us, wireBytes = t.response.wireBytes, kind = k}

-- * The Changes answer

-- | @api\/changes@ after the @changes:@ line: fails the run unless it's
-- a 200 with the whole list.
getChangesReady :: Session -> IO (Timed, ChangesReady)
getChangesReady s = do
  t <- getApi s Gzip changesPath
  ok200 t
  case parseChangesAnswer t.response.body of
    Left e -> failWith ("changes: " <> e)
    Right (ChangesPending _) -> failWith pendingAfterLine
    Right (ChangesReadyAnswer a) -> pure (t, a)

-- | The same check on an answer we have, reading only its kind:
-- cheaper.
checkChangesKind :: Timed -> IO ()
checkChangesKind t = do
  ok200 t
  case parseChangesKind t.response.body of
    Left e -> failWith ("changes: " <> e)
    Right (KindPending _) -> failWith pendingAfterLine
    Right KindReady -> pure ()

-- * Internal

steps :: ChangesPlan -> Session -> IO (Ended -> RtsStats -> ChangesRun)
steps plan s = do
  doneAt <- awaitDone s
  let mark name = (\t -> PhaseMark {name = name, startUs = t}) <$> elapsedUs s
      -- From the done line: the wait for the answer is a phase too.
      m0 = PhaseMark {name = "wait", startUs = doneAt.atUs}
  line <- awaitChanges s

  m1 <- mark "changes"
  changes <- replicateM plan.changesRounds (getApi s Gzip changesPath)
  -- Checked after the timing: the body is big.
  mapM_ checkChangesKind changes

  m2 <- mark "decl"
  decls <- concat <$> replicateM plan.declRounds (mapM (timeDecl s) plan.decls)

  m3 <- mark "affected"
  (coldT, coldA) <- getAffected s
  -- The scan, request and encode spans are written around the send, so
  -- wait for them (an old exe has no request and encode spans: 5 s, then
  -- null). The side spans may never come (a side with no targets).
  _ <- traceSpans s ["affected", "affected-request", "affected-encode"]
  cached <- replicateM plan.affectedRounds (fst <$> getAffected s)
  spans <-
    traceSpansNow
      s
      [ "affected",
        "affected-head",
        "affected-base",
        "affected-request",
        "affected-encode"
      ]
  (total, headSpan, baseSpan, requestSpan, encodeSpan) <- case spans of
    [a, b, c, d, e] -> pure (a, b, c, d, e)
    _ -> failWith "affected spans: wrong count"

  -- Forced now: the closure below must not keep the bodies.
  changesUs <- forceList (map (.us) changes)
  cachedUs <- forceList (map (.us) cached)
  let !lastWire = case reverse changes of
        t : _ -> t.response.wireBytes
        [] -> 0
      !cold =
        AffectedCold
          { us = coldT.us,
            wireBytes = coldT.response.wireBytes,
            answer = coldA,
            spanUs = total,
            headSpanUs = headSpan,
            baseSpanUs = baseSpan,
            requestSpanUs = requestSpan,
            encodeSpanUs = encodeSpan
          }

  m4 <- mark "end_idle"
  threadDelay 1_000_000
  mem <- procMemory s
  m5 <- mark "stop"
  load <- getLoadAvg
  pure $ \ended rts ->
    ChangesRun
      { doneUs = doneAt.atUs,
        done = doneAt.line,
        changesLineUs = line.atUs,
        changesTimes = changesUs,
        changesWireBytes = lastWire,
        declTimes = decls,
        affectedCold = cold,
        affectedCached = cachedUs,
        phases = [m0, m1, m2, m3, m4, m5],
        gc = ended.gc,
        rts = rts,
        idleRssBytes = mem.rssBytes,
        hwmBytes = mem.hwmBytes,
        loadAvg = load
      }

-- | @api\/changes\/affected@, timed and read. Fails the run unless it's
-- a 200 with a ready answer: the changes answer is there by now.
getAffected :: Session -> IO (Timed, AffectedReady)
getAffected s = do
  t <- getApi s Gzip affectedPath
  unless (t.response.status == 200) $
    failWith ("affected: expected 200, got " <> show t.response.status)
  case parseAffectedAnswer t.response.body of
    Left e -> failWith ("affected: " <> e)
    Right (AffectedPending _) -> failWith "affected: pending after the 'changes:' line"
    Right (AffectedReadyAnswer a) -> pure (t, a)

ok200 :: Timed -> IO ()
ok200 t =
  unless (t.response.status == 200) $
    failWith ("changes: expected 200, got " <> show t.response.status)

pendingAfterLine :: String
pendingAfterLine = "changes: pending after the 'changes:' line"
