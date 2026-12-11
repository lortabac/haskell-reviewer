-- | GET api\/changes\/affected: the Changes view's Affected section
-- (G15, D-393). See Note [Affected route].
module HaskellReviewer.Server.Affected
  ( -- * Route
    affectedApp,

    -- * Production scan
    findAffected,

    -- * Warm-up
    warmUpAffectedRoute,
  )
where

import Control.Concurrent.STM (atomically, readTVar, readTVarIO, writeTVar)
import Control.Exception
  ( SomeAsyncException,
    SomeException,
    evaluate,
    fromException,
    throwIO,
    try,
  )
import Control.Monad (unless)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock (UTCTime)
import HaskellReviewer.Core.ModuleModel (ParsedModule (..))
import HaskellReviewer.Core.Modules (modulePath)
import HaskellReviewer.Core.NameTable (NameEntry (..), moduleNames)
import HaskellReviewer.Core.References (RefTarget (..), ScanAnswer (..), forceScanAnswer)
import HaskellReviewer.Core.Resolve
  ( ModuleState (..),
    ParsedInput (..),
    ResolveInput (..),
  )
import HaskellReviewer.Core.ResolveWarmUp
  ( resolveWarmUpIndex,
    resolveWarmUpInput,
    resolveWarmUpModules,
  )
import HaskellReviewer.Core.SemanticDiff.Affected
  ( AffectedList (..),
    AffectedPlan (..),
    Drops (..),
    EntryKey (..),
    ListInput (..),
    ScanSide (..),
    SidePlan (..),
    SideUsers (..),
    Use (..),
    Why (..),
    affectedLimit,
    affectedList,
    noTargets,
    noUsers,
    sideUsers,
    totalDrops,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Effects.Clock (Clock (..), Nanoseconds (..), elapsed)
import HaskellReviewer.Effects.Log (Logger, exceptionMessage, logInfo, logVerbose)
import HaskellReviewer.Effects.Trace (Tracer (..))
import HaskellReviewer.Effects.Trace qualified as Trace
import HaskellReviewer.Server.Api (FilesApi (..), cannotList, jsonWith, serverError)
import HaskellReviewer.Server.Diff (DiffRoutes (..))
import HaskellReviewer.Server.Security (methodNotAllowed, notFound)
import HaskellReviewer.Server.Wire.Affected
  ( encodeAffected,
    encodeAffectedPending,
    warmUpAffectedWire,
  )
import HaskellReviewer.Session.Changes
  ( ChangesNow (..),
    ChangesReady (..),
    Waiting (..),
    changesNowSTM,
  )
import HaskellReviewer.Session.Diff (DiffProblem (..), awaitDiff)
import HaskellReviewer.Session.Index (withRequest)
import HaskellReviewer.Session.Live (DiffLive (..))
import HaskellReviewer.Session.Resolve (scanIn, scanReferences, warmUpStates)
import HaskellReviewer.Session.Snapshot
  ( Snapshot (..),
    awaitSnapshot,
    firstGeneration,
  )
import Network.HTTP.Types (methodGet, status200)
import Network.Wai (Application, Request (..), Response)

{- Note [Affected route]

GET api/changes/affected: the users of the changed declarations, as
JSON (Note [Affected answer] in "HaskellReviewer.Server.Wire.Affected",
Note [Affected] in "HaskellReviewer.Core.SemanticDiff.Affected").

- Not GET: 405 (HEAD too). Then browse mode: a plain 404.
- Then the pairing's 500s, and the Changes slot, as api/changes: while
  changed modules are not indexed, 200 with "pending" and the counts
  (JSON here). No answer: 500 "cannot compute changes".
- Then the cache, if it has a complete answer. Else both sides of this
  generation, and in 'withRequest' on head's index (a worker parks):
  one scan per side with targets, with the slots as they are now (it
  never waits, as find references), then the users and the encode. A
  side with no targets isn't scanned: no users, never partial. The
  body is forced; it goes in the cache only if not partial (forced
  before the write).
- The scan throws: one log line and 500 "cannot find affected".

The client asks while the section is open, and again on the indexing
events of either side while the answer is partial. A complete answer
is cheap after the first: the cache. Verbose: one "affected:" line per
scan, and the spans affected, affected-head, affected-base. On a cache
miss also affected-encode and affected-request (snapshots to response,
before sending), so time spent outside the scan shows (D-400).

The plan was forced before the slot was filled (Q-RTS-BLACKHOLE). The
scan builds its own values on the request thread; the memo it shares
is forced, as for find references.
-}

-- | See Note [Affected route]. 'Nothing': browse mode.
affectedApp :: FilesApi -> Maybe DiffRoutes -> Application
affectedApp api routes req respond
  | req.requestMethod /= methodGet = respond (methodNotAllowed "GET")
  | Nothing <- routes = respond notFound
  | Just r <- routes = do
      live <- r.current
      awaitDiff live.pairing >>= \case
        Left DiffNotListed -> respond cannotList
        Left (DiffNotPaired _) -> respond (serverError "cannot pair files")
        Right _ ->
          atomically (changesNowSTM live.changes) >>= \case
            ChangesDone (Left _) -> respond cannotCompute
            ChangesPending w -> respond =<< pending live w
            ChangesDone (Right ready) ->
              readTVarIO ready.affectedCache >>= \case
                Just body -> respond (json body)
                Nothing -> do
                  res <- timed r "affected-request" $ do
                    h <- awaitSnapshot live.sides.head
                    b <- awaitSnapshot live.sides.base
                    case (h, b) of
                      (Right hs, Right bs) ->
                        answer api r ready Pair {head = hs, base = bs}
                      _ -> pure cannotList
                  respond res

-- | The production scan: each side with targets, the users, the list.
-- Logs one verbose line and records the spans. See Note [Affected
-- route].
findAffected ::
  Logger -> Clock -> Tracer -> Pair Snapshot -> AffectedPlan -> IO AffectedList
findAffected logger clock tracer snaps plan = do
  w0 <- clock.now
  t0 <- clock.monotonic
  hs <- scanSide ScanHead snaps.head plan.sides.head
  bs <- scanSide ScanBase snaps.base plan.sides.base
  let paths = (\s -> modulePath s.modules) <$> snaps
      found = Pair {head = sideFound hs, base = sideFound bs}
      partial = any sidePartial [hs, bs]
      list =
        affectedList
          ListInput
            { limit = affectedLimit,
              paths = paths,
              partial = partial,
              found = found
            }
  _ <- evaluate (list.total + length list.users)
  t1 <- clock.monotonic
  let total = elapsed t0 t1
  tracer.record Trace.Span {name = "affected", start = w0, duration = total}
  mapM_ (spanOf "affected-head") (scanned hs)
  mapM_ (spanOf "affected-base") (scanned bs)
  logVerbose logger $
    "affected: "
      <> showText list.total
      <> " users ("
      <> showText (length list.users)
      <> " shown) in "
      <> ms total
      <> " ms; head "
      <> sideLine hs
      <> "; base "
      <> sideLine bs
      <> "; partial "
      <> (if partial then "yes" else "no")
  pure list
  where
    scanSide side snap p
      | noTargets p = pure NotScanned
      | otherwise = do
          w <- clock.now
          t0 <- clock.monotonic
          a <- scanReferences snap.resolver (Map.keysSet p.targets)
          let users = sideUsers plan side a
          _ <- evaluate (Map.size users.users + totalDrops users.drops)
          t1 <- clock.monotonic
          pure . ScannedSide $
            Scanned
              { targets = Map.size p.targets,
                answer = a,
                users = users,
                start = w,
                duration = elapsed t0 t1
              }
    spanOf n s =
      tracer.record Trace.Span {name = n, start = s.start, duration = s.duration}
    sideLine = \case
      NotScanned -> "no targets"
      ScannedSide s ->
        showText s.targets
          <> " targets, "
          <> showText s.answer.resolved
          <> " candidates, "
          <> showText (Map.size s.users.users)
          <> " users, "
          <> dropsLine s.users.drops
          <> ", "
          <> ms s.duration
          <> " ms"
    dropsLine d =
      "dropped "
        <> showText d.importExport
        <> " import/export, "
        <> showText d.noUnit
        <> " no unit, "
        <> showText d.self
        <> " self, "
        <> showText d.touched
        <> " touched, "
        <> showText d.unsure
        <> " unsure, "
        <> showText d.headTouched
        <> " touched on head"
    ms (Nanoseconds n) = showText (n `div` 1_000_000)

-- | The bodies, the errors and a scan of the warm-up project, on one
-- thread, before request threads do (Q-RTS-BLACKHOLE). Some warm-up
-- slots are not done, so the partial path runs too.
warmUpAffectedRoute :: IO ()
warmUpAffectedRoute = do
  warmUpAffectedWire
  _ <- evaluate cannotCompute
  _ <- evaluate cannotFind
  let w = Waiting {ready = 0, total = 1}
  _ <- evaluate (LBS.length (encodeAffectedPending firstGeneration w))
  let plan = warmUpPlan
      scan side p = do
        let targets = Map.keysSet p.targets
            a = scanIn resolveWarmUpInput.graph warmUpStates Map.empty targets
        _ <- evaluate (forceScanAnswer a)
        let users = sideUsers plan side a
        _ <- evaluate (Map.size users.users + totalDrops users.drops)
        pure (a, users)
  (ha, hu) <- scan ScanHead plan.sides.head
  (ba, bu) <- scan ScanBase plan.sides.base
  let paths = modulePath resolveWarmUpIndex
      idx = Pair {head = resolveWarmUpIndex, base = resolveWarmUpIndex}
      both = Pair {head = paths, base = paths}
      all' = Pair {head = hu, base = bu}
      list n p found =
        affectedList ListInput {limit = n, paths = both, partial = p, found = found}
      lists =
        [ list affectedLimit p found
        | p <- [ha.partial, ba.partial, False],
          found <- [all', Pair {head = noUsers, base = bu}]
        ]
          <> [list 1 True all']
  mapM_ (evaluate . LBS.length . encodeAffected firstGeneration idx) lists

-- * Internal

-- | One side's scan, or why there is none.
data SideScan
  = -- | No targets.
    NotScanned
  | ScannedSide Scanned

-- | A side scanned.
data Scanned = Scanned
  { targets :: Int,
    answer :: ScanAnswer,
    users :: SideUsers,
    start :: UTCTime,
    duration :: Nanoseconds
  }

sideFound :: SideScan -> SideUsers
sideFound = \case
  NotScanned -> noUsers
  ScannedSide s -> s.users

sidePartial :: SideScan -> Bool
sidePartial = \case
  NotScanned -> False
  ScannedSide s -> s.answer.partial

scanned :: SideScan -> Maybe Scanned
scanned = \case
  NotScanned -> Nothing
  ScannedSide s -> Just s

-- | Scan, encode, cache. See Note [Affected route].
answer :: FilesApi -> DiffRoutes -> ChangesReady -> Pair Snapshot -> IO Response
answer api r ready snaps = withRequest snaps.head.index $ do
  result <- try @SomeException $ do
    list <- r.affected snaps ready.affected
    body <- timed r "affected-encode" $ do
      let body = encodeAffected snaps.head.generation ((.modules) <$> snaps) list
      body <$ evaluate (LBS.length body)
    pure (list.partial, body)
  case result of
    Right (partial, body) -> do
      unless partial . atomically $
        readTVar ready.affectedCache >>= \case
          Nothing -> writeTVar ready.affectedCache (Just body)
          Just _ -> pure ()
      pure (json body)
    Left e
      | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
      | otherwise -> do
          logInfo api.logger $
            "haskell-reviewer: cannot find affected: " <> exceptionMessage e
          pure cannotFind

-- | Run it and record a span by this name.
timed :: DiffRoutes -> Text -> IO a -> IO a
timed r name act = do
  w <- r.clock.now
  t0 <- r.clock.monotonic
  a <- act
  t1 <- r.clock.monotonic
  r.tracer.record Trace.Span {name = name, start = w, duration = elapsed t0 t1}
  pure a

-- | The pending body, with head's generation.
pending :: DiffLive -> Waiting -> IO Response
pending live w =
  awaitSnapshot live.sides.head >>= \case
    Right snap -> pure (json (encodeAffectedPending snap.generation w))
    Left _ -> pure cannotList

json :: LBS.ByteString -> Response
json = jsonWith status200

-- | No Changes answer. The reason is on stderr, if any.
cannotCompute :: Response
cannotCompute = serverError "cannot compute changes"

-- | The scan crashed. The reason is on stderr.
cannotFind :: Response
cannotFind = serverError "cannot find affected"

-- | A plan over the warm-up project: every name a target on both
-- sides, each why, some touched, one module unsure.
warmUpPlan :: AffectedPlan
warmUpPlan =
  AffectedPlan
    { sides =
        Pair
          { head = side [WhySignature],
            base = side [WhyRemoved, WhyMoved, WhyRenamed]
          }
    }
  where
    names = [(i, e.decl) | i <- resolveWarmUpModules, e <- namesOf i]
    side whys =
      SidePlan
        { targets =
            Map.fromList
              [ (RefTarget {module_ = i, decl = d}, Use {why = w, entry = key i d})
              | ((i, d), w) <- zip names (cycle whys)
              ],
          touched =
            Set.fromList [RefTarget {module_ = i, decl = d} | (i, d) <- take 3 names],
          unsure = Set.fromList (take 1 (drop 1 resolveWarmUpModules))
        }
    key i d = EntryKey {side = ScanHead, module_ = i, decl = d}
    namesOf i = case resolveWarmUpInput.state i of
      ModuleParsed p -> moduleNames p.parsed.declarations
      _ -> []

showText :: (Show a) => a -> Text
showText = Text.pack . show
