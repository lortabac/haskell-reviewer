-- | Indexing with fake reads and parses: priority, waiting requests,
-- failures, progress. See Note [Indexing] in
-- "HaskellReviewer.Session.Index".
--
-- No sleeps for ordering: tests wait on the state they need, with a
-- timeout only as a safety net.
module HaskellReviewer.Session.IndexTest (tests, parsingTests) where

import Control.Concurrent (myThreadId, threadDelay)
import Control.Concurrent.Async (AsyncCancelled (..), cancel, poll, waitCatch, withAsync)
import Control.Concurrent.MVar
  ( MVar,
    newEmptyMVar,
    putMVar,
    readMVar,
    takeMVar,
    tryPutMVar,
  )
import Control.Concurrent.STM
  ( TVar,
    atomically,
    check,
    modifyTVar',
    newTVarIO,
    readTVar,
    readTVarIO,
    retry,
  )
import Control.Exception
  ( AsyncException (..),
    ErrorCall (..),
    IOException,
    evaluate,
    fromException,
    throwIO,
    try,
  )
import Control.Monad (forM_, join, void, when)
import Data.List (nub, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import HaskellReviewer.Core.Cpp (CppEnv (..))
import HaskellReviewer.Core.Cpp.Facts
  ( DefinedBy (..),
    Fact (..),
    FactsUsed (..),
    factMacros,
    isFactName,
  )
import HaskellReviewer.Core.FileContent (FileContent (..), FileSize (..))
import HaskellReviewer.Core.FileList (EntryKind (..), ListSource (..), mkFileList)
import HaskellReviewer.Core.Git (ObjectId (..))
import HaskellReviewer.Core.ModuleModel
  ( ModuleParse (..),
    TextOnlyModule,
    TextOnlyReason (..),
  )
import HaskellReviewer.Core.ModuleModel qualified as Model (textOnlyModule)
import HaskellReviewer.Core.Modules (ModuleId (..), buildModuleIndex)
import HaskellReviewer.Core.NameTable (NameEntry (..))
import HaskellReviewer.Core.Parser
  ( Parse (..),
    ParseSettings (..),
    parseWithFacts,
  )
import HaskellReviewer.Core.Project
  ( Component (..),
    DetectedGhc (..),
    GhcSource (..),
    Package (..),
    PackageName (..),
    Project (..),
    ProjectSource (..),
    parserGhcVersion,
  )
import HaskellReviewer.Core.References (occKeys)
import HaskellReviewer.Core.RelPath (RelPath, relPathFromSegments, relPathText)
import HaskellReviewer.Effects.FileSystem (ReadError (..))
import HaskellReviewer.Effects.Log (LogLevel (..), Logger (..), newLogger)
import HaskellReviewer.Effects.Parser (parseGuardedWithFacts)
import HaskellReviewer.Session.Index
  ( Index,
    IndexDeps (..),
    IndexFailure (..),
    IndexJob (..),
    Indexed (..),
    ParsedSource (..),
    Pool,
    Progress (..),
    ShareCounts (..),
    SlotState (..),
    SlotView (..),
    awaitModule,
    bigFileSize,
    cacheKeys,
    carrySeen,
    newIndex,
    newParsedSource,
    newPool,
    ownedCount,
    prioritise,
    pruneCache,
    readNames,
    readProgress,
    readStates,
    requestCount,
    requestModule,
    runWorkers,
    shareCounts,
    slotState,
    slotView,
    withRequest,
  )
import Hedgehog (Property, assert, cover, evalIO, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import IndexSupport
  ( isParsing,
    isReady,
    libFile,
    libProject,
    modId,
    waitDone,
    waitState,
    within,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "Index"
    [ gateTests,
      poolTests,
      shareTests,
      factTests,
      testCase "a request jumps the queue" $ do
        fake <- newFake ["A"]
        index <- indexOf ["A", "B", "C", "D"]
        withAsync (runWorkers 1 [IndexJob fake.deps index]) $ \_ -> do
          waitState index (m "A") isParsing
          atomically (requestModule index (m "D"))
          release fake "A"
          waitDone index
        readTVarIO fake.parsed >>= (@?= ["A", "D", "B", "C"]),
      testCase "a request waits for the module, then gets it" $ do
        fake <- newFake ["A"]
        index <- indexOf ["A", "B"]
        withAsync (runWorkers 1 [IndexJob fake.deps index]) $ \_ ->
          withAsync (awaitModule index (m "A")) $ \request -> do
            waitState index (m "A") isParsing
            -- Can't be done: A's parse is still held.
            poll request >>= assertBool "answered before the parse" . isNothing
            release fake "A"
            r <- within (waitCatch request)
            either (assertFailure . show) (@?= Just (Right textOnlyResult)) r,
      testCase "a done module: answered at once; no slot: Nothing" $ do
        fake <- newFake []
        index <- indexOf ["A"]
        within (runWorkers 2 [IndexJob fake.deps index])
        r <- within (awaitModule index (m "A"))
        r @?= Just (Right (IndexedTextOnly textOnlyModule))
        none <- within (awaitModule index (m "Z"))
        none @?= Nothing,
      testCase "two requests for one module: one parse" $ do
        fake <- newFake ["A"]
        index <- indexOf ["A", "B", "C"]
        withAsync (runWorkers 2 [IndexJob fake.deps index]) $ \_ ->
          withAsync (awaitModule index (m "C")) $ \r1 ->
            withAsync (awaitModule index (m "C")) $ \r2 -> do
              release fake "A"
              mapM_ (within . waitCatch) [r1, r2]
              waitDone index
        parsed <- readTVarIO fake.parsed
        length (filter (== "C") parsed) @?= 1
        length parsed @?= 3,
      testCase "failures: gone, unreadable, crashed; the others finish" $ do
        fake <- newFake []
        let deps =
              fake.deps
                { readModule = \p -> case relPathText p of
                    "B.hs" -> pure (Left ReadGone)
                    "C.hs" -> pure (Left (ReadFailed "Permission denied"))
                    _ -> fake.deps.readModule p,
                  parse = \s t ->
                    if t == "D"
                      then ioError (userError "boom")
                      else fake.deps.parse s t
                }
        index <- indexOf ["A", "B", "C", "D", "E"]
        within (runWorkers 2 [IndexJob deps index])
        states <- atomically (readStates index)
        Map.toList states
          @?= [ (m "A", Ready (IndexedTextOnly textOnlyModule)),
                (m "B", Failed SourceGone),
                (m "C", Failed (SourceUnreadable "Permission denied")),
                (m "D", Failed (IndexCrashed "user error (boom)")),
                (m "E", Ready (IndexedTextOnly textOnlyModule))
              ]
        atomically (readProgress index)
          >>= (@?= Progress {total = 5, ready = 2, failed = 3})
        logged <- readTVarIO fake.logged
        assertBool (show logged) $
          "haskell-reviewer: cannot read C.hs: Permission denied" `elem` logged
        assertBool (show logged) $
          "haskell-reviewer: cannot index D.hs: user error (boom)" `elem` logged,
      testCase "a blob not in the local repo: SourceNotLocal, logged (D-343)" $ do
        fake <- newFake []
        let deps =
              fake.deps
                { readModule = \p -> case relPathText p of
                    "B.hs" -> pure (Left (ReadMissing (ObjectId "ee")))
                    _ -> fake.deps.readModule p
                }
        index <- indexOf ["A", "B"]
        within (runWorkers 1 [IndexJob deps index])
        states <- atomically (readStates index)
        Map.lookup (m "B") states @?= Just (Failed SourceNotLocal)
        logged <- readTVarIO fake.logged
        assertBool (show logged) $
          "haskell-reviewer: cannot read B.hs: object ee is not in the local repo"
            `elem` logged,
      testCase "not text, too large, no longer a file" $ do
        fake <- newFake []
        let deps =
              fake.deps
                { readModule = \p -> case relPathText p of
                    "A.hs" -> pure (Right (Binary (FileSize 10)))
                    "B.hs" -> pure (Right NestedRepo)
                    _ -> fake.deps.readModule p
                }
        index <- indexOf ["A", "B", "C"]
        within (runWorkers 1 [IndexJob deps index])
        states <- atomically (readStates index)
        Map.elems states
          @?= [ Ready (IndexedNotText (FileSize 10)),
                Failed SourceGone,
                Ready (IndexedTextOnly textOnlyModule)
              ],
      testCase "progress counts at each step" $ do
        fake <- newFake ["A", "B", "C"]
        let deps =
              fake.deps
                { readModule = \p ->
                    if relPathText p == "D.hs"
                      then pure (Left ReadGone)
                      else fake.deps.readModule p
                }
        index <- indexOf ["A", "B", "C", "D"]
        let progress = atomically (readProgress index)
        withAsync (runWorkers 1 [IndexJob deps index]) $ \workers -> do
          waitState index (m "A") isParsing
          progress >>= (@?= Progress {total = 4, ready = 0, failed = 0})
          release fake "A"
          waitState index (m "B") isParsing
          progress >>= (@?= Progress {total = 4, ready = 1, failed = 0})
          release fake "B"
          waitState index (m "C") isParsing
          progress >>= (@?= Progress {total = 4, ready = 2, failed = 0})
          release fake "C"
          -- The workers exit once every module is done.
          r <- within (waitCatch workers)
          either (assertFailure . show) pure r
        progress >>= (@?= Progress {total = 4, ready = 3, failed = 1})
        logged <- readTVarIO fake.logged
        -- 4 modules: a line at each one.
        filter ("indexing: " `Text.isPrefixOf`) logged
          @?= ["indexing: 1/4", "indexing: 2/4", "indexing: 3/4", "indexing: 4/4"],
      testCase "no modules: workers exit at once" $ do
        fake <- newFake []
        index <- indexOf []
        within (runWorkers 4 [IndexJob fake.deps index])
        atomically (readProgress index)
          >>= (@?= Progress {total = 0, ready = 0, failed = 0}),
      testCase "a cancel goes through; nothing is left Pending or Parsing" $ do
        fake <- newFake ["A"]
        index <- indexOf ["A", "B"]
        withAsync (runWorkers 1 [IndexJob fake.deps index]) $ \workers -> do
          waitState index (m "A") isParsing
          cancel workers
          r <- within (waitCatch workers)
          case r of
            Left e | Just AsyncCancelled <- fromException e -> pure ()
            other -> assertFailure ("not cancelled: " <> show other)
        states <- atomically (readStates index)
        Map.elems states @?= replicate 2 (Failed (IndexCrashed "indexing was stopped"))
        atomically (readProgress index)
          >>= (@?= Progress {total = 2, ready = 0, failed = 2}),
      testCase "workers die: waiting requests get Failed, nothing left Pending" $ do
        fake <- newFake ["A"]
        -- A heap overflow is async: it ends the workers, not the module.
        let deps =
              fake.deps
                { parse = \st t ->
                    if t == "C" then throwIO HeapOverflow else fake.deps.parse st t
                }
        index <- indexOf ["A", "B", "C", "D"]
        withAsync (runWorkers 1 [IndexJob deps index]) $ \workers -> do
          waitState index (m "A") isParsing
          -- C first, then B: B is never parsed.
          atomically (requestModule index (m "C") >> requestModule index (m "B"))
          withAsync (awaitModule index (m "B")) $ \waiting -> do
            release fake "A"
            r <- within (waitCatch workers)
            case r of
              Left e | Just HeapOverflow <- fromException e -> pure ()
              other -> assertFailure ("workers didn't die: " <> show other)
            w <- within (waitCatch waiting)
            either (assertFailure . show) (@?= Just (Left crashed)) w
        states <- atomically (readStates index)
        Map.elems states
          @?= Ready (IndexedTextOnly textOnlyModule) : replicate 3 (Failed crashed)
        atomically (readProgress index)
          >>= (@?= Progress {total = 4, ready = 1, failed = 3}),
      testCase "a log line that can't be written doesn't stop indexing" $ do
        fake <- newFake []
        let deps =
              fake.deps
                { readModule = \p ->
                    if relPathText p == "B.hs"
                      then pure (Left (ReadFailed "Permission denied"))
                      else fake.deps.readModule p,
                  logger = Logger {emit = \_ _ -> ioError (userError "stderr gone")}
                }
        index <- indexOf ["A", "B", "C"]
        within (runWorkers 1 [IndexJob deps index])
        states <- atomically (readStates index)
        Map.elems states
          @?= [ Ready (IndexedTextOnly textOnlyModule),
                Failed (SourceUnreadable "Permission denied"),
                Ready (IndexedTextOnly textOnlyModule)
              ],
      testCase "big files: one at a time, never in the way of small ones" $ do
        let FileSize limit = bigFileSize
            big n = n <> Text.replicate limit "x"
        fake <- newFake [big "C", big "D", "E"]
        let deps =
              fake.deps
                { readModule = \p -> case relPathText p of
                    "C.hs" -> pure (Right (TextContent (big "C")))
                    "D.hs" -> pure (Right (TextContent (big "D")))
                    _ -> fake.deps.readModule p
                }
            bigRunning = atomically (readTVar fake.bigRunning >>= check . (>= 1))
        index <- indexOf ["C", "D", "E", "F"]
        withAsync (runWorkers 2 [IndexJob deps index]) $ \_ -> do
          -- One big file parses; the other worker skips the other big
          -- one and takes the small ones.
          within bigRunning
          waitState index (m "E") isParsing
          withAsync (awaitModule index (m "D")) $ \requested -> do
            release fake "E"
            waitState index (m "F") isReady
            readTVarIO fake.bigRunning >>= (@?= 1)
            release fake (big "C")
            release fake (big "D")
            r <- within (waitCatch requested)
            either (assertFailure . show) (@?= Just (Right textOnlyResult)) r
          waitDone index
        readTVarIO fake.bigMost >>= (@?= 1)
        sort <$> readTVarIO fake.parsed >>= (@?= [big "C", big "D", "E", "F"]),
      testCase "a request during the first read of a big file keeps its priority" $ do
        -- A and B are big and wait in their parse; whichever gets the
        -- lock runs, the other goes back to the queue, before C. C's
        -- first read waits on a gate; C is requested meanwhile.
        let FileSize limit = bigFileSize
            big n = n <> Text.replicate limit "x"
        fake <- newFake [big "A", big "B"]
        cEntered <- newEmptyMVar
        cGate <- newEmptyMVar
        let deps =
              fake.deps
                { readModule = \p -> case relPathText p of
                    "C.hs" -> do
                      _ <- tryPutMVar cEntered ()
                      readMVar cGate
                      pure (Right (TextContent (big "C")))
                    other -> pure (Right (TextContent (big (Text.dropEnd 3 other))))
                }
        index <- indexOf ["A", "B", "C"]
        withAsync (runWorkers 2 [IndexJob deps index]) $ \_ -> do
          within (takeMVar cEntered)
          within (atomically (readTVar fake.bigRunning >>= check . (>= 1)))
          -- The one whose parse started holds the lock.
          started <- readTVarIO fake.parsed
          let (running, waiting)
                | big "A" `elem` started = ("A", "B")
                | otherwise = ("B", "A")
          waitState index (m waiting) (== Pending)
          atomically (requestModule index (m "C"))
          putMVar cGate ()
          waitState index (m "C") (== Pending)
          -- The lock frees: C goes first. Without its priority the
          -- other big one would, and wait in its parse for ever.
          release fake (big running)
          waitState index (m "C") isReady
          release fake (big waiting)
          waitDone index
    ]
  where
    crashed = IndexCrashed "heap overflow"

-- | Workers make room for requests. See Note [Indexing].
gateTests :: TestTree
gateTests =
  testGroup
    "gate"
    [ testCase "a request computing parks one of two workers" $ do
        fake <- newFake ["A", "B", "C"]
        index <- indexOf ["A", "B", "C", "D"]
        withHeldRequest index $ \done ->
          withAsync (runWorkers 2 [IndexJob fake.deps index]) $ \_ -> do
            waitState index (m "A") isParsing
            release fake "A"
            waitState index (m "B") isParsing
            -- One at a time while the request runs.
            readTVarIO fake.most >>= (@?= 1)
            -- It ends: the parked worker takes C next to B.
            done
            -- B and C held: both in their parse.
            within (atomically (readTVar fake.running >>= check . (== 2)))
            release fake "B"
            release fake "C"
            waitDone index,
      testCase "one worker never parks" $ do
        fake <- newFake []
        index <- indexOf ["A", "B"]
        withHeldRequest index $ \_ -> within (runWorkers 1 [IndexJob fake.deps index])
        readTVarIO fake.parsed >>= (@?= ["A", "B"]),
      testCase "a throw or a cancel gives the gate back" $ do
        fake <- newFake ["B", "C"]
        index <- indexOf ["B", "C"]
        r <- try @IOException (withRequest index (ioError (userError "boom") :: IO ()))
        r @?= Left (userError "boom")
        atomically (requestCount index) >>= (@?= 0)
        entered <- newEmptyMVar
        never <- newEmptyMVar
        withAsync (withRequest index (putMVar entered () >> takeMVar never)) $ \req -> do
          within (takeMVar entered)
          atomically (requestCount index) >>= (@?= 1)
          cancel req
          void (within (waitCatch req))
        atomically (requestCount index) >>= (@?= 0)
        -- So both workers run.
        withAsync (runWorkers 2 [IndexJob fake.deps index]) $ \_ -> do
          waitState index (m "B") isParsing
          waitState index (m "C") isParsing
          release fake "B"
          release fake "C"
          waitDone index,
      testCase "a big file put back gives its place back" $ do
        -- A and B are big and wait in their parse: one runs, the other
        -- is put back. The worker that put it back takes C.
        let FileSize limit = bigFileSize
            big n = n <> Text.replicate limit "x"
        fake <- newFake [big "A", big "B", "C"]
        let deps =
              fake.deps
                { readModule = \p -> case relPathText p of
                    "C.hs" -> pure (Right (TextContent "C"))
                    other -> pure (Right (TextContent (big (Text.dropEnd 3 other))))
                }
        index <- indexOf ["A", "B", "C"]
        withAsync (runWorkers 2 [IndexJob deps index]) $ \_ -> do
          within (atomically (readTVar fake.bigRunning >>= check . (>= 1)))
          waitState index (m "C") isParsing
          readTVarIO fake.bigRunning >>= (@?= 1)
          started <- readTVarIO fake.parsed
          let (running, waiting)
                | big "A" `elem` started = (big "A", big "B")
                | otherwise = (big "B", big "A")
          release fake "C"
          release fake running
          release fake waiting
          waitDone index
    ]

-- | One pool, two indexes: @head@ first, then @base@. Their module
-- names differ, so the fake tells them apart. See Note [Indexing].
poolTests :: TestTree
poolTests =
  testGroup
    "pool"
    [ testCase "head's background before base's" $ do
        fake <- newFake []
        (h, b) <- twoIndexes ["A", "B"] ["C", "D"]
        within (runWorkers 1 (headBase fake.deps h b))
        readTVarIO fake.parsed >>= (@?= ["A", "B", "C", "D"]),
      testCase "changed first: head's, base's, then background" $ do
        fake <- newFake []
        (h, b) <- twoIndexes ["A", "B", "C"] ["D", "E", "F"]
        atomically $ do
          prioritise h [m "C", m "nope"]
          prioritise b [m "F", m "E"]
        within (runWorkers 1 (headBase fake.deps h b))
        readTVarIO fake.parsed >>= (@?= ["C", "F", "E", "A", "B", "D"]),
      testCase "a request beats changed; a module taken already is not pushed" $ do
        fake <- newFake ["C"]
        (h, b) <- twoIndexes ["A", "B", "C"] ["D", "E"]
        atomically (prioritise h [m "C"])
        withAsync (runWorkers 1 (headBase fake.deps h b)) $ \_ -> do
          waitState h (m "C") isParsing
          atomically $ do
            prioritise b [m "D"]
            requestModule b (m "E")
            prioritise h [m "C"]
          release fake "C"
          waitDone h
          waitDone b
        readTVarIO fake.parsed >>= (@?= ["C", "E", "D", "A", "B"]),
      testCase "a request on base beats head's background" $ do
        fake <- newFake ["A"]
        (h, b) <- twoIndexes ["A", "B", "C"] ["D", "E"]
        withAsync (runWorkers 1 (headBase fake.deps h b)) $ \_ -> do
          waitState h (m "A") isParsing
          atomically (requestModule b (m "E"))
          release fake "A"
          waitDone h
          waitDone b
        readTVarIO fake.parsed >>= (@?= ["A", "E", "B", "C", "D"]),
      testCase "head's requests before base's, whatever came first" $ do
        fake <- newFake ["A"]
        (h, b) <- twoIndexes ["A", "B", "C"] ["D", "E"]
        withAsync (runWorkers 1 (headBase fake.deps h b)) $ \_ -> do
          waitState h (m "A") isParsing
          atomically (requestModule b (m "E"))
          atomically (requestModule h (m "C"))
          release fake "A"
          waitDone h
          waitDone b
        readTVarIO fake.parsed >>= (@?= ["A", "C", "E", "B", "D"]),
      testCase "only big modules left, lock busy: the other worker waits" $ do
        -- Both big, both held in their parse. The worker without the
        -- lock must wait in STM, not exit.
        let FileSize limit = bigFileSize
            big n = n <> Text.replicate limit "x"
        fake <- newFake [big "A", big "B"]
        readers <- newTVarIO []
        parsers <- newTVarIO []
        let deps =
              fake.deps
                { readModule = \p -> do
                    me <- myThreadId
                    atomically (modifyTVar' readers (me :))
                    pure (Right (TextContent (big (Text.dropEnd 3 (relPathText p))))),
                  parse = \st t -> do
                    me <- myThreadId
                    atomically (modifyTVar' parsers (me :))
                    fake.deps.parse st t
                }
        (h, b) <- twoIndexes ["A"] ["B"]
        withAsync (runWorkers 2 (headBase deps h b)) $ \_ -> do
          -- Both workers read; one parses with the lock.
          (holder, other) <- within . atomically $ do
            rs <- readTVar readers
            ps <- readTVar parsers
            case (ps, nub rs) of
              ([p], [x, y]) -> pure (p, if x == p then y else x)
              _ -> retry
          let settled = \case
                ThreadBlocked BlockedOnSTM -> True
                ThreadFinished -> True
                _ -> False
          st <- within (waitFor settled (threadStatus other))
          st @?= ThreadBlocked BlockedOnSTM
          assertBool "the holder is the other one" (holder /= other)
          started <- readTVarIO fake.parsed
          let (running, waiting)
                | big "A" `elem` started = (big "A", big "B")
                | otherwise = (big "B", big "A")
          release fake running
          release fake waiting
          waitDone h
          waitDone b
        readTVarIO fake.bigMost >>= (@?= 1),
      testCase "big files on head and base never parse at once" $ do
        let FileSize limit = bigFileSize
            big n = n <> Text.replicate limit "x"
        fake <- newFake [big "C", big "D"]
        let deps =
              fake.deps
                { readModule = \p -> case relPathText p of
                    "C.hs" -> pure (Right (TextContent (big "C")))
                    "D.hs" -> pure (Right (TextContent (big "D")))
                    _ -> fake.deps.readModule p
                }
        (h, b) <- twoIndexes ["C", "E"] ["D", "F"]
        withAsync (runWorkers 2 (headBase deps h b)) $ \_ -> do
          within (atomically (readTVar fake.bigRunning >>= check . (>= 1)))
          -- The other worker skips the other big one and does the
          -- small ones.
          waitState h (m "E") isReady
          waitState b (m "F") isReady
          readTVarIO fake.bigRunning >>= (@?= 1)
          started <- readTVarIO fake.parsed
          let (running, waiting)
                | big "C" `elem` started = (big "C", big "D")
                | otherwise = (big "D", big "C")
          release fake running
          release fake waiting
          waitDone h
          waitDone b
        readTVarIO fake.bigMost >>= (@?= 1)
        sort <$> readTVarIO fake.parsed >>= (@?= [big "C", big "D", "E", "F"]),
      testCase "a request on base parks a worker that takes head's modules" $ do
        fake <- newFake ["A", "B", "C"]
        (h, b) <- twoIndexes ["A", "B", "C", "D"] ["E"]
        withHeldRequest b $ \done ->
          withAsync (runWorkers 2 (headBase fake.deps h b)) $ \_ -> do
            atomically (requestCount h) >>= (@?= 1)
            waitState h (m "A") isParsing
            release fake "A"
            waitState h (m "B") isParsing
            readTVarIO fake.most >>= (@?= 1)
            done
            within (atomically (readTVar fake.running >>= check . (== 2)))
            release fake "B"
            release fake "C"
            waitDone h
            waitDone b,
      testCase "a cancel fails what is not done, on both" $ do
        fake <- newFake ["A"]
        (h, b) <- twoIndexes ["A", "B"] ["C"]
        withAsync (runWorkers 1 (headBase fake.deps h b)) $ \workers -> do
          waitState h (m "A") isParsing
          cancel workers
          void (within (waitCatch workers))
        let stopped = Failed (IndexCrashed "indexing was stopped")
        Map.elems <$> atomically (readStates h) >>= (@?= [stopped, stopped])
        Map.elems <$> atomically (readStates b) >>= (@?= [stopped])
        atomically (readProgress b)
          >>= (@?= Progress {total = 1, ready = 0, failed = 1}),
      testCase "workers die: what is not done fails, on both" $ do
        fake <- newFake []
        let deps =
              fake.deps
                { parse = \st t ->
                    if t == "B" then throwIO HeapOverflow else fake.deps.parse st t
                }
        (h, b) <- twoIndexes ["A", "B"] ["C"]
        r <- try @AsyncException (within (runWorkers 1 (headBase deps h b)))
        r @?= Left HeapOverflow
        Map.elems <$> atomically (readStates h)
          >>= (@?= [Ready textOnlyResult, Failed crashed])
        Map.elems <$> atomically (readStates b) >>= (@?= [Failed crashed]),
      testCase "an empty index finishes" $ do
        fake <- newFake []
        (h, b) <- twoIndexes ["A"] []
        within (runWorkers 2 [IndexJob fake.deps b, IndexJob fake.deps h])
        within (runWorkers 2 [IndexJob fake.deps b])
        atomically (readProgress h)
          >>= (@?= Progress {total = 1, ready = 1, failed = 0})
        atomically (readProgress b)
          >>= (@?= Progress {total = 0, ready = 0, failed = 0})
        within (runWorkers 2 [])
        readTVarIO fake.parsed >>= (@?= ["A"]),
      testCase "an index from another pool: throws, and nothing is left to do" $ do
        fake <- newFake []
        h <- indexOf ["A"]
        b <- indexOf ["B"]
        r <- try @ErrorCall (within (runWorkers 1 (headBase fake.deps h b)))
        let why = "runWorkers: indexes from different pools"
        r @?= Left (ErrorCall why)
        let failed i = Map.elems <$> atomically (readStates i)
        mapM_ (\i -> failed i >>= (@?= [Failed (IndexCrashed (Text.pack why))])) [h, b]
        readTVarIO fake.parsed >>= (@?= []),
      testProperty "random requests on both: all done, each parsed once" poolProperty
    ]
  where
    crashed = IndexCrashed "heap overflow"

-- | Two indexes in one pool share parses by key (D-320). Each file's
-- text is its blob, or its name with no blob, so the fake's parse
-- list shows what was parsed.
shareTests :: TestTree
shareTests =
  testGroup
    "sharing"
    [ testCase "same blob and settings: one parse, both get it" $ do
        fake <- newFake []
        pool <- newPool
        let hf = [("A.hs", Just "x"), ("B.hs", Just "y")]
            bf = [("Moved.hs", Just "x"), ("C.hs", Just "z")]
        h <- indexBlobs pool hf
        b <- indexBlobs pool bf
        within (runWorkers 1 (headBase (blobReads fake (hf <> bf)) h b))
        sort <$> readTVarIO fake.parsed >>= (@?= ["x", "y", "z"])
        atomically (slotState b (m "Moved")) >>= (@?= Just (Ready textOnlyResult))
        atomically (shareCounts h) >>= (@?= ShareCounts {parses = 3, shares = 1})
        atomically (readProgress b)
          >>= (@?= Progress {total = 2, ready = 2, failed = 0}),
      testCase "same blob, other settings: two parses" $ do
        fake <- newFake []
        pool <- newPool
        let hf = [("A.hs", Just "x")]
            bf = [("A.lhs", Just "x")]
        h <- indexBlobs pool hf
        b <- indexBlobs pool bf
        within (runWorkers 1 (headBase (blobReads fake (hf <> bf)) h b))
        readTVarIO fake.parsed >>= (@?= ["x", "x"])
        atomically (shareCounts h) >>= (@?= ShareCounts {parses = 2, shares = 0}),
      testCase "no blob, same text and settings: one parse, read twice (D-353)" $ do
        fake <- newFake []
        readCount <- newTVarIO (0 :: Int)
        pool <- newPool
        let hf = [("A.hs", Nothing)]
            bf = [("A.hs", Nothing)]
            deps = countReads readCount (blobReads fake (hf <> bf))
        h <- indexBlobs pool hf
        b <- indexBlobs pool bf
        within (runWorkers 1 (headBase deps h b))
        readTVarIO fake.parsed >>= (@?= ["A"])
        readTVarIO readCount >>= (@?= 2)
        atomically (shareCounts h) >>= (@?= ShareCounts {parses = 1, shares = 1})
        Map.elems <$> atomically (readStates b) >>= (@?= [Ready textOnlyResult])
        Map.toList <$> atomically (cacheKeys pool) >>= (@?= [(ObjectId "A", 1)]),
      testCase "no blob, same text, other settings: two parses" $ do
        fake <- newFake []
        pool <- newPool
        h <- indexBlobs pool [("A.hs", Nothing), ("B.lhs", Nothing)]
        let deps = textReads fake [("A.hs", "t"), ("B.lhs", "t")]
        within (runWorkers 1 [IndexJob deps h])
        readTVarIO fake.parsed >>= (@?= ["t", "t"])
        Map.toList <$> atomically (cacheKeys pool) >>= (@?= [(ObjectId "t", 2)]),
      testCase "disk text equal to a blob: a hit; a blob takes no disk result" $ do
        fake <- newFake []
        pool <- newPool
        -- First the blob, then a file with no blob and the same text.
        let hf = [("A.hs", Just "x")]
        h <- indexBlobs pool hf
        within (runWorkers 1 [IndexJob (blobReads fake hf) h])
        d <- indexBlobs pool [("Copy.hs", Nothing)]
        within (runWorkers 1 [IndexJob (textReads fake [("Copy.hs", "x")]) d])
        -- The other way: a disk file first, then a blob. The blob is
        -- read and parsed: a result under a blob id comes from it.
        d2 <- indexBlobs pool [("New.hs", Nothing)]
        within (runWorkers 1 [IndexJob (textReads fake [("New.hs", "y")]) d2])
        let bf = [("B.hs", Just "y")]
        b <- indexBlobs pool bf
        within (runWorkers 1 [IndexJob (blobReads fake bf) b])
        readTVarIO fake.parsed >>= (@?= ["x", "y", "y"])
        atomically (shareCounts h) >>= (@?= ShareCounts {parses = 3, shares = 1})
        Map.elems <$> atomically (readStates d) >>= (@?= [Ready textOnlyResult])
        Map.elems <$> atomically (readStates b) >>= (@?= [Ready textOnlyResult]),
      testCase "no blob, a hash collision: both parsed, no entry replaced (D-353)" $ do
        fake <- newFake []
        pool <- newPool
        let deps =
              (textReads fake [("A.hs", "a"), ("B.hs", "b")])
                { textKey = const (ObjectId "same")
                }
        index <- indexIn pool ["A", "B", "A2"]
        let deps' =
              deps
                { readModule = \p ->
                    if relPathText p == "A2.hs"
                      then pure (Right (TextContent "a"))
                      else deps.readModule p
                }
        within (runWorkers 1 [IndexJob deps' index])
        -- A2 has A's text: a hit. B's text differs: parsed.
        readTVarIO fake.parsed >>= (@?= ["a", "b"])
        atomically (shareCounts index) >>= (@?= ShareCounts {parses = 2, shares = 1})
        Map.toList <$> atomically (cacheKeys pool) >>= (@?= [(ObjectId "same", 1)]),
      testCase "a big file with no blob, in the cache: a hit with no big-file lock" $ do
        let FileSize limit = bigFileSize
            big n = n <> Text.replicate limit "x"
        fake <- newFake [big "B1"]
        pool <- newPool
        let deps = textReads fake [("B1.hs", big "B1"), ("C.hs", big "C")]
            -- C is read only once B1 holds the lock in its parse.
            later =
              deps
                { readModule = \p -> do
                    when (relPathText p == "C.hs") $
                      atomically (readTVar fake.bigRunning >>= check . (>= 1))
                    deps.readModule p
                }
        first <- indexIn pool ["C"]
        within (runWorkers 1 [IndexJob deps first])
        index <- indexIn pool ["B1", "C"]
        withAsync (runWorkers 2 [IndexJob later index]) $ \_ -> do
          -- With the lock busy, C can only be done as a hit.
          waitState index (m "C") isReady
          release fake (big "B1")
          waitDone index
        readTVarIO fake.parsed >>= (@?= [big "C", big "B1"]),
      testCase "no blob, 50 modules, 10 texts, 8 workers: one entry per text" $ do
        fake <- newFake []
        pool <- newPool
        let names = [Text.pack ('M' : show i) | i <- [1 :: Int .. 50]]
            texts = [Text.pack ('t' : show (i `mod` 10)) | i <- [1 :: Int .. 50]]
            deps = textReads fake (zip (map (<> ".hs") names) texts)
        index <- indexIn pool names
        within (runWorkers 8 [IndexJob deps index])
        Map.elems <$> atomically (readStates index)
          >>= (@?= replicate 50 (Ready textOnlyResult))
        k <- atomically (shareCounts index)
        assertBool ("parses: " <> show k.parses) (k.parses >= 10 && k.parses <= 50)
        k.parses + k.shares @?= 50
        Map.toList <$> atomically (cacheKeys pool)
          >>= (@?= [(ObjectId t, 1) | t <- sort (nub texts)])
        atomically (ownedCount pool) >>= (@?= 0),
      testCase "same key twice in one index: one parse" $ do
        fake <- newFake []
        pool <- newPool
        let hf = [("A.hs", Just "x"), ("B.hs", Just "x")]
        h <- indexBlobs pool hf
        within (runWorkers 2 [IndexJob (blobReads fake hf) h])
        readTVarIO fake.parsed >>= (@?= ["x"])
        Map.elems <$> atomically (readStates h)
          >>= (@?= [Ready textOnlyResult, Ready textOnlyResult]),
      testCase "a request for a twin being parsed waits, then gets it" $ do
        fake <- newFake ["x"]
        pool <- newPool
        let hf = [("A.hs", Just "x"), ("B.hs", Just "y")]
            bf = [("Moved.hs", Just "x")]
        h <- indexBlobs pool hf
        b <- indexBlobs pool bf
        withAsync (runWorkers 2 (headBase (blobReads fake (hf <> bf)) h b)) $ \_ -> do
          waitState h (m "A") isParsing
          withAsync (awaitModule b (m "Moved")) $ \request -> do
            -- The other worker does B, then waits: Moved is A's twin.
            waitState h (m "B") isReady
            poll request >>= assertBool "answered before the parse" . isNothing
            atomically (slotState b (m "Moved")) >>= (@?= Just Pending)
            release fake "x"
            r <- within (waitCatch request)
            either (assertFailure . show) (@?= Just (Right textOnlyResult)) r
          waitDone h
          waitDone b
        sort <$> readTVarIO fake.parsed >>= (@?= ["x", "y"]),
      testCase "the owner can't read it: the twin reads it" $ do
        fake <- newFake []
        gate <- newEmptyMVar
        let hf = [("A.hs", Just "x")]
            bf = [("Moved.hs", Just "x")]
            deps =
              (blobReads fake (hf <> bf))
                { readModule = \p -> case relPathText p of
                    "A.hs" -> do
                      readMVar gate
                      pure (Left (ReadFailed "Permission denied"))
                    _ -> (blobReads fake (hf <> bf)).readModule p
                }
        pool <- newPool
        h <- indexBlobs pool hf
        b <- indexBlobs pool bf
        withAsync (runWorkers 2 (headBase deps h b)) $ \_ -> do
          waitState h (m "A") isParsing
          -- Moved waits for A's owner.
          atomically (slotState b (m "Moved")) >>= (@?= Just Pending)
          putMVar gate ()
          waitDone h
          waitDone b
        atomically (slotState h (m "A"))
          >>= (@?= Just (Failed (SourceUnreadable "Permission denied")))
        atomically (slotState b (m "Moved")) >>= (@?= Just (Ready textOnlyResult))
        readTVarIO fake.parsed >>= (@?= ["x"]),
      testCase "the owner finds it big while the lock is busy: no hang, one parse" $ do
        -- B1 holds the lock. A is read only then, so it is found big
        -- and put back; then its twin Moved too. Both wait for the lock.
        let FileSize limit = bigFileSize
            big n = n <> Text.replicate limit "x"
        fake <- newFake [big "B1"]
        let deps =
              fake.deps
                { readModule = \p -> case relPathText p of
                    "B1.hs" -> pure (Right (TextContent (big "B1")))
                    "A.hs" -> do
                      -- Once B1's parse has started.
                      atomically (readTVar fake.parsed >>= check . elem (big "B1"))
                      pure (Right (TextContent (big "X")))
                    _ -> pure (Right (TextContent (big "X")))
                }
        pool <- newPool
        let hf = [("B1.hs", Just "b1"), ("A.hs", Just "x")]
            bf = [("Moved.hs", Just "x")]
        h <- indexBlobs pool hf
        b <- indexBlobs pool bf
        withAsync (runWorkers 2 (headBase deps h b)) $ \_ -> do
          within (atomically (readTVar fake.bigRunning >>= check . (>= 1)))
          release fake (big "B1")
          waitDone h
          waitDone b
        sort <$> readTVarIO fake.parsed >>= (@?= [big "B1", big "X"])
        readTVarIO fake.bigMost >>= (@?= 1)
        atomically (slotState b (m "Moved")) >>= (@?= Just (Ready textOnlyResult)),
      testCase "a cancel while the owner parses: the next run parses the key" $ do
        fake <- newFake ["x"]
        pool <- newPool
        let hf = [("A.hs", Just "x")]
            bf = [("Moved.hs", Just "x")]
        h <- indexBlobs pool hf
        b <- indexBlobs pool bf
        let deps = blobReads fake (hf <> bf)
        withAsync (runWorkers 1 (headBase deps h b)) $ \workers -> do
          -- In the parse, not just claimed: else the cancel may come
          -- before the parse starts, and "x" is parsed only once.
          within (atomically (readTVar fake.parsed >>= check . elem "x"))
          cancel workers
          void (within (waitCatch workers))
        let stopped = Failed (IndexCrashed "indexing was stopped")
        Map.elems <$> atomically (readStates h) >>= (@?= [stopped])
        Map.elems <$> atomically (readStates b) >>= (@?= [stopped])
        -- A later run on the same pool: the key is not left owned.
        release fake "x"
        h2 <- indexBlobs pool hf
        within (runWorkers 1 [IndexJob (blobReads fake hf) h2])
        Map.elems <$> atomically (readStates h2) >>= (@?= [Ready textOnlyResult])
        readTVarIO fake.parsed >>= (@?= ["x", "x"]),
      testProperty "random keys: one entry per text, blobs parsed once" shareProperty,
      testCase "prune: only the live indexes' blobs and settings stay (D-352)" $ do
        fake <- newFake []
        pool <- newPool
        let hf = [("A.hs", Just "x"), ("B.hs", Just "y"), ("C.hs", Nothing)]
            bf = [("A.lhs", Just "x"), ("D.hs", Just "z")]
        h <- indexBlobs pool hf
        b <- indexBlobs pool bf
        within (runWorkers 1 (headBase (blobReads fake (hf <> bf)) h b))
        let keys = Map.toList <$> atomically (cacheKeys pool)
        -- C has no blob: its text is the key (D-353).
        keys
          >>= (@?= [(ObjectId k, n) | (k, n) <- [("C", 1), ("x", 2), ("y", 1), ("z", 1)]])
        -- The next generation: head's A edited (no blob now), B kept, C
        -- gone; base as it was, in a new index.
        let hf2 = [("A.hs", Nothing), ("B.hs", Just "y")]
        h2 <- indexBlobs pool hf2
        b2 <- indexBlobs pool bf
        pruneCache pool [h2, b2] >>= (@?= 2)
        keys >>= (@?= [(ObjectId "x", 1), (ObjectId "y", 1), (ObjectId "z", 1)])
        -- The kept results are hits: only A is parsed again.
        within (runWorkers 1 (headBase (blobReads fake (hf2 <> bf)) h2 b2))
        sort <$> readTVarIO fake.parsed >>= (@?= ["A", "C", "x", "x", "y", "z"])
        -- A's text is a key too now (D-353).
        pruneCache pool [] >>= (@?= 4)
        keys >>= (@?= []),
      testCase "prune, no blob: each path's last text stays (D-353)" $ do
        fake <- newFake []
        pool <- newPool
        let ns = ["A", "B", "C"]
            v1 = textReads fake [("A.hs", "a1"), ("B.hs", "b"), ("C.hs", "c")]
            v2 = textReads fake [("A.hs", "a2"), ("B.hs", "b"), ("C.hs", "c")]
            keys = Map.keys <$> atomically (cacheKeys pool)
        g1 <- indexIn pool ns
        within (runWorkers 1 [IndexJob v1 g1])
        -- A reload: nothing goes, then A is edited.
        g2 <- indexIn pool ns
        carrySeen g1 g2
        pruneCache pool [g2] >>= (@?= 0)
        within (runWorkers 1 [IndexJob v2 g2])
        readTVarIO fake.parsed >>= (@?= ["a1", "b", "c", "a2"])
        atomically (shareCounts g2) >>= (@?= ShareCounts {parses = 4, shares = 2})
        -- The next reload drops A's old text.
        g3 <- indexIn pool ns
        carrySeen g2 g3
        pruneCache pool [g3] >>= (@?= 1)
        keys >>= (@?= map ObjectId ["a2", "b", "c"]),
      testCase "prune, no blob: a slot never read keeps the hash from before" $ do
        fake <- newFake []
        pool <- newPool
        let deps = textReads fake [("A.hs", "a"), ("B.hs", "b")]
            keys = Map.keys <$> atomically (cacheKeys pool)
        g1 <- indexIn pool ["A", "B"]
        within (runWorkers 1 [IndexJob deps g1])
        -- Generation 2 never runs (a reload during indexing).
        g2 <- indexIn pool ["A", "B"]
        carrySeen g1 g2
        pruneCache pool [g2] >>= (@?= 0)
        g3 <- indexIn pool ["A", "B"]
        carrySeen g2 g3
        pruneCache pool [g3] >>= (@?= 0)
        keys >>= (@?= map ObjectId ["a", "b"])
        within (runWorkers 1 [IndexJob deps g3])
        readTVarIO fake.parsed >>= (@?= ["a", "b"])
        -- With no carry, nothing is live.
        g4 <- indexIn pool ["A", "B"]
        pruneCache pool [g4] >>= (@?= 2),
      testCase "prune: a too slow result goes, so a reload parses it again (D-353)" $ do
        fake <- newFake []
        pool <- newPool
        let slowly t
              | t == "slow" =
                  Parse
                    { result = TextOnly (Model.textOnlyModule TooSlow []),
                      used = AnyFact
                    }
              | otherwise = textOnly
            deps =
              (textReads fake [("A.hs", "slow"), ("B.hs", "b")])
                { parse = \st t -> slowly t <$ fake.deps.parse st t
                }
            hf = [("A.hs", Nothing), ("C.hs", Just "slow")]
            blobs = deps {readModule = \p -> (blobReads fake hf).readModule p}
        -- C (a blob) and A (no blob) both have the text "slow". C goes
        -- first, so A gets C's result.
        g1 <- indexIn pool ["A", "B"]
        c1 <- indexBlobs pool [("C.hs", Just "slow")]
        within (runWorkers 1 [IndexJob blobs c1, IndexJob deps g1])
        readTVarIO fake.parsed >>= (@?= ["slow", "b"])
        g2 <- indexIn pool ["A", "B"]
        c2 <- indexBlobs pool [("C.hs", Just "slow")]
        carrySeen g1 g2
        -- A and C share the "slow" entry: it goes, b stays.
        pruneCache pool [g2, c2] >>= (@?= 1)
        -- C parses again; A gets C's new result.
        within (runWorkers 1 [IndexJob blobs c2, IndexJob deps g2])
        readTVarIO fake.parsed >>= (@?= ["slow", "b", "slow"]),
      testCase "prune, no blob: a file no longer text keeps no hash" $ do
        fake <- newFake []
        pool <- newPool
        let binary = fake.deps {readModule = \_ -> pure (Right (Binary (FileSize 3)))}
        g1 <- indexIn pool ["A"]
        within (runWorkers 1 [IndexJob (textReads fake [("A.hs", "a")]) g1])
        g2 <- indexIn pool ["A"]
        carrySeen g1 g2
        pruneCache pool [g2] >>= (@?= 0)
        within (runWorkers 1 [IndexJob binary g2])
        g3 <- indexIn pool ["A"]
        carrySeen g2 g3
        pruneCache pool [g3] >>= (@?= 1),
      testCase "prune, no blob: other settings for the same text go" $ do
        fake <- newFake []
        pool <- newPool
        let deps = textReads fake [("A.hs", "t"), ("B.lhs", "t")]
        g1 <- indexBlobs pool [("A.hs", Nothing), ("B.lhs", Nothing)]
        within (runWorkers 1 [IndexJob deps g1])
        g2 <- indexBlobs pool [("A.hs", Nothing)]
        carrySeen g1 g2
        pruneCache pool [g2] >>= (@?= 1)
        Map.toList <$> atomically (cacheKeys pool) >>= (@?= [(ObjectId "t", 1)]),
      testCase "prune: an Owned key stays" $ do
        fake <- newFake ["x"]
        pool <- newPool
        let hf = [("A.hs", Just "x")]
        h <- indexBlobs pool hf
        withAsync (runWorkers 1 [IndexJob (blobReads fake hf) h]) $ \_ -> do
          waitState h (m "A") isParsing
          pruneCache pool [] >>= (@?= 0)
          Map.toList <$> atomically (cacheKeys pool) >>= (@?= [(ObjectId "x", 1)])
          release fake "x"
          waitDone h
    ]

-- | Sides with other packages (D-430). Each index is a library with
-- these dependencies. The fake's parse uses the fact names that are
-- words of the text, and its result says which ones the settings have.
factTests :: TestTree
factTests =
  testGroup
    "package facts"
    [ testCase "not used: one parse. Used: two" $ do
        fake <- newFake []
        pool <- newPool
        let fs =
              [ ("A", Just "a"),
                ("B", Just "b MIN_VERSION_q"),
                ("C", Just "c MIN_VERSION_p")
              ]
        h <- library pool ["q"] fs
        b <- library pool ["p", "q"] fs
        within (runWorkers 1 (headBase (factReads fake fs) h b))
        sort <$> readTVarIO fake.parsed
          >>= (@?= ["a", "b MIN_VERSION_q", "c MIN_VERSION_p", "c MIN_VERSION_p"])
        atomically (shareCounts h) >>= (@?= ShareCounts {parses = 4, shares = 2})
        h `has` ("B", ["MIN_VERSION_q"])
        b `has` ("B", ["MIN_VERSION_q"])
        h `has` ("C", [])
        b `has` ("C", ["MIN_VERSION_p"]),
      testCase "being parsed with other facts: waits, then a hit" $ do
        let t = "a MIN_VERSION_q"
            fs = [("A", Just t)]
        fake <- newFake [t]
        pool <- newPool
        h <- library pool ["q"] fs
        b <- library pool ["p", "q"] fs
        heldBy fake t (headBase (factReads fake fs) h b) $ do
          waitsFor b "A" h
          release fake t
          waitDone h
          waitDone b
        readTVarIO fake.parsed >>= (@?= [t])
        b `has` ("A", ["MIN_VERSION_q"])
        atomically (ownedCount pool) >>= (@?= 0),
      testCase "being parsed with other facts: waits, then parses" $ do
        let t = "a MIN_VERSION_p"
            fs = [("A", Just t)]
        fake <- newFake [t]
        pool <- newPool
        h <- library pool ["q"] fs
        b <- library pool ["p", "q"] fs
        heldBy fake t (headBase (factReads fake fs) h b) $ do
          waitsFor b "A" h
          release fake t
          waitDone h
          waitDone b
        readTVarIO fake.parsed >>= (@?= [t, t])
        readTVarIO fake.most >>= (@?= 1)
        h `has` ("A", [])
        b `has` ("A", ["MIN_VERSION_p"])
        atomically (ownedCount pool) >>= (@?= 0),
      testCase "three slots, two groups: two parses" $ do
        let t = "a MIN_VERSION_p"
            fs = [("A", Just t)]
        fake <- newFake []
        pool <- newPool
        is <- mapM (\ps -> library pool ps fs) [["p"], ["q"], ["p", "q"]]
        within (runWorkers 3 [IndexJob (factReads fake fs) i | i <- is])
        readTVarIO fake.parsed >>= (@?= [t, t])
        sequence_ [i `has` ("A", ps) | (i, ps) <- zip is [[p], [], [p]]]
        atomically (shareCounts (firstOf is))
          >>= (@?= ShareCounts {parses = 2, shares = 1})
        atomically (cacheKeys pool) >>= (@?= Map.fromList [(ObjectId t, 2)]),
      testCase "the owner can't read it: the waiting slot reads it" $ do
        fake <- newFake []
        pool <- newPool
        gate <- newEmptyMVar
        let fs = [("A", Just "a")]
            ok = factReads fake fs
            failing =
              ok {readModule = \_ -> readMVar gate >> pure (Left (ReadFailed "no"))}
        h <- library pool ["q"] fs
        b <- library pool ["p"] fs
        withAsync (runWorkers 2 [IndexJob failing h, IndexJob ok b]) $ \_ -> do
          waitState h (modId "A") isParsing
          waitsFor b "A" h
          putMVar gate ()
          waitDone h
          waitDone b
        atomically (slotState h (modId "A"))
          >>= (@?= Just (Failed (SourceUnreadable "no")))
        b `has` ("A", [])
        readTVarIO fake.parsed >>= (@?= ["a"])
        atomically (ownedCount pool) >>= (@?= 0),
      testCase "the owner is big and put back: no hang, each parsed once" $ do
        -- L holds the lock. A is read only then: found big, put back.
        let FileSize limit = bigFileSize
            lock = "l" <> Text.replicate limit "x"
            t = "a MIN_VERSION_p " <> Text.replicate limit "x"
            hf = [("L", Just lock), ("A", Just t)]
            bf = [("A", Just t)]
        fake <- newFake [lock]
        pool <- newPool
        let reads' = factReads fake hf
            deps =
              reads'
                { readModule = \f -> do
                    when (f == libFile "A") . atomically $
                      readTVar fake.parsed >>= check . elem lock
                    reads'.readModule f
                }
        h <- library pool ["q"] hf
        b <- library pool ["p"] bf
        withAsync (runWorkers 2 (headBase deps h b)) $ \_ -> do
          within (atomically (readTVar fake.bigRunning >>= check . (>= 1)))
          release fake lock
          waitDone h
          waitDone b
        sort <$> readTVarIO fake.parsed >>= (@?= [t, t, lock])
        readTVarIO fake.bigMost >>= (@?= 1)
        h `has` ("A", [])
        b `has` ("A", [p])
        atomically (ownedCount pool) >>= (@?= 0),
      testCase "a cancel, with a slot waiting: nothing is left owned" $ do
        let t = "a MIN_VERSION_p"
            fs = [("A", Just t)]
        fake <- newFake [t]
        pool <- newPool
        h <- library pool ["q"] fs
        b <- library pool ["p"] fs
        withAsync (runWorkers 2 (headBase (factReads fake fs) h b)) $ \workers -> do
          within (atomically (readTVar fake.parsed >>= check . elem t))
          waitsFor b "A" h
          cancel workers
          void (within (waitCatch workers))
        atomically (ownedCount pool) >>= (@?= 0)
        atomically (cacheKeys pool) >>= (@?= Map.empty)
        -- The next run parses both.
        release fake t
        h2 <- library pool ["q"] fs
        b2 <- library pool ["p"] fs
        within (runWorkers 2 (headBase (factReads fake fs) h2 b2))
        h2 `has` ("A", [])
        b2 `has` ("A", [p]),
      testCase "a request for the waiting slot is answered" $ do
        let t = "a MIN_VERSION_p"
            fs = [("A", Just t)]
        fake <- newFake [t]
        pool <- newPool
        h <- library pool ["q"] fs
        b <- library pool ["p"] fs
        heldBy fake t (headBase (factReads fake fs) h b) $
          withAsync (awaitModule b (modId "A")) $ \request -> do
            waitsFor b "A" h
            poll request >>= assertBool "answered before the parse" . isNothing
            release fake t
            r <- within (waitCatch request)
            either (assertFailure . show) (@?= Just (Right (factResult [p]))) r,
      testCase "too slow: only equal settings take it" $ do
        fake <- newFake []
        pool <- newPool
        let fs = [("A", Just "a")]
            slow = Parse {result = TextOnly slowModule, used = AnyFact}
            slowModule = Model.textOnlyModule TooSlow []
            deps = factReads fake fs
            slowDeps = deps {parse = \s t -> slow <$ deps.parse s t}
        is <- mapM (\ps -> library pool ps fs) [["p"], ["q"], ["p"]]
        within (runWorkers 1 [IndexJob slowDeps i | i <- is])
        readTVarIO fake.parsed >>= (@?= ["a", "a"])
        atomically (shareCounts (firstOf is))
          >>= (@?= ShareCounts {parses = 2, shares = 1}),
      testCase "a result from disk with other facts: a blob reads, then replaces it" $ do
        fake <- newFake []
        pool <- newPool
        let t = "a MIN_VERSION_p"
            run ps blob = do
              i <- library pool ps [("A", blob)]
              within (runWorkers 1 [IndexJob (factReads fake [("A", Just t)]) i])
              pure i
            entries = Map.elems <$> atomically (cacheKeys pool)
        _ <- run ["p"] Nothing
        -- No blob, other facts it doesn't use: a hit.
        d <- run ["p", "q"] Nothing
        readTVarIO fake.parsed >>= (@?= [t])
        d `has` ("A", [p])
        -- A blob: parsed, one entry.
        b <- run ["p", "r"] (Just t)
        readTVarIO fake.parsed >>= (@?= [t, t])
        b `has` ("A", [p])
        entries >>= (@?= [1])
        -- It's the blob's now: a hit for the next blob.
        _ <- run ["p"] (Just t)
        readTVarIO fake.parsed >>= (@?= [t, t])
        -- A disk result it doesn't fit stays.
        _ <- run ["q"] Nothing
        _ <- run ["r"] (Just t)
        readTVarIO fake.parsed >>= (@?= [t, t, t, t])
        entries >>= (@?= [2]),
      testCase "a result from disk stays out while a blob's parse has the core" $ do
        let t = "a MIN_VERSION_p"
            fs = [("A", Just t)]
        -- Only the blob's parse is held.
        held <- newFake [t]
        free <- newFake []
        pool <- newPool
        b <- library pool ["p"] fs
        d <- library pool ["q"] [("A", Nothing)]
        let entries = atomically (cacheKeys pool)
            one = Map.fromList [(ObjectId t, 1)]
            jobs = [IndexJob (factReads held fs) b, IndexJob (factReads free fs) d]
        heldBy held t jobs $ do
          waitState d (modId "A") isReady
          -- The Owned entry, alone.
          atomically (ownedCount pool) >>= (@?= 1)
          entries >>= (@?= one)
          release held t
          waitDone b
        d `has` ("A", [])
        b `has` ("A", [p])
        entries >>= (@?= one)
        atomically (ownedCount pool) >>= (@?= 0),
      testCase "prune: a package dropped. Not used: kept. Used: goes" $ do
        fake <- newFake []
        pool <- newPool
        let fs = [("A", Just "a"), ("B", Just "b MIN_VERSION_p")]
            deps = factReads fake fs
        g1 <- library pool ["p", "q"] fs
        within (runWorkers 1 [IndexJob deps g1])
        g2 <- library pool ["q"] fs
        pruneCache pool [g2] >>= (@?= 1)
        Map.keys <$> atomically (cacheKeys pool) >>= (@?= [ObjectId "a"])
        within (runWorkers 1 [IndexJob deps g2])
        readTVarIO fake.parsed >>= (@?= ["a", "b MIN_VERSION_p", "b MIN_VERSION_p"])
        g2 `has` ("B", [])
    ]
  where
    p = "MIN_VERSION_p"
    -- The fake's result when the settings have these names.
    factResult ns = IndexedTextOnly (factModule ns)
    has index (n, ns) =
      atomically (slotState index (modId n)) >>= (@?= Just (Ready (factResult ns)))
    firstOf = \case
      i : _ -> i
      [] -> error "no index"
    -- Run two workers, and the action once this text's parse is held.
    heldBy fake t jobs act =
      withAsync (runWorkers 2 jobs) $ \_ -> do
        within (atomically (readTVar fake.parsed >>= check . elem t))
        act
    -- The first index's module waits for the other's.
    waitsFor index n owner = do
      atomically (slotState owner (modId n)) >>= (@?= Just Parsing)
      atomically (slotState index (modId n)) >>= (@?= Just Pending)

factModule :: [Text] -> TextOnlyModule
factModule ns = Model.textOnlyModule (Preprocessed (Text.unwords ("facts" : ns))) []

-- | The fake's deps, for modules of 'library': each blob is its text.
-- The parse uses the fact names that are words of the text. Only the
-- dependencies' facts count: the package is "p", so its own are always
-- there.
factReads :: Fake -> [(Text, Maybe Text)] -> IndexDeps
factReads fake fs =
  fake.deps
    { readModule = \f ->
        pure . Right . TextContent $
          fromMaybe (error ("no text for " <> show f)) (join (lookup f files)),
      parse = \s t -> do
        _ <- fake.deps.parse s t
        let asked = filter isFactName (Text.words t)
            given = [n | (n, f) <- factMacros s.cpp.facts, f.by == ByGhc]
        pure
          Parse
            { result = TextOnly (factModule (filter (`elem` given) asked)),
              used = NamesUsed (Set.fromList asked)
            }
    }
  where
    files = [(libFile n, t) | (n, t) <- fs]

-- | An index of one library with these dependencies and modules, with
-- each module's blob, in this pool.
library :: Pool -> [Text] -> [(Text, Maybe Text)] -> IO Index
library pool deps ms =
  newIndex
    pool
    (\f -> ObjectId <$> join (lookup f [(libFile n, b) | (n, b) <- ms]))
    ( buildModuleIndex
        project {packages = map withDeps project.packages}
        (mkFileList FromDisk 0 [(libFile n, EntryFile) | (n, _) <- ms])
    )
  where
    project = libProject (map fst ms)
    withDeps pkg = pkg {components = map dependOn pkg.components}
    dependOn c = c {buildDepends = map PackageName deps}

-- | The fake's deps, reading each file's blob as its text, or its
-- name if it has none. Give every file of 'indexBlobs'.
blobReads :: Fake -> [(Text, Maybe Text)] -> IndexDeps
blobReads fake fs =
  fake.deps
    { readModule = \p ->
        let f = relPathText p
         in pure . Right . TextContent $
              fromMaybe (Text.dropEnd 3 f) (join (lookup f fs))
    }

-- | The fake's deps, reading each file as the text given. Give every
-- file of the index.
textReads :: Fake -> [(Text, Text)] -> IndexDeps
textReads fake fs =
  fake.deps
    { readModule = \p ->
        let f = relPathText p
         in pure . Right . TextContent $
              fromMaybe (error ("no text for " <> show f)) (lookup f fs)
    }

-- | Count the reads.
countReads :: TVar Int -> IndexDeps -> IndexDeps
countReads n deps =
  deps
    { readModule = \p -> do
        atomically (modifyTVar' n (+ 1))
        deps.readModule p
    }

-- | Random files on two indexes, random workers and requests. A file
-- has a blob x, y or z (its text), or no blob and the text x, y, z or
-- its own name. So files with no blob share texts with blob files.
shareProperty :: Property
shareProperty = property $ do
  let kind =
        Gen.element
          [ (Just "x", Just "x"),
            (Just "y", Just "y"),
            (Just "z", Just "z"),
            (Nothing, Just "x"),
            (Nothing, Just "y"),
            (Nothing, Just "z"),
            (Nothing, Nothing)
          ]
  hs <- forAll (Gen.list (Range.linear 0 6) kind)
  bs <- forAll (Gen.list (Range.linear 0 6) kind)
  workers <- forAll (Gen.int (Range.linear 1 4))
  let files tag ks =
        [ (name, blob, fromMaybe (Text.dropEnd 3 name) t)
        | (i, (blob, t)) <- zip [1 :: Int ..] ks,
          let name = tag <> Text.pack (show i) <> ".hs"
        ]
      hf = files "h" hs
      bf = files "b" bs
      all' = hf <> bf
      names = [f | (f, _, _) <- all'] <> ["none.hs"]
  asks <- forAll (Gen.list (Range.linear 0 8) (Gen.element names))
  (parsed, states, counts, keys, owned) <- evalIO $ do
    fake <- newFake []
    pool <- newPool
    h <- indexBlobs pool [(f, k) | (f, k, _) <- hf]
    b <- indexBlobs pool [(f, k) | (f, k, _) <- bf]
    let deps = textReads fake [(f, t) | (f, _, t) <- all']
        onIndex f = if "h" `Text.isPrefixOf` f then h else b
        idOf f = LooseModule (path f)
    withAsync (runWorkers workers (headBase deps h b)) $ \run -> do
      mapM_ (\f -> within (awaitModule (onIndex f) (idOf f))) asks
      within (waitCatch run) >>= either throwIO pure
    states <- atomically ((<>) <$> readStates h <*> readStates b)
    parsed <- readTVarIO fake.parsed
    counts <- atomically (shareCounts h)
    keys <- atomically (cacheKeys pool)
    owned <- atomically (ownedCount pool)
    pure (parsed, states, counts, keys, owned)
  let texts = sort (nub [t | (_, _, t) <- all'])
      total = length all'
  -- Each text at least once. Blob claims wait on an Owned key, so
  -- only reads with no blob can add a parse: a text with only blob
  -- files is parsed once.
  sort (nub parsed) === texts
  let parsesOf t = length (filter (== t) parsed)
      keyless t = length [() | (_, Nothing, t') <- all', t' == t]
      blobbed t = any (\(_, b, t') -> isJust b && t' == t) all'
  forM_ texts $ \t ->
    assert (parsesOf t <= keyless t + (if blobbed t then 1 else 0))
  Map.elems states === replicate total (Ready textOnlyResult)
  counts === ShareCounts {parses = length parsed, shares = total - length parsed}
  -- One entry per text (all files have the same settings), none Owned.
  Map.toList keys === [(ObjectId t, 1) | t <- texts]
  owned === 0

-- | Poll until the value is right. For a thread's status, which has no
-- STM to wait on.
waitFor :: (a -> Bool) -> IO a -> IO a
waitFor ok get = do
  x <- get
  if ok x then pure x else threadDelay 1_000 >> waitFor ok get

-- | Jobs for two indexes, head first, with the same deps.
headBase :: IndexDeps -> Index -> Index -> [IndexJob]
headBase deps h b = [IndexJob deps h, IndexJob deps b]

-- | Two indexes in one pool.
twoIndexes :: [Text] -> [Text] -> IO (Index, Index)
twoIndexes hs bs = do
  pool <- newPool
  h <- indexIn pool hs
  b <- indexIn pool bs
  pure (h, b)

-- | Some workers on two indexes; requests on either, while they run.
poolProperty :: Property
poolProperty = property $ do
  nh <- forAll (Gen.int (Range.linear 0 6))
  nb <- forAll (Gen.int (Range.linear 0 6))
  workers <- forAll (Gen.int (Range.linear 1 3))
  let hs = [Text.pack ('h' : show i) | i <- [1 .. nh]]
      bs = [Text.pack ('b' : show i) | i <- [1 .. nb]]
  asks <- forAll (Gen.list (Range.linear 0 8) (Gen.element (hs <> bs <> ["none"])))
  (parsed, states) <- evalIO $ do
    fake <- newFake []
    (h, b) <- twoIndexes hs bs
    let onIndex n = if "h" `Text.isPrefixOf` n then h else b
    withAsync (runWorkers workers (headBase fake.deps h b)) $ \run -> do
      mapM_ (\n -> within (awaitModule (onIndex n) (m n))) asks
      within (waitCatch run) >>= either throwIO pure
    states <- atomically ((<>) <$> readStates h <*> readStates b)
    parsed <- readTVarIO fake.parsed
    pure (parsed, states)
  sort parsed === sort (hs <> bs)
  Map.elems states === replicate (nh + nb) (Ready textOnlyResult)

-- | Hold a request in 'withRequest'. The action gets a way to end it;
-- it ends anyway on return.
withHeldRequest :: Index -> (IO () -> IO a) -> IO a
withHeldRequest index act = do
  entered <- newEmptyMVar
  done <- newEmptyMVar
  withAsync (withRequest index (putMVar entered () >> readMVar done)) $ \req -> do
    within (takeMVar entered)
    act $ do
      _ <- tryPutMVar done ()
      void (within (waitCatch req))

-- | With the real parser: in the "Parsing" group (Q-RTS-BLACKHOLE).
parsingTests :: TestTree
parsingTests =
  testGroup
    "Index names"
    [ testProperty "random packages: each slot has its own settings' parse" factProperty,
      testCase "the name table grows as modules are done" $ do
        fake <- newFake ["module B where\nb = 1\n"]
        let deps =
              fake.deps
                { readModule = \p -> pure . Right . TextContent $ case relPathText p of
                    "A.hs" -> "module A (a) where\ndata T = K\na = 1\n"
                    _ -> "module B where\nb = 1\n",
                  parse = \s t -> do
                    _ <- fake.deps.parse s t
                    parseGuardedWithFacts s t
                }
        index <- indexOf ["A", "B"]
        withAsync (runWorkers 1 [IndexJob deps index]) $ \_ -> do
          waitState index (m "B") isParsing
          names <- atomically (readNames index)
          fmap (map (\e -> (e.name, e.exported))) names
            @?= Map.fromList [(m "A", [("T", False), ("K", False), ("a", True)])]
          release fake "module B where\nb = 1\n"
          waitDone index
        names <- atomically (readNames index)
        Map.keys names @?= [m "A", m "B"]
        -- A parsed module keeps its text, for the docs page, and the
        -- keys of find references.
        atomically (slotState index (m "A")) >>= \case
          Just (Ready (IndexedParsed p)) -> do
            p.text @?= "module A (a) where\ndata T = K\na = 1\n"
            p.occKeys @?= occKeys p.text p.parsed
          other -> assertFailure (take 300 (show other)),
      testCase "no blob, two texts with one hash: each keeps its own text (D-353)" $ do
        fake <- newFake []
        let texts =
              [("A.hs", "module A where\na = 1\n"), ("B.hs", "module B where\nb = 2\n")]
            deps =
              (textReads fake texts)
                { parse = \st t -> do
                    _ <- fake.deps.parse st t
                    parseGuardedWithFacts st t,
                  textKey = const (ObjectId "same")
                }
        index <- indexOf ["A", "B"]
        within (runWorkers 1 [IndexJob deps index])
        length <$> readTVarIO fake.parsed >>= (@?= 2)
        forM_ [("A", "A.hs"), ("B", "B.hs")] $ \(n, f) ->
          atomically (slotState index (m n)) >>= \case
            Just (Ready (IndexedParsed p)) -> Just p.text @?= lookup f texts
            other -> assertFailure (take 300 (show other)),
      testCase "a shared parse: the twin gets the result and the names" $ do
        fake <- newFake []
        let text = "module A (a) where\na = 1\n"
            deps =
              fake.deps
                { readModule = \_ -> pure (Right (TextContent text)),
                  parse = \st t -> do
                    _ <- fake.deps.parse st t
                    parseGuardedWithFacts st t
                }
        pool <- newPool
        h <- indexBlobs pool [("A.hs", Just "x")]
        b <- indexBlobs pool [("Moved.hs", Just "x")]
        within (runWorkers 1 (headBase deps h b))
        readTVarIO fake.parsed >>= (@?= [text])
        hs <- atomically (slotState h (m "A"))
        bs <- atomically (slotState b (m "Moved"))
        bs @?= hs
        names <- atomically (readNames b)
        fmap (map (.name)) names @?= Map.fromList [(m "Moved", ["a"])]
    ]

-- | Random sides with random packages, with the real parser: each slot
-- has what a parse with its own settings gives, and a blob is parsed once
-- per group of slots that differ on a package it uses (D-430).
factProperty :: Property
factProperty = property $ do
  sides <-
    forAll . Gen.list (Range.constant 1 4) $
      (,)
        <$> Gen.subsequence ["p", "q", "r"]
        <*> Gen.list (Range.constant 0 5) ((,) <$> Gen.element texts <*> blobbed)
  workers <- forAll (Gen.int (Range.linear 1 4))
  let names = zip (map (Text.pack . ('M' :) . show) [1 :: Int ..])
      slots = [(k, n) | (k, (_, ms)) <- zip [0 ..] sides, (n, _) <- names ms]
  -- "none" isn't a module; it keeps the list non-empty.
  asks <- forAll (Gen.list (Range.linear 0 6) (Gen.element ((0, "none") : slots)))
  (got, counts, owned) <- evalIO $ do
    -- Shared by the workers (Q-RTS-BLACKHOLE).
    mapM_ evaluate texts
    fake <- newFake []
    pool <- newPool
    jobs <- mapM (job fake pool . fmap names) sides
    withAsync (runWorkers workers jobs) $ \run -> do
      forM_ asks $ \(k, n) ->
        within (awaitModule (jobs !! k).index (modId n))
      within (waitCatch run) >>= either throwIO pure
    got <-
      atomically . sequence $
        [ (t,b,) <$> slotView j.index (modId n)
        | (j, (_, ms)) <- zip jobs sides,
          (n, (t, b)) <- names ms
        ]
    counts <- atomically (mapM (shareCounts . (.index)) (take 1 jobs))
    owned <- atomically (ownedCount pool)
    pure (got, counts, owned)
  owned === 0
  forM_ got $ \(t, _, view) -> case view of
    Just v -> v.state === fresh v.settings t
    Nothing -> assert False
  let groups =
        length . nub $
          [(t, answers t v.settings) | (t, _, Just v) <- got]
      keyless = length [() | (_, False, _) <- got]
      total = sum (map (.parses) counts)
  cover 15 "a parse shared across packages" (length counts == 1 && shared got)
  assert (total >= groups && total <= groups + keyless)
  sum (map (\c -> c.parses + c.shares) counts) === length got
  where
    blobbed = Gen.frequency [(4, pure True), (1, pure False)]
    job fake pool (ps, ms) = do
      index <- library pool ps [(n, if b then Just t else Nothing) | (n, (t, b)) <- ms]
      let deps = factReads fake [(n, Just t) | (n, (t, _)) <- ms]
      pure
        IndexJob
          { deps = deps {parse = \s t -> evaluate (parseWithFacts s t)},
            index = index
          }
    fresh s t =
      let r = parseWithFacts s t
       in Ready $ case r.result of
            Parsed pm -> IndexedParsed (newParsedSource t pm r.used)
            TextOnly o -> IndexedTextOnly o
    -- What the facts say for the names the text uses.
    answers t s = case (parseWithFacts s t).used of
      NamesUsed ns -> Just [(n, lookup n (factMacros s.cpp.facts)) | n <- Set.toList ns]
      AnyFact -> Nothing
    shared got =
      or
        [ a.cpp.facts /= b.cpp.facts && answers t a == answers t b
        | (t, _, Just SlotView {settings = a}) <- got,
          (t', _, Just SlotView {settings = b}) <- got,
          t == t'
        ]
    texts =
      [ "module M where\na = 1\n",
        cpp "#ifdef MIN_VERSION_p\nb = 1\n#endif\n",
        cpp "#define HAS(x) defined(MIN_VERSION_/**/x)\n#if HAS(q)\nc = 1\n#endif\n",
        cpp "#ifdef MIN_VERSION_p\n#ifdef MIN_VERSION_r\nd = = 1\n#endif\n#endif\n",
        cpp "#if 0\n#ifdef MIN_VERSION_r\n#endif\n#endif\ne = 1\n"
      ]
    cpp t = "{-# LANGUAGE CPP #-}\nmodule M where\n" <> t

-- * Fakes

data Fake = Fake
  { deps :: IndexDeps,
    -- | Parse calls, by text, in order.
    parsed :: TVar [Text],
    -- | Parses running now, and the most at once.
    running :: TVar Int,
    most :: TVar Int,
    -- | The same, for texts over 'bigFileSize'.
    bigRunning :: TVar Int,
    bigMost :: TVar Int,
    gates :: Map.Map Text (MVar ()),
    logged :: TVar [Text]
  }

-- | Each module's text is its name. A parse of a text in the list waits
-- until it's released.
newFake :: [Text] -> IO Fake
newFake held = do
  parsed <- newTVarIO []
  running <- newTVarIO 0
  most <- newTVarIO 0
  bigRunning <- newTVarIO 0
  bigMost <- newTVarIO 0
  logged <- newTVarIO []
  gates <- Map.fromList <$> mapM (\t -> (t,) <$> newEmptyMVar) held
  let parse :: ParseSettings -> Text -> IO Parse
      parse _ t = do
        let FileSize limit = bigFileSize
            isBig = Text.length t > limit
            enter r mx = do
              modifyTVar' r (+ 1)
              n <- readTVar r
              modifyTVar' mx (max n)
        atomically $ do
          modifyTVar' parsed (<> [t])
          enter running most
          when isBig (enter bigRunning bigMost)
        mapM_ readMVar (Map.lookup t gates)
        atomically $ do
          modifyTVar' running (subtract 1)
          when isBig (modifyTVar' bigRunning (subtract 1))
        pure textOnly
      deps =
        IndexDeps
          { readModule = \p ->
              pure (Right (TextContent (Text.dropEnd 3 (relPathText p)))),
            parse = parse,
            logger =
              newLogger LevelVerbose (\l -> atomically (modifyTVar' logged (<> [l]))),
            label = "",
            -- The text is its own id: in 'blobReads' a blob's text is
            -- its id too, as with real blob ids.
            textKey = ObjectId
          }
  pure
    Fake
      { deps = deps,
        parsed = parsed,
        running = running,
        most = most,
        bigRunning = bigRunning,
        bigMost = bigMost,
        gates = gates,
        logged = logged
      }

-- | Let a held parse finish.
release :: Fake -> Text -> IO ()
release fake t = case Map.lookup t fake.gates of
  Just gate -> putMVar gate ()
  Nothing -> assertFailure ("not held: " <> show t)

textOnly :: Parse
textOnly = Parse {result = TextOnly textOnlyModule, used = mempty}

textOnlyModule :: TextOnlyModule
-- Not TooSlow: a reload drops those (D-353).
textOnlyModule = Model.textOnlyModule (Preprocessed "fake") []

textOnlyResult :: Indexed
textOnlyResult = IndexedTextOnly textOnlyModule

-- | An index of loose modules, one per name (@A@ is @A.hs@).
indexOf :: [Text] -> IO Index
indexOf ns = do
  pool <- newPool
  indexIn pool ns

-- | An index of loose modules, one per name, in this pool.
indexIn :: Pool -> [Text] -> IO Index
indexIn pool ns = indexBlobs pool [(n <> ".hs", Nothing) | n <- ns]

-- | An index of loose modules, by file name, with each file's blob, in
-- this pool.
indexBlobs :: Pool -> [(Text, Maybe Text)] -> IO Index
indexBlobs pool fs =
  newIndex
    pool
    (\p -> ObjectId <$> join (lookup (relPathText p) fs))
    ( buildModuleIndex
        project
        (mkFileList FromDisk 0 [(path f, EntryFile) | (f, _) <- fs])
    )
  where
    project =
      Project
        { source = ImplicitRootCabalFiles,
          withCompiler = Nothing,
          ghc = DetectedGhc {version = parserGhcVersion, source = GhcFromParser},
          packages = [],
          brokenPackages = [],
          warnings = []
        }

m :: Text -> ModuleId
m n = LooseModule (path (n <> ".hs"))

path :: Text -> RelPath
path p = fromMaybe (error ("bad path " <> show p)) (relPathFromSegments [p])
