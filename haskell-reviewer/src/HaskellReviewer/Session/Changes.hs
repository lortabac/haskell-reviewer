{-# LANGUAGE StrictData #-}

-- StrictData: the fields are strict; the caller forces the rest
-- (Note [Changes slot]).

-- | The Changes view's slot (diff mode): its answer for one generation,
-- computed in the background once every changed module is indexed
-- (SPEC §10.2, §11.4.8, D-386). See Note [Changes slot].
module HaskellReviewer.Session.Changes
  ( -- * Types
    ChangesSlot,
    Watch (..),
    WatchSide (..),
    ChangesProblem (..),
    ChangesReady (..),
    ChangesNow (..),
    Waiting (..),

    -- * Operations
    newChangesSlot,
    watchChanges,
    finishChanges,
    changesNowSTM,
    awaitWatched,

    -- * Building the input
    slotSide,
    buildPairs,
  )
where

import Control.Concurrent.STM
  ( STM,
    TVar,
    atomically,
    newTVarIO,
    readTVar,
    retry,
    writeTVar,
  )
import Control.Monad (forM_)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Merge.Strict qualified as Merge
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import HaskellReviewer.Core.Modules (ModuleId)
import HaskellReviewer.Core.SemanticDiff
  ( ModulePair (..),
    ModuleSide (..),
    OnBoth (..),
    PairSides (..),
    ParsedSide (..),
    SideContent (..),
    TextDiff (..),
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Session.Index
  ( Index,
    Indexed (..),
    ParsedSource (..),
    SlotState (..),
    SlotView (..),
    awaitDone,
    doneAmong,
  )

{- Note [Changes slot]

One slot per generation, in diff mode. It goes:

- NotStarted: made with the generation;
- Watching: before the fill, if both sides were built and paired. It
  holds the changed modules of each side (D-317). A background job
  waits for each of them to be done, then computes the answer;
- Finished: the answer, or why there is none. ChangesNotRun: a side
  was not built or not paired. ChangesStopped: the job was cancelled
  (a reload, or shutdown). ChangesCrashed: a bug, with its message.

The first Finished wins. The route ('changesNowSTM') waits while
NotStarted, says "pending" with the counts while some watched module
is not done, and waits again once all are done, for the job's answer.
A watched module always gets done: the workers fill it, or it fails
when they stop.

Q-RTS-BLACKHOLE: request threads read the slot. The Watch and the
body are forced before they go in.
-}

-- | Where a generation's Changes answer goes. See Note [Changes slot].
newtype ChangesSlot = ChangesSlot (TVar ChangesState)

-- | See Note [Changes slot].
data ChangesState
  = NotStarted
  | Watching Watch
  | Finished (Either ChangesProblem ChangesReady)

-- | The changed modules of each side, and their indexes.
newtype Watch = Watch {sides :: Pair WatchSide}

-- | One side's changed modules.
data WatchSide = WatchSide
  { index :: Index,
    modules :: [ModuleId]
  }

-- | Why there is no answer.
data ChangesProblem
  = -- | A side was not built, or the files not paired.
    ChangesNotRun
  | -- | The job was cancelled: a reload or shutdown.
    ChangesStopped
  | -- | A bug, with its message.
    ChangesCrashed Text
  deriving (Eq, Show)

-- | The answer: the encoded body of api/changes.
newtype ChangesReady = ChangesReady {body :: LBS.ByteString}

-- | What a request sees.
data ChangesNow
  = ChangesPending Waiting
  | ChangesDone (Either ChangesProblem ChangesReady)

-- | How many watched modules are done, of how many.
data Waiting = Waiting
  { ready :: Int,
    total :: Int
  }
  deriving (Eq, Show)

-- | A new slot, NotStarted.
newChangesSlot :: IO ChangesSlot
newChangesSlot = ChangesSlot <$> newTVarIO NotStarted

-- | NotStarted to Watching. 'False' if it was not NotStarted. The
-- caller forces the watch first.
watchChanges :: ChangesSlot -> Watch -> IO Bool
watchChanges (ChangesSlot v) w =
  atomically $
    readTVar v >>= \case
      NotStarted -> True <$ writeTVar v (Watching w)
      _ -> pure False

-- | Put in the answer, or why there is none. Only the first one counts:
-- 'False' if it was Finished already. The caller forces the body.
finishChanges :: ChangesSlot -> Either ChangesProblem ChangesReady -> IO Bool
finishChanges (ChangesSlot v) x =
  atomically $
    readTVar v >>= \case
      Finished _ -> pure False
      _ -> True <$ writeTVar v (Finished x)

-- | What a request gets now. Waits while NotStarted, and once every
-- watched module is done until the answer is in. See Note [Changes
-- slot].
changesNowSTM :: ChangesSlot -> STM ChangesNow
changesNowSTM (ChangesSlot v) =
  readTVar v >>= \case
    NotStarted -> retry
    Finished x -> pure (ChangesDone x)
    Watching w -> do
      let sides = [w.sides.head, w.sides.base]
      done <- sum <$> mapM (\s -> doneAmong s.index s.modules) sides
      let total = length w.sides.head.modules + length w.sides.base.modules
      if done < total
        then pure (ChangesPending Waiting {ready = done, total = total})
        else retry

-- | Wait until every watched module is done, one at a time.
awaitWatched :: Watch -> IO ()
awaitWatched w =
  forM_ [w.sides.head, w.sides.base] $ \s ->
    forM_ s.modules $ \i -> atomically (awaitDone s.index i)

-- * Building the input

-- | A module side from its slot: parsed if it is Ready and parsed,
-- else not parsed.
slotSide :: SlotView -> ModuleSide
slotSide v =
  ModuleSide
    { path = v.path,
      settings = v.settings,
      content = case v.state of
        Ready (IndexedParsed p) ->
          SideParsed ParsedSide {text = p.text, parsed = p.parsed}
        _ -> SideNotParsed
    }

-- | The module pairs, in id order, from each side's changed modules.
-- A module on both sides gets its line diff from the function given
-- when both are parsed; else 'TextNotDiffed'. The diffs run in order,
-- one at a time.
buildPairs ::
  (Pair Text -> IO TextDiff) -> Pair (Map ModuleId ModuleSide) -> IO [ModulePair]
buildPairs diff sides = mapM pairOf (Map.toAscList plans)
  where
    plans =
      Merge.merge
        (Merge.mapMissing (\_ b -> OnlyBase b))
        (Merge.mapMissing (\_ h -> OnlyHead h))
        (Merge.zipWithMatched (\_ b h -> OnBothSides Pair {base = b, head = h}))
        sides.base
        sides.head
    pairOf (i, plan) =
      ModulePair i <$> case plan of
        OnlyBase b -> pure (BaseOnly b)
        OnlyHead h -> pure (HeadOnly h)
        OnBothSides p -> BothSides . OnBoth p <$> linesOf p
    linesOf p = case (p.base.content, p.head.content) of
      (SideParsed b, SideParsed h) -> diff Pair {base = b.text, head = h.text}
      _ -> pure TextNotDiffed

-- * Internal

-- | Which sides a module is on, before its line diff.
data Plan
  = OnlyBase ModuleSide
  | OnlyHead ModuleSide
  | OnBothSides (Pair ModuleSide)
