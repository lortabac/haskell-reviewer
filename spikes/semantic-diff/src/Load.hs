-- | Load both sides of a range with the product's code: list, read the
-- project, index with the parse workers. Throwaway spike code.
module Load
  ( Loaded (..),
    withRepo,
    sideMod,
  )
where

import Control.Concurrent.STM (atomically)
import Control.Exception (evaluate)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import HaskellReviewer.Core.Changed (ModuleKey (..), changedModules, moduleKeys)
import HaskellReviewer.Core.FileContent (FileContent (..))
import HaskellReviewer.Core.FileList (EntryKind (..), FileList (..))
import HaskellReviewer.Core.Modules (ModuleId, ModuleIndex (..), buildModuleIndex)
import HaskellReviewer.Core.Project (Project, hostPlatform)
import HaskellReviewer.Core.RelPath (relPathText)
import HaskellReviewer.Core.Renames (Change (..), ModifiedFile (..), Pairing (..), RenamedFile (..), defaultSettings)
import HaskellReviewer.Core.Revspec (DiffRequest (..), parseRevspec)
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Effects.FileSystem (ReadError (..), checkRoot)
import HaskellReviewer.Effects.Log (LogLevel (..), newLogger)
import HaskellReviewer.Effects.Pairing (FilePairing (..), pairListed)
import HaskellReviewer.Effects.Parser (parseGuarded, warmUpParser)
import HaskellReviewer.Effects.Source
  ( Listed (..),
    Lister (..),
    Probe (..),
    probeFiles,
    readSourceEntry,
    sharedBlob,
    sourceBlob,
    textKeyOf,
  )
import HaskellReviewer.Session.Index
  ( Index,
    IndexDeps (..),
    IndexJob (..),
    Indexed (..),
    ParsedSource (..),
    SlotState (..),
    newIndex,
    newPool,
    prioritise,
    readStates,
    runWorkers,
  )
import HaskellReviewer.Session.Project (readProject)
import Match (SideMod (..))
import System.Exit (exitFailure)
import System.IO (stderr)
import Units (moduleUnits)

data Loaded = Loaded
  { indexes :: Pair ModuleIndex,
    index :: Pair Index,
    states :: Pair (Map ModuleId SlotState),
    changed :: Pair [ModuleId],
    -- | Changed files that are no module on either side: (path, how).
    otherFiles :: [(Text, Text)],
    -- | Modules on both sides whose parse settings differ.
    settingsChanged :: Set.Set ModuleId,
    readText :: Pair (ModuleId -> IO Text),
    loadMs :: [(Text, Double)]
  }

die' :: Text -> IO a
die' m = Text.IO.hPutStrLn stderr m >> exitFailure

-- | Load ROOT at RANGE and run the action while the object reader is
-- open. The clock gives ms.
withRepo :: IO Double -> FilePath -> Text -> (Loaded -> IO a) -> IO a
withRepo now rootPath range act = do
  let logger = newLogger LevelInfo (Text.IO.hPutStrLn stderr)
  root <- checkRoot rootPath >>= either (die' . Text.pack . show) pure
  spec <- either (die' . Text.pack . show) pure (parseRevspec range)
  probeFiles logger root (Just (DiffSpec spec)) >>= \case
    Left e -> die' (Text.pack (show e))
    Right (BrowseProbe _) -> die' "not a diff"
    Right (DiffProbe _ with) -> with $ \listers -> do
      t0 <- now
      warmUpParser
      t1 <- now
      lh <- listers.head.list >>= either (die' . Text.pack . show) pure
      lb <- listers.base.list >>= either (die' . Text.pack . show) pure
      t2 <- now
      let readIdx (l :: Listed) = do
            -- readProject lives in Session.Project.
            project <- readProjectOf l
            evaluate (buildModuleIndex project l.files)
      ih <- readIdx lh
      ib <- readIdx lb
      _ <- evaluate (Set.size ih.ids + Set.size ib.ids)
      let keys = Pair {head = moduleKeys (sourceBlob lh.source) ih, base = moduleKeys (sourceBlob lb.source) ib}
          ch = changedModules keys
      _ <- evaluate (length ch.head + length ch.base)
      t3 <- now
      pool <- newPool
      xh <- newIndex pool (sharedBlob lh.source) ih
      xb <- newIndex pool (sharedBlob lb.source) ib
      atomically $ do
        prioritise xh ch.head
        prioritise xb ch.base
      let deps (l :: Listed) tag =
            IndexDeps
              { readModule = \p -> case Map.lookup p l.files.entries of
                  Just EntryFile -> readSourceEntry l.source p EntryFile
                  _ -> pure (Left ReadGone),
                parse = parseGuarded,
                logger = logger,
                label = tag,
                textKey = textKeyOf l.source
              }
      runWorkers 8 [IndexJob (deps lh "head: ") xh, IndexJob (deps lb "base: ") xb]
      t4 <- now
      sh <- atomically (readStates xh)
      sb <- atomically (readStates xb)
      pairing <- pairListed defaultSettings Pair {head = lh, base = lb}
      t5 <- now
      let modulePaths = Set.fromList (map relPathText (Map.elems ih.paths <> Map.elems ib.paths))
          others = case pairing of
            Nothing -> []
            Just fp ->
              [ (p, how)
              | c <- fp.pairing.changes,
                (p, how) <- changeOf c,
                not (p `Set.member` modulePaths)
              ]
          reader (l :: Listed) (idx :: ModuleIndex) i = case Map.lookup i idx.paths of
            Nothing -> pure ""
            Just p ->
              readSourceEntry l.source p EntryFile >>= \case
                Right (TextContent t) -> pure t
                _ -> pure ""
      act
        Loaded
          { indexes = Pair {head = ih, base = ib},
            index = Pair {head = xh, base = xb},
            states = Pair {head = sh, base = sb},
            changed = ch,
            settingsChanged =
              Set.fromList
                [ i
                | (i, k) <- keys.head,
                  Just o <- [lookup i keys.base],
                  k.settings /= o.settings
                ],
            otherFiles = others,
            readText = Pair {head = reader lh ih, base = reader lb ib},
            loadMs =
              [ ("warm-up", t1 - t0),
                ("list", t2 - t1),
                ("project+changed", t3 - t2),
                ("index-both-sides", t4 - t3),
                ("pairing", t5 - t4)
              ]
          }
  where
    changeOf = \case
      Added p -> [(relPathText p, "added")]
      Removed p -> [(relPathText p, "removed")]
      Modified m -> [(relPathText m.path, "modified")]
      Renamed r -> [(relPathText r.to, "renamed")]

-- | One side of a module, from its slot.
sideMod :: Text -> (ModuleId -> IO Text) -> Map ModuleId SlotState -> ModuleId -> IO (Maybe SideMod)
sideMod path readT states i = case Map.lookup i states of
  Nothing -> pure Nothing
  Just (Ready (IndexedParsed ps)) ->
    pure (Just SideMod {path = path, text = ps.text, parsed = Just (ps.parsed, moduleUnits ps.text ps.parsed)})
  Just _ -> do
    t <- readT i
    pure (Just SideMod {path = path, text = t, parsed = Nothing})

readProjectOf :: Listed -> IO Project
readProjectOf l = readProject l.source l.files hostPlatform Nothing
