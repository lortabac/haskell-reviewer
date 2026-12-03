-- | Match units across sides: by key, then moves (G6), then renames
-- (G7). Throwaway spike code.
module Match
  ( SideMod (..),
    ModPair (..),
    Ref (..),
    Entry (..),
    Other (..),
    Result (..),
    diffModules,
    entryModule,
    entryId,
    entryFlags,
  )
where

import Classify
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.ModuleModel (ParsedModule)
import HaskellReviewer.Core.Modules (ModuleId, renderModuleId)
import HaskellReviewer.Core.Names (DeclId (..), InstanceKey (..), headText)
import Rename
import Units

-- | One side of a changed module.
data SideMod = SideMod
  { path :: Text,
    text :: Text,
    -- | 'Nothing': text only.
    parsed :: Maybe (ParsedModule, ModuleUnits)
  }

data ModPair = ModPair
  { mid :: ModuleId,
    base :: Maybe SideMod,
    head :: Maybe SideMod,
    -- | The parse settings differ (a .cabal change): equal unit texts
    -- are compared by tokens too.
    settingsDiffer :: Bool
  }

data Ref = Ref
  { mid :: ModuleId,
    path :: Text,
    unit :: Unit
  }

data Entry = Entry
  { cls :: Class,
    docsAlso :: Bool,
    moved :: Bool,
    renamed :: Bool,
    score :: Maybe Double,
    short :: Bool,
    bits :: [Text],
    base :: Maybe Ref,
    head :: Maybe Ref
  }

-- | A change outside every unit.
data Other = Other
  { what :: Text,
    area :: Text
  }
  deriving (Eq, Ord)

data Result = Result
  { entries :: [Entry],
    others :: [Other],
    renameStats :: RenameStats,
    -- | The rename pass input: removed, added.
    renameInput :: ([Cand], [Cand]),
    duplicateIds :: Int,
    textOnlyModules :: Int,
    settingsOnly :: Int,
    settingsOnlyQuiet :: Int,
    -- | Entries in those pairs (units whose tokens differ though the
    -- text is the same), and units compared there.
    settingsOnlyEntries :: Int,
    settingsOnlyUnits :: Int,
    -- | Pairs with other settings, text changed or not.
    settingsDifferPairs :: Int,
    modulesMovedUnchanged :: [(Text, Text, Int)],
    -- | Instances added and removed in one module with the same class,
    -- one from a clause, one standalone: likely an arity miss.
    derivMiss :: [(Text, Text, Text)],
    sigChangedUnexported :: Int
  }

entryModule :: Entry -> Text
entryModule e = case (e.base, e.head) of
  (_, Just h) -> renderModuleId h.mid
  (Just b, _) -> renderModuleId b.mid
  _ -> ""

entryId :: Entry -> Text
entryId e = case (e.base, e.head) of
  (Just b, Just h)
    | b.unit.declId /= h.unit.declId -> renderId b.unit.declId <> " -> " <> renderId h.unit.declId
  (_, Just h) -> renderId h.unit.declId
  (Just b, _) -> renderId b.unit.declId
  _ -> ""

entryFlags :: Entry -> [Text]
entryFlags e =
  ["moved" | e.moved] <> ["renamed" | e.renamed] <> ["docs-also" | e.docsAlso]

-- | Entries and Other changes of the changed module pairs: match by
-- key, then moves, then the rename pass at this threshold.
diffModules :: Double -> [ModPair] -> Result
diffModules t pairs =
  Result
    { entries = sortOn entryKey (keyed <> moves <> renamed <> leftovers),
      -- A settings-only line only when no unit of the pair is an entry.
      others =
        Set.toList
          ( Set.fromList
              [ o
              | p <- pairs,
                o <- othersOf p,
                o.area /= "settings-only" || not (any (inPair p) keyed)
              ]
          ),
      renameStats = rstats,
      renameInput = (map cand rC, map cand aC),
      duplicateIds = sum [length mu.duplicates | p <- pairs, s <- sides p, Just (_, mu) <- [s.parsed]],
      textOnlyModules = length [() | p <- pairs, s <- sides p, not (isJust s.parsed)],
      settingsOnly = length settingsPairs,
      settingsOnlyQuiet =
        length [() | p <- settingsPairs, null [() | e <- keyed, inPair p e]],
      settingsOnlyEntries = length [() | p <- settingsPairs, e <- keyed, inPair p e],
      settingsOnlyUnits =
        sum [length mu.units | p <- settingsPairs, Just h <- [p.head], Just (_, mu) <- [h.parsed]],
      settingsDifferPairs = length [() | p <- pairs, p.settingsDiffer],
      modulesMovedUnchanged = movedModules,
      derivMiss = derivs,
      sigChangedUnexported =
        length [() | e <- keyed <> moves <> renamed, e.cls == Signature, Just h <- [e.head], not h.unit.exported]
    }
  where
    sides p = [s | Just s <- [p.base, p.head]]
    both p = case (p.base, p.head) of
      (Just b, Just h) -> Just (b, h)
      _ -> Nothing
    settingsPairs = [p | p <- pairs, Just (b, h) <- [both p], b.text == h.text]
    inPair p e = maybe False (\r -> r.mid == p.mid) e.head
    -- Moved and renamed pairs token-compare too when a side's module has
    -- other parse settings.
    settingsSet = Set.fromList [p.mid | p <- pairs, p.settingsDiffer]
    settingsOf m = m `Set.member` settingsSet

    -- Matched by key, and the ones left on one side.
    (keyed, removedPool, addedPool) = foldr step ([], [], []) pairs
    step p (es, rs, as) = case (p.base, p.head) of
      (Just b, Just h)
        | Just (_, bu) <- b.parsed,
          Just (_, hu) <- h.parsed ->
            let (es', rs', as') = matchModule p.settingsDiffer p.mid b h bu hu
             in (es' <> es, rs' <> rs, as' <> as)
      (Just b, Nothing) | Just (_, bu) <- b.parsed -> (es, refs p.mid b bu <> rs, as)
      (Nothing, Just h) | Just (_, hu) <- h.parsed -> (es, rs, refs p.mid h hu <> as)
      _ -> (es, rs, as)
    refs m s mu = [Ref m s.path u | u <- mu.units]

    -- Moves (G6): same id, unique on both sides.
    rByKey = Map.fromListWith (<>) [(r.unit.declId, [r]) | r <- removedPool]
    aByKey = Map.fromListWith (<>) [(a.unit.declId, [a]) | a <- addedPool]
    movePairs =
      [ (r, a)
      | (k, [r]) <- Map.toList rByKey,
        Just [a] <- [Map.lookup k aByKey]
      ]
    moves =
      [ let v = compareUnits True (settingsOf r.mid || settingsOf a.mid) r.unit a.unit
         in Entry v.cls v.docsAlso True False Nothing False v.bits (Just r) (Just a)
      | (r, a) <- movePairs
      ]
    movedKeys = Set.fromList [r.unit.declId | (r, _) <- movePairs]
    restR = [r | r <- removedPool, not (r.unit.declId `Set.member` movedKeys)]
    restA = [a | a <- addedPool, not (a.unit.declId `Set.member` movedKeys)]

    -- Renames (G7): no instances.
    renameable r = r.unit.kind `notElem` [KInstance, KFamInst]
    rC = zip [0 :: Int ..] (filter renameable restR)
    aC = zip [0 :: Int ..] (filter renameable restA)
    cand (i, r) = Cand r.unit.kind (renderModuleId r.mid) (renderId r.unit.declId) r.unit.streams.renameTokens i
    (rpairs, rstats) = renamePass t (map cand rC) (map cand aC)
    rMap = Map.fromList rC
    aMap = Map.fromList aC
    renamed =
      [ let v = compareUnits True (settingsOf r.mid || settingsOf a.mid) (normaliseOwn r.unit) (normaliseOwn a.unit)
         in Entry
              v.cls
              v.docsAlso
              (r.mid /= a.mid)
              (r.unit.declId /= a.unit.declId)
              (Just p.score)
              p.short
              v.bits
              (Just r)
              (Just a)
      | p <- rpairs,
        Just r <- [Map.lookup p.base rMap],
        Just a <- [Map.lookup p.head aMap]
      ]
    usedR = Set.fromList [p.base | p <- rpairs]
    usedA = Set.fromList [p.head | p <- rpairs]
    leftovers =
      [Entry Removed False False False Nothing False [] (Just r) Nothing | (i, r) <- rC, not (i `Set.member` usedR)]
        <> [Entry Added False False False Nothing False [] Nothing (Just a) | (i, a) <- aC, not (i `Set.member` usedA)]
        <> [Entry Removed False False False Nothing False [] (Just r) Nothing | r <- restR, not (renameable r)]
        <> [Entry Added False False False Nothing False [] Nothing (Just a) | a <- restA, not (renameable a)]

    -- Whole modules moved with no change: the base module is gone on
    -- head, the head module is new, and every unit moved between them
    -- unchanged.
    goneModules = Set.fromList [p.mid | p <- pairs, isJust p.base, not (isJust p.head)]
    newModules = Set.fromList [p.mid | p <- pairs, isJust p.head, not (isJust p.base)]
    movedModules =
      [ (renderModuleId bm, renderModuleId hm, n)
      | ((bm, hm), (n, allSame)) <- Map.toList moveGroups,
        allSame,
        bm `Set.member` goneModules,
        hm `Set.member` newModules,
        Just bn <- [Map.lookup bm removedCount],
        bn == n,
        Just an <- [Map.lookup hm addedCount],
        an == n
      ]
    moveGroups =
      Map.fromListWith
        (\(a, x) (b, y) -> (a + b, x && y))
        [ ((r.mid, a.mid), (1 :: Int, e.cls == MovedOrRenamedOnly && null e.bits))
        | e <- moves,
          Just r <- [e.base],
          Just a <- [e.head]
        ]
    removedCount = Map.fromListWith (+) [(r.mid, 1 :: Int) | r <- removedPool]
    addedCount = Map.fromListWith (+) [(a.mid, 1 :: Int) | a <- addedPool]

    derivs =
      [ (renderModuleId m, renderId x.unit.declId, renderId y.unit.declId)
      | Entry {cls = Removed, base = Just x} <- leftovers,
        Entry {cls = Added, head = Just y} <- leftovers,
        let m = x.mid,
        y.mid == m,
        x.unit.kind == KInstance,
        y.unit.kind == KInstance,
        className x.unit.declId == className y.unit.declId,
        typeWord x.unit.declId == typeWord y.unit.declId,
        Text.takeWhile (/= ' ') x.unit.form /= Text.takeWhile (/= ' ') y.unit.form
      ]
    -- The first type name of the head.
    typeWord = \case
      Inst k -> take 1 [w | w <- Text.words (Text.filter (`notElem` ("()[]'" :: String)) (headText k.head)), w /= ""]
      _ -> []
    className :: DeclId -> Maybe Text
    className = \case
      Inst k -> Just k.name
      _ -> Nothing

    entryKey e = (entryModule e, classText e.cls, entryId e)

-- | One module on both sides, parsed.
matchModule :: Bool -> ModuleId -> SideMod -> SideMod -> ModuleUnits -> ModuleUnits -> ([Entry], [Ref], [Ref])
matchModule settingsDiffer m b h bu hu = (entries, rs, as)
  where
    group mu = Map.fromListWith (flip (<>)) [(u.declId, [u]) | u <- mu.units]
    gb = group bu
    gh = group hu
    keys = Set.toList (Set.fromList (Map.keys gb <> Map.keys gh))
    -- Duplicates pair by order.
    zipped =
      [ (x, y)
      | k <- keys,
        let xs = Map.findWithDefault [] k gb
            ys = Map.findWithDefault [] k gh,
        (x, y) <- zipLong xs ys
      ]
    zipLong (x : xs) (y : ys) = (Just x, Just y) : zipLong xs ys
    zipLong xs [] = [(Just x, Nothing) | x <- xs]
    zipLong [] ys = [(Nothing, Just y) | y <- ys]
    entries =
      [ Entry v.cls v.docsAlso False False Nothing False v.bits (Just (Ref m b.path x)) (Just (Ref m h.path y))
      | (Just x, Just y) <- zipped,
        let v = compareUnits False settingsDiffer x y,
        v.cls /= Unchanged
      ]
    rs = [Ref m b.path x | (Just x, Nothing) <- zipped]
    as = [Ref m h.path y | (Nothing, Just y) <- zipped]

-- | Changes outside units (G17, G19).
othersOf :: ModPair -> [Other]
othersOf p = case (p.base, p.head) of
  (Just b, Just h)
    | b.text == h.text -> [Other name "settings-only" | p.settingsDiffer]
    | Just (_, bu) <- b.parsed,
      Just (_, hu) <- h.parsed ->
        [ Other name a
        | a <- Set.toList (Set.fromList (Map.keys bu.areas <> Map.keys hu.areas)),
          Map.lookup a bu.areas /= Map.lookup a hu.areas
        ]
          <> [Other name "splice" | map snd bu.splices /= map snd hu.splices]
          <> [Other name "outside-units-no-token" | quiet bu hu]
    | otherwise ->
        [Other name ("not-parsed:" <> sideNames [("base", b), ("head", h)])]
  (Just b, Nothing) | not (isJust b.parsed) -> [Other name "not-parsed:base"]
  (Nothing, Just h) | not (isJust h.parsed) -> [Other name "not-parsed:head"]
  _ -> []
  where
    name = renderModuleId p.mid
    -- Texts differ, yet no unit, area or splice does: the change is in
    -- text with no token (CPP-excluded lines, blank lines, whitespace
    -- between units).
    quiet bu hu =
      Map.keys bu.areas == Map.keys hu.areas
        && and [Map.lookup a bu.areas == Map.lookup a hu.areas | a <- Map.keys bu.areas]
        && map snd bu.splices == map snd hu.splices
        && sameUnits bu hu
    sameUnits bu hu =
      let key u = (u.declId, u.streams.text, u.form)
       in map key bu.units == map key hu.units
    sideNames xs = Text.intercalate "+" [n | (n, s) <- xs, not (isJust s.parsed)]
