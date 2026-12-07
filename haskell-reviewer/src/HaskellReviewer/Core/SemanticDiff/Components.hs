{-# LANGUAGE StrictData #-}

-- | A file in several components (a test-suite that lists a library's
-- module): the core gives each change once per module; here they
-- become one, listing every module (SPEC §4.6, D-387). Pure. See Note
-- [Components].
module HaskellReviewer.Core.SemanticDiff.Components
  ( -- * Types
    MergedEntry (..),
    MergedNotice (..),
    MergedKey (..),
    MergedMove (..),
    MergedOther (..),
    MergedModuleOther (..),

    -- * Operations
    mergeComponents,
    mergeNotices,
    mergeOthers,
    moveEntries,
    forceMerged,
  )
where

import Data.Containers.ListUtils (nubOrd)
import Data.IntMap.Strict qualified as IntMap
import Data.List (find)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import HaskellReviewer.Core.Modules (ModuleId)
import HaskellReviewer.Core.Names (DeclId)
import HaskellReviewer.Core.RelPath (RelPath)
import HaskellReviewer.Core.Renames qualified as Renames
import HaskellReviewer.Core.SemanticDiff
  ( BothOther (..),
    ChangedEntry (..),
    DeclRef (..),
    Entry (..),
    ModuleMove (..),
    ModuleOther (..),
    Notice (..),
    Other (..),
    OtherFound (..),
    SettingsGroup,
    SharedKey (..),
    SkippedKind,
    entryRefs,
  )
import HaskellReviewer.Core.Sides (Pair (..))

{- Note [Components]

A file can be in several components: a test-suite that lists a
library's module, say. Each component has its own module id, so the
core sees the file once per module, and each change of it comes once
per module. Here they become one.

Entries ('mergeComponents'): two are one when they are the same but
for their modules: same constructor, change and link, and on each side
the same path, id, kind and extent. The first keeps its place in the
list; the others go, and their modules are kept in 'also', in order,
no repeats.

Then a Removed (or Added) entry that is a Changed entry's base (or
head) in another module joins it, when all its modules are still on
head (or were on base). That's a declaration moved out of (or into)
such a file: it is removed once per module, so the move by key skips
it, and the similarity pass pairs one copy only (moved, inferred). The
others would stay Removed. A module that is gone on head (a
test-suite no longer lists the file) really lost the declaration: its
Removed entries stay, and the Changed entry lists only the modules
still there.

A link is compared as is. Renames of such a file count once in the
core (Note [Moves and renames] in "HaskellReviewer.Core.SemanticDiff"),
so instances that follow one have the same link in every component.

Other changes in a module ('mergeOthers'): the same found (paths and
all). Settings and file lines have no module: kept as they are.

Notices ('mergeNotices'): shared keys of the same module paths, id and
counts; module moves with the same entries but for their modules (the
entries get the other modules too). A skipped rename kind has no
module and counts the whole diff: kept as it is (a file in two
components counts twice there).
-}

-- | An entry, with the other modules it was found in.
data MergedEntry = MergedEntry
  { entry :: Entry,
    -- | Each side's other modules, not the entry's own, in order, no
    -- repeats. Empty on a side the entry has no ref on.
    also :: Pair [ModuleId]
  }
  deriving (Eq, Show)

-- | A notice, merged where it has modules.
data MergedNotice
  = MergedSharedKeys MergedKey
  | -- | No module: as is.
    MergedSkipped SkippedKind
  | MergedModuleMove MergedMove
  deriving (Eq, Show)

-- | A shared-keys notice, with its other modules.
data MergedKey = MergedKey
  { key :: SharedKey,
    also :: [ModuleId]
  }
  deriving (Eq, Show)

-- | A module move, with the other modules on each side.
data MergedMove = MergedMove
  { move :: ModuleMove,
    also :: Pair [ModuleId]
  }
  deriving (Eq, Show)

-- | Another change, merged where it has a module.
data MergedOther
  = MergedInModule MergedModuleOther
  | -- | No module: as is.
    MergedSettings SettingsGroup
  | -- | No module: as is.
    MergedFile Renames.Change
  deriving (Eq, Show)

-- | An Other change in a module, with the other modules it was found
-- in.
data MergedModuleOther = MergedModuleOther
  { other :: ModuleOther,
    also :: [ModuleId]
  }
  deriving (Eq, Show)

-- | Merge the entries that are the same but for their modules, in
-- order, then fold copies left Removed or Added into the moves. Takes
-- each side's modules. See Note [Components].
mergeComponents :: Pair (Set ModuleId) -> [Entry] -> [MergedEntry]
mergeComponents known = foldOneSided known . map merged . mergeWith entryKey sameEntry
  where
    merged g =
      MergedEntry
        { entry = g.first,
          also =
            Pair
              { base = othersOn (.base) g,
                head = othersOn (.head) g
              }
        }
    othersOn pick g = others (sideModule pick g.first) (map (sideModule pick) g.rest)
    sideModule pick e = (.module_) <$> pick (entryRefs e)

-- | Merge the notices that are the same but for their modules, in
-- order. The function gives a module's paths. See Note [Components].
mergeNotices :: (ModuleId -> Pair (Maybe RelPath)) -> [Notice] -> [MergedNotice]
mergeNotices paths = map merged . mergeWith (noticeKey paths) sameNotice
  where
    merged g = case g.first of
      SharedKeys k ->
        MergedSharedKeys
          MergedKey
            { key = k,
              also = others (Just k.module_) [Just l.module_ | SharedKeys l <- g.rest]
            }
      RenamesSkipped k -> MergedSkipped k
      ModuleMoved m ->
        MergedModuleMove
          MergedMove
            { move = m,
              also =
                Pair
                  { base = others (Just m.base) [Just n.base | ModuleMoved n <- g.rest],
                    head = others (Just m.head) [Just n.head | ModuleMoved n <- g.rest]
                  }
            }

-- | Merge the Other changes in a module that are the same but for it,
-- in order. See Note [Components].
mergeOthers :: [Other] -> [MergedOther]
mergeOthers = map merged . mergeWith otherKey sameOther
  where
    merged g = case g.first of
      InModule m ->
        MergedInModule
          MergedModuleOther
            { other = m,
              also = others (Just m.module_) [Just n.module_ | InModule n <- g.rest]
            }
      SettingsOnly s -> MergedSettings s
      FileOther c -> MergedFile c

-- | A module move's entries, each with the move's other modules.
moveEntries :: MergedMove -> [MergedEntry]
moveEntries m =
  [MergedEntry {entry = Changed c, also = m.also} | c <- NonEmpty.toList m.move.entries]

-- | Force the modules lists (Q-RTS-BLACKHOLE). The entries, notices
-- and others are forced by the core's own functions.
forceMerged :: [MergedEntry] -> [MergedNotice] -> [MergedOther] -> ()
forceMerged es ns os =
  foldr (\e r -> both e.also `seq` r) () es `seq`
    foldr (\n r -> notice n `seq` r) () ns `seq`
      foldr (\o r -> other o `seq` r) () os
  where
    each = foldr seq ()
    both p = each p.base `seq` each p.head
    notice = \case
      MergedSharedKeys k -> each k.also
      MergedSkipped _ -> ()
      MergedModuleMove m -> both m.also
    other = \case
      MergedInModule m -> each m.also
      _ -> ()

-- * Internal

-- | An item and the ones merged into it.
data Group a = Group
  { first :: a,
    rest :: [a]
  }

-- | The state of 'mergeWith' while it walks the list.
data Acc k a = Acc
  { -- | Each group's first item and its place in the list, the last
    -- seen first.
    firsts :: [(Int, a)],
    -- | The firsts again, by key, to find a group.
    byKey :: Map k [(Int, a)],
    -- | The items merged into each group (by its first's place), the
    -- last seen first.
    rests :: IntMap.IntMap [a]
  }

-- | Group the items 'same' says are one. Only items with the same key
-- are compared; an item with no key is a group alone. The groups come
-- in the order of their first items.
mergeWith :: (Ord k) => (a -> Maybe k) -> (a -> a -> Bool) -> [a] -> [Group a]
mergeWith key same xs = [group i x | (i, x) <- reverse end.firsts]
  where
    end = foldl' step start (zip [0 ..] xs)
    start = Acc {firsts = [], byKey = Map.empty, rests = IntMap.empty}
    group i x = Group {first = x, rest = reverse (IntMap.findWithDefault [] i end.rests)}
    step acc (i, x) = case key x of
      Nothing -> acc {firsts = (i, x) : acc.firsts}
      Just k ->
        let known = Map.findWithDefault [] k acc.byKey
         in case find (\(_, f) -> same f x) known of
              Just (j, _) -> acc {rests = IntMap.insertWith (<>) j [x] acc.rests}
              Nothing ->
                acc
                  { firsts = (i, x) : acc.firsts,
                    byKey = Map.insert k (known <> [(i, x)]) acc.byKey
                  }

-- | The other modules, in order, no repeats.
others :: Maybe ModuleId -> [Maybe ModuleId] -> [ModuleId]
others own ms = filter ((/= own) . Just) (nubOrd [m | Just m <- ms])

-- | A Removed entry joins the Changed entry whose base it is, but for
-- the module, if all its modules are still on head; an Added one the
-- Changed whose head it is, if all its modules were on base. See Note
-- [Components].
foldOneSided :: Pair (Set ModuleId) -> [MergedEntry] -> [MergedEntry]
foldOneSided known ms =
  [ MergedEntry {entry = m.entry, also = withJoined i m}
  | (i, m) <- numbered,
    not (IntMap.member i joinedTo)
  ]
  where
    numbered = zip [0 :: Int ..] ms
    -- The first Changed entry for each side's unit.
    changedBy pick =
      Map.fromListWith
        (\_ old -> old)
        [ (unitKey r, (i, r))
        | (i, MergedEntry {entry = Changed c}) <- numbered,
          let r = pick c
        ]
    bases = changedBy (.base)
    heads = changedBy (.head)
    -- One-sided entries that join a Changed one: to which, on which
    -- side, with their modules.
    joinedTo =
      IntMap.fromList
        [ (i, j)
        | (i, m) <- numbered,
          Just j <- [target m]
        ]
    target m = case m.entry of
      Removed r | stillOn known.head (r.module_ : m.also.base) -> copyOf bases r
      Added r | stillOn known.base (r.module_ : m.also.head) -> copyOf heads r
      _ -> Nothing
    stillOn side = all (`Set.member` side)
    copyOf table r = case Map.lookup (unitKey r) table of
      Just (j, c) | sameUnit c r, c.module_ /= r.module_ -> Just j
      _ -> Nothing
    -- The modules each Changed entry gets, by side.
    gained =
      IntMap.fromListWith
        (\new old -> Pair {base = old.base <> new.base, head = old.head <> new.head})
        [ (j, oneSidedModules m)
        | (i, m) <- numbered,
          Just j <- [IntMap.lookup i joinedTo]
        ]
    oneSidedModules m = case m.entry of
      Removed r -> Pair {base = r.module_ : m.also.base, head = []}
      Added r -> Pair {base = [], head = r.module_ : m.also.head}
      Changed _ -> Pair {base = [], head = []}
    withJoined i m = case (IntMap.lookup i gained, m.entry) of
      (Just g, Changed c) ->
        Pair
          { base = others (Just c.base.module_) (map Just (m.also.base <> g.base)),
            head = others (Just c.head.module_) (map Just (m.also.head <> g.head))
          }
      _ -> m.also

-- | Units that can be copies have the same key.
data UnitKey = UnitKey
  { path :: RelPath,
    id :: DeclId
  }
  deriving (Eq, Ord)

unitKey :: DeclRef -> UnitKey
unitKey r = UnitKey {path = r.path, id = r.id}

-- | Entries that can merge have the same key: each side's unit.
data EntryKey = EntryKey
  { base :: Maybe UnitKey,
    head :: Maybe UnitKey
  }
  deriving (Eq, Ord)

entryKey :: Entry -> Maybe EntryKey
entryKey e = Just EntryKey {base = unitKey <$> refs.base, head = unitKey <$> refs.head}
  where
    refs = entryRefs e

-- | The same but for the modules.
sameEntry :: Entry -> Entry -> Bool
sameEntry a b = case (a, b) of
  (Added x, Added y) -> sameUnit x y
  (Removed x, Removed y) -> sameUnit x y
  (Changed x, Changed y) -> sameChanged x y
  _ -> False

sameChanged :: ChangedEntry -> ChangedEntry -> Bool
sameChanged x y =
  sameUnit x.base y.base
    && sameUnit x.head y.head
    && x.change == y.change
    && x.link == y.link

-- | The same unit, but for the module.
sameUnit :: DeclRef -> DeclRef -> Bool
sameUnit x y =
  x.path == y.path && x.id == y.id && x.kind == y.kind && x.extent == y.extent

-- | Notices that can merge have the same key.
data NoticeKey
  = SharedKeyKey PathsKey DeclId
  | MoveKey UnitKey UnitKey
  deriving (Eq, Ord)

noticeKey :: (ModuleId -> Pair (Maybe RelPath)) -> Notice -> Maybe NoticeKey
noticeKey paths = \case
  SharedKeys k ->
    let p = paths k.module_
     in Just (SharedKeyKey PathsKey {base = p.base, head = p.head} k.id)
  RenamesSkipped _ -> Nothing
  ModuleMoved m ->
    let c = NonEmpty.head m.entries
     in Just (MoveKey (unitKey c.base) (unitKey c.head))

-- | The same but for the modules. Shared keys: the key says the paths
-- and the id.
sameNotice :: Notice -> Notice -> Bool
sameNotice a b = case (a, b) of
  (SharedKeys x, SharedKeys y) -> x.id == y.id && x.count == y.count
  (ModuleMoved x, ModuleMoved y) ->
    length x.entries == length y.entries
      && and (NonEmpty.zipWith sameChanged x.entries y.entries)
  _ -> False

-- | Each side's path, if on that side.
data PathsKey = PathsKey
  { base :: Maybe RelPath,
    head :: Maybe RelPath
  }
  deriving (Eq, Ord)

-- | Others that can merge have the same paths.
otherKey :: Other -> Maybe PathsKey
otherKey = \case
  InModule m -> Just $ case m.found of
    OnlyBase p -> PathsKey {base = Just p, head = Nothing}
    OnlyHead p -> PathsKey {base = Nothing, head = Just p}
    Both b -> PathsKey {base = Just b.paths.base, head = Just b.paths.head}
  _ -> Nothing

-- | Two Other changes in modules, the same but for the module.
sameOther :: Other -> Other -> Bool
sameOther a b = case (a, b) of
  (InModule x, InModule y) -> x.found == y.found
  _ -> False
