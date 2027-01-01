{-# LANGUAGE StrictData #-}

-- | The semantic diff (SPEC §4.6): which declarations a change touches,
-- and how. Pure. See Note [Semantic diff].
module HaskellReviewer.Core.SemanticDiff
  ( -- * Input
    ModulePair (..),
    PairSides (..),
    OnBoth (..),
    TextDiff (..),
    ModuleSide (..),
    SideContent (..),
    ParsedSide (..),

    -- * Output
    Changes (..),
    Entry (..),
    entryRefs,
    ChangedEntry (..),
    Link (..),
    isMoved,
    isRenamed,
    EntryChange (..),
    Change (..),
    DocsAlso (..),
    DeclRef (..),
    UnitKind (..),
    kindRank,
    FormKey (..),
    FamFlavour (..),
    StrategyKey (..),
    Notice (..),
    SharedKey (..),
    SkippedKind (..),
    ModuleMove (..),
    Other (..),
    ModuleOther (..),
    OtherFound (..),
    BothOther (..),
    BothFound (..),
    NotParsedOn (..),
    AreaChange (..),
    SideLine (..),
    Area (..),
    SettingsGroup (..),
    SettingsOwner (..),
    ComponentRef (..),

    -- * Operations
    semanticDiff,
    forceChanges,

    -- * Stages
    Matched,
    matchModules,
    forceMatched,
    EntryList (..),
    linkMatched,
    forceEntryList,
    touchedModules,

    -- * Warm-up
    warmUpSemanticDiff,
  )
where

import Control.Exception (evaluate)
import Data.Containers.ListUtils (nubOrd)
import Data.IntSet qualified as IntSet
import Data.List (sortBy, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing, mapMaybe)
import Data.Ord (comparing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.DeclSimilarity
  ( Candidate (..),
    KindPairing (..),
    Match (..),
    RenameThreshold,
    Score,
    TieKey (..),
    defaultRenameThreshold,
    pairCandidates,
    scoreValue,
  )
import HaskellReviewer.Core.Decls (Extent (..), Part (..))
import HaskellReviewer.Core.LineDiff (LineDiff (..), Whitespace (..), lineDiff)
import HaskellReviewer.Core.ModuleModel (ModuleParse (..))
import HaskellReviewer.Core.Modules (ModuleId (..), renderModuleId)
import HaskellReviewer.Core.Names
  ( DeclId (..),
    InstanceKey (..),
    declName,
    forceDeclId,
    renderDeclId,
  )
import HaskellReviewer.Core.Parser (Parse (..), defaultParseSettings, parseWithFacts)
import HaskellReviewer.Core.Parser.InstanceKey
  ( RenamedHead (..),
    isSym,
    renameKeyNames,
    unqualifiedKey,
  )
import HaskellReviewer.Core.RelPath (RelPath, relPathFromSegments)
import HaskellReviewer.Core.Renames qualified as Renames
import HaskellReviewer.Core.SemanticDiff.Input
  ( ModulePair (..),
    ModuleSide (..),
    OnBoth (..),
    PairSides (..),
    ParsedSide (..),
    SideContent (..),
    TextDiff (..),
  )
import HaskellReviewer.Core.SemanticDiff.Other
  ( Area (..),
    AreaChange (..),
    BothFound (..),
    BothOther (..),
    ComponentRef (..),
    ModuleOther (..),
    NotParsedOn (..),
    Other (..),
    OtherFound (..),
    SettingsGroup (..),
    SettingsOwner (..),
    SideLine (..),
    forceOthers,
    otherChanges,
  )
import HaskellReviewer.Core.SemanticDiff.Units
  ( Change (..),
    DocsAlso (..),
    FamFlavour (..),
    FormKey (..),
    NameMode (..),
    SideSource (..),
    StrategyKey (..),
    Unit (..),
    UnitKind (..),
    compareUnits,
    followedNames,
    kindRank,
    moduleUnits,
    ownNames,
    similarityTokens,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.SourceText (sourceLines)
import HaskellReviewer.Core.Span (Line, Span (..))

{- Note [Semantic diff]

The Changes view (SPEC §4.6) lists the declarations a change touches,
each with one class. This module finds them from the parsed modules of
both sides.

Units ("HaskellReviewer.Core.SemanticDiff.Units"): top-level
declarations, class methods, instances and top-level type or data
instances. An instance is written, a standalone deriving, or one class
of a deriving clause. A class unit is the class minus its methods, cut
down to tokens: blank lines between methods are no one's, comments
there are the class's.
Constructors, fields, associated types and associated instances belong
to their parent. Splices are not units.

Matching is per module, by DeclId (instances by their key, D-20).
Keys keep the class's module when written qualified (D-407), so two
instances share one only in a few cases: kind applications
(@Proxy \@Bool a@ and @Proxy \@Int a@), an alias several imports
share, or broken code. Units with the same id pair in source order.
Only the id counts: a value that becomes a class method pairs with
it, and the two compare as any pair. If a key held by more than one
unit gives an entry, a SharedKeys notice says so. A unit left goes to
the moves and renames (Note [Moves and renames]); what is left there
is Added or Removed.

'compareUnits' takes the first step that fits:

1. Each extent part has the same text and the instance form is the
   same: untouched. If the parse settings differ (CPP flags,
   extensions, a package CPP asked for: 'sameParse'), the tokens must
   be the same too, kind and text: an extension can make a name a
   keyword (D-380 (c)).
2. Instances: the tokens differ, but are the same once the variables
   are renamed: untouched (D-380 (b), D-381). The names come from the
   instance line (before @where@) and apply to the whole head
   (associated instances, instance signatures, a via type). It also
   renames value-level names there that equal a variable (a field of an
   associated data instance, a method in an instance signature): very
   rare. A deriving clause's variables are the type's, so its instances
   are never renamed. The body is as written, so a body that names a type variable
   (ScopedTypeVariables) still differs. A whitespace edit made with the
   renaming goes with it.
3. The instance form, the head tokens (no comments, no Haddock;
   renamed as above) or the WARNING/DEPRECATED pragma differ:
   Signature changed.
4. Body tokens or another pragma differ: Body changed.
5. Haddock differs: Docs changed.
6. Else: Formatting only (whitespace, plain comments, text CPP leaves
   out inside a part).

Docs-also goes with 3 and 4. Token streams are lazy: when the texts
and the form are the same (and the settings too), none is built.

A module pair with a side not parsed gives no entries. The units of a
module on one side only go to the moves and renames too.

Entries use no line diff. Other changes do: the caller's, in the input
(Note [Other changes] in "HaskellReviewer.Core.SemanticDiff.Other").

Order: module, unit kind ('kindRank'), first line, rendered id. A
Removed entry sorts by its base side, the others by their head side.
Notices: shared keys (by module and id), then skipped rename kinds
(by kind), then module moves (by base and head module). Each module is
in the input once; then the input order doesn't change the result.
-}

-- * Output

-- | What the change touches, in order. See Note [Semantic diff].
data Changes = Changes
  { entries :: [Entry],
    notices :: [Notice],
    -- | See Note [Other changes] in "HaskellReviewer.Core.SemanticDiff.Other".
    others :: [Other]
  }
  deriving (Eq, Show)

-- | One touched unit.
data Entry
  = Added DeclRef
  | Removed DeclRef
  | Changed ChangedEntry
  deriving (Eq, Show)

-- | A unit on both sides, and how it changed.
data ChangedEntry = ChangedEntry
  { base :: DeclRef,
    head :: DeclRef,
    change :: EntryChange,
    link :: Link
  }
  deriving (Eq, Show)

-- | How a pair changed.
data EntryChange
  = -- | As 'compareUnits' said.
    Compared Change
  | -- | A moved or renamed pair, the same but for formatting (and its
    -- own name): G4's group. See Note [Moves and renames].
    MovedOrRenamedOnly
  deriving (Eq, Show)

-- | How the two sides were paired.
data Link
  = -- | By id (instances: by key).
    ByKey
  | -- | By the similarity pass, with its score.
    Inferred Score
  | -- | An instance whose key names renamed types or classes: the
    -- renames it follows, in key order. See Note [Moves and renames].
    FollowsRenames (NonEmpty (Pair DeclRef))
  deriving (Eq, Show)

-- | An entry's ref on each side: one for added and removed.
entryRefs :: Entry -> Pair (Maybe DeclRef)
entryRefs = \case
  Added r -> Pair {base = Nothing, head = Just r}
  Removed r -> Pair {base = Just r, head = Nothing}
  Changed c -> Pair {base = Just c.base, head = Just c.head}

-- | Now in another module.
isMoved :: ChangedEntry -> Bool
isMoved e = e.base.module_ /= e.head.module_

-- | Now with another id. Instance keys compare without modules: a pair
-- made by them is not a rename (Note [Moves and renames]).
isRenamed :: ChangedEntry -> Bool
isRenamed e = unqualifiedId e.base.id /= unqualifiedId e.head.id

-- | An instance key without modules; other ids as they are.
unqualifiedId :: DeclId -> DeclId
unqualifiedId = \case
  Inst k -> Inst (unqualifiedKey k)
  i -> i

-- | A unit on one side.
data DeclRef = DeclRef
  { module_ :: ModuleId,
    path :: RelPath,
    id :: DeclId,
    kind :: UnitKind,
    extent :: Extent
  }
  deriving (Eq, Show)

-- | Something the view says above the list.
data Notice
  = SharedKeys SharedKey
  | -- | Too many removed and added units of a kind: no renames looked
    -- for.
    RenamesSkipped SkippedKind
  | -- | A whole module moved. Its entries are here, not in the list.
    ModuleMoved ModuleMove
  deriving (Eq, Show)

-- | Several units of one module side share a key, so they were paired
-- in order.
data SharedKey = SharedKey
  { module_ :: ModuleId,
    id :: DeclId,
    -- | How many on each side.
    count :: Pair Int
  }
  deriving (Eq, Show)

-- | A unit kind the rename pass skipped.
data SkippedKind = SkippedKind
  { kind :: UnitKind,
    -- | How many removed (base) and added (head).
    count :: Pair Int
  }
  deriving (Eq, Show)

-- | A module gone on head whose units all moved, unchanged, to one
-- module new on head.
data ModuleMove = ModuleMove
  { base :: ModuleId,
    head :: ModuleId,
    -- | All moved or renamed only, same ids.
    entries :: NonEmpty ChangedEntry
  }
  deriving (Eq, Show)

-- * Operations

-- | The semantic diff of some modules, with the changes of the file
-- pairing (for Other changes). See Note [Semantic diff] and Note [Moves
-- and renames]. The stages below, one after the other.
semanticDiff :: RenameThreshold -> [ModulePair] -> [Renames.Change] -> Changes
semanticDiff t pairs fileChanges =
  Changes
    { entries = l.entries,
      notices = l.notices,
      others = otherChanges (touchedModules l) pairs fileChanges
    }
  where
    l = linkMatched t (matchModules pairs)

-- | Force the whole result, so no thunk is shared with other threads
-- (Q-RTS-BLACKHOLE).
forceChanges :: Changes -> ()
forceChanges c =
  forceEntryList EntryList {entries = c.entries, notices = c.notices} `seq`
    forceOthers c.others

-- * Stages

-- | What the per-module matching gives: the pairs matched by id, each
-- compared, and the units left on one side. Opaque: only
-- 'linkMatched' reads it.
newtype Matched = Matched [ModuleDiff]

-- | Match each module's units by id and compare the pairs (Note
-- [Semantic diff]).
matchModules :: [ModulePair] -> Matched
matchModules = Matched . map diffModule

-- | Force the matching: its entries and notices, and the refs left.
-- For timing the stages: no other thread reads it.
forceMatched :: Matched -> ()
forceMatched (Matched rs) = each one rs
  where
    one r =
      each forceEntry r.entries `seq`
        each forceNotice r.notices `seq`
          each (\u -> forceDeclRef u.ref) r.pools.base `seq`
            each (\u -> forceDeclRef u.ref) r.pools.head `seq`
              Map.size r.oneSided.base `seq`
                Map.size r.oneSided.head `seq`
                  ()

-- | The entries and notices, in order.
data EntryList = EntryList
  { entries :: [Entry],
    notices :: [Notice]
  }

-- | Moves and renames over the units left, then module moves, then
-- the order (Note [Moves and renames]).
linkMatched :: RenameThreshold -> Matched -> EntryList
linkMatched t (Matched results) =
  EntryList
    { entries = entries,
      notices =
        sortBy noticeOrder $
          filter (not . replacedNotice) (concatMap (.notices) results)
            <> renamed.notices
            <> follows.pass.notices
            <> map ModuleMoved moves.moved
    }
  where
    entries =
      sortOn entryKey $
        concatMap (.entries) results
          <> loose.entries
          <> [Changed l.entry | l <- kept]
          <> [Removed p.ref | p <- follows.pass.left.base]
          <> [Added p.ref | p <- follows.pass.left.head]
    pools =
      Pair
        { base = numbered (concatMap (.pools.base) results),
          head = numbered (concatMap (.pools.head) results)
        }
    numbered us =
      zipWith
        (\i u -> Pooled {ref = u.ref, unit = u.unit, source = u.source, slot = i})
        [0 ..]
        (sortOn (\u -> refKey u.ref) us)
    byKey = keyMoves pools
    loose = unqualifiedPairs byKey.left
    renamed = renamePass t loose.left
    follows = followRenames sharedKeys (renames renamed.links) renamed.left
    sharedKeys =
      Map.fromList
        [ (NoticeKey {module_ = k.module_, id = k.id}, k)
        | r <- results,
          SharedKeys k <- r.notices
        ]
    replacedNotice = \case
      SharedKeys k ->
        Set.member NoticeKey {module_ = k.module_, id = k.id} follows.replaced
      _ -> False
    oneSided =
      Pair
        { base = Map.unions [r.oneSided.base | r <- results],
          head = Map.unions [r.oneSided.head | r <- results]
        }
    moves = moduleMoves oneSided (byKey.links <> renamed.links <> follows.pass.links)
    kept = moves.kept

-- | Force the entries and notices (Q-RTS-BLACKHOLE).
forceEntryList :: EntryList -> ()
forceEntryList l = each forceEntry l.entries `seq` each forceNotice l.notices

-- | The modules with an entry, on either side: Other changes need
-- them.
touchedModules :: EntryList -> Set ModuleId
touchedModules l =
  Set.fromList $
    concat
      [ case e of
          Added r -> [r.module_]
          Removed r -> [r.module_]
          Changed c -> [c.base.module_, c.head.module_]
      | e <- l.entries
      ]

-- * Internal

{- Note [Moves and renames]

SPEC §4.6, §4.6.1, D-380, D-382. Units left on one side after the
per-module matching go to two pools, removed (base) and added (head),
sorted by their entry key, so the input order doesn't matter. Then:

1. Moves by key: an id (instances: key) removed once and added once
   over the whole diff, in two modules. Compared as written. Then
   instances left in a module also pair when their keys are equal
   without modules, same kind rank, exactly one on each side
   ('unqualifiedPairs', D-407). An import edit (a new alias target,
   @S.ToSchema@ written @ToSchema@) changes the key but not the
   instance. Such a pair is compared as a by-id pair, and is not
   renamed ('isRenamed' compares keys without modules). It comes after
   the moves, so an exact move to another module wins.
2. Renames, per unit kind (no instances or family instances): the
   similarity pass of "HaskellReviewer.Core.DeclSimilarity". Over the
   cap: a RenamesSkipped notice. A pair with two ids compares with each
   own name as a placeholder: a code token equal to it (a qualified
   M.go matches either side's name, see 'lookupName'), and the name as
   a whole word in comments and Haddock ('replaceOwnName'). String and
   char literals (also quasiquote bodies) stay as written: a message
   that names the function and changes with it is a body change, and
   in a WARNING or DEPRECATED pragma a signature change (human,
   2026-12-03).
   It skips the text step, so it is never untouched: its 'compared' is
   always Just (formatting only at least). A local name spelled like
   the own name (a shadowing binding) becomes the placeholder too. A
   pair with the same id (an ambiguous move) compares as written. The
   link says Inferred, with the score. A renamed type's constructor
   with the type's own name (data Foo = Foo ... to data Bar = Bar ...)
   is part of the rename: like any rename of an exported name, it is
   an API change, and Affected lists the old name's users. Instances
   are not in this pass: they follow their types (step 3).
3. Instances follow renamed types and classes (D-383):
   - the renames: step 2's pairs of types or classes with two names.
     Left out: an old name renamed more than once, a new name reached
     from two old ones (names match by spelling, so both are
     ambiguous), and an operator renamed to a plain name or back (keys
     print them in other places). A file in several components renames
     once per module: such copies (same names, same path, id, kind and
     extent on each side, other modules) count as one rename, the
     first;
   - a removed instance or family instance whose key names an old name
     (the class, the family or in the head) gets a new key, the names
     replaced ('renameKeyNames', Note [Renamed keys]). A class or family
     with a module is never renamed: it isn't ours;
   - in its module, it pairs with an added unit of the same kind rank
     and that key, in order (shared keys pair as by-id matching does).
     A shared-key notice of the old or the new key there is replaced
     by one on the new key, with both counts, when the group holds
     every unit it counts;
   - left over: a new key removed once and added once over the whole
     diff pairs too (the type moved and was renamed). Copies of a file
     in several components count once and pair in order;
   - still left: a new key and an added key equal without modules,
     one of each over the whole diff, pair too (a qualified @P.Qux@
     elsewhere is now @Q.Quux@, D-407). Copies count once, as above;
   - one to one, in pool order;
   - compared with each old name (base) and its new name (head) as one
     placeholder, as in step 2, the via type too. Names match by
     spelling, whatever the namespace: a constructor spelled like the
     type gets the placeholder too;
   - the link is FollowsRenames, with the type or class pairs.
4. Module moves: a module only on base and one only on head, both
   parsed, with every unit of each in a pair between the two, same
   ids, each untouched ('compareUnits' says no change; moved by key or
   inferred). That's one ModuleMoved notice holding the entries, which
   leave the list.
5. What is left: Removed and Added.

A linked pair that compares untouched or formatting only is
MovedOrRenamedOnly (G4): moving or renaming is the change. Any other
class stays, so a move never hides a signature change.
-}

-- | The ref an entry sorts by: base for Removed, else head.
mainRef :: Entry -> DeclRef
mainRef = \case
  Added r -> r
  Removed r -> r
  Changed c -> c.head

-- | Module, unit kind, first line, id.
entryKey :: Entry -> (ModuleId, Int, Line, Text)
entryKey = refKey . mainRef

-- | How a ref sorts.
refKey :: DeclRef -> (ModuleId, Int, Line, Text)
refKey r = (r.module_, kindRank r.kind, firstLine r.extent, renderDeclId r.id)

-- | Shared keys, then skipped kinds, then module moves.
noticeOrder :: Notice -> Notice -> Ordering
noticeOrder a b = comparing rank a b <> same a b
  where
    rank :: Notice -> Int
    rank = \case
      SharedKeys _ -> 0
      RenamesSkipped _ -> 1
      ModuleMoved _ -> 2
    same x y = case (x, y) of
      (SharedKeys k, SharedKeys l) ->
        comparing (\s -> (s.module_, renderDeclId s.id)) k l
      (RenamesSkipped k, RenamesSkipped l) -> comparing (\s -> kindRank s.kind) k l
      (ModuleMoved m, ModuleMoved n) -> comparing (\s -> (s.base, s.head)) m n
      _ -> EQ

firstLine :: Extent -> Line
firstLine e = (NonEmpty.head e.parts).span.startLine

-- | A unit on one side only, after the per-module matching.
data SideUnit = SideUnit
  { ref :: DeclRef,
    unit :: Unit,
    source :: SideSource
  }

-- | A unit in a pool: a 'SideUnit' and its place in the sorted pool.
data Pooled = Pooled
  { ref :: DeclRef,
    unit :: Unit,
    source :: SideSource,
    slot :: Int
  }

-- | A pair made across modules or names, and what 'compareUnits' said
-- (for module moves: only untouched units count).
data Linked = Linked
  { entry :: ChangedEntry,
    compared :: Maybe Change
  }

-- | What one module gives.
data ModuleDiff = ModuleDiff
  { entries :: [Entry],
    notices :: [Notice],
    pools :: Pair [SideUnit],
    -- | Its unit count, if it is on one side only and parsed.
    oneSided :: Pair (Map ModuleId Int)
  }

noDiff :: ModuleDiff
noDiff =
  ModuleDiff
    { entries = [],
      notices = [],
      pools = Pair {base = [], head = []},
      oneSided = Pair {base = Map.empty, head = Map.empty}
    }

-- | The pairs a pass made, its notices, and the units it left.
data Pass = Pass
  { links :: [Linked],
    notices :: [Notice],
    left :: Pair [Pooled]
  }

-- | Module moves, and the pairs that are not in one.
data ModuleMoves = ModuleMoves
  { moved :: [ModuleMove],
    kept :: [Linked]
  }

diffModule :: ModulePair -> ModuleDiff
diffModule mp = case mp.sides of
  BaseOnly s -> case oneSide s of
    Just us ->
      noDiff
        { pools = Pair {base = us, head = []},
          oneSided = Pair {base = Map.singleton mp.module_ (length us), head = Map.empty}
        }
    Nothing -> noDiff
  HeadOnly s -> case oneSide s of
    Just us ->
      noDiff
        { pools = Pair {base = [], head = us},
          oneSided = Pair {base = Map.empty, head = Map.singleton mp.module_ (length us)}
        }
    Nothing -> noDiff
  BothSides o ->
    let p = o.sides
     in case (p.base.content, p.head.content) of
          (SideParsed b, SideParsed h) ->
            matchModule mp.module_ p Pair {base = source p.base b, head = source p.head h}
          _ -> noDiff
  where
    -- The units of a module on one side, if it parsed.
    oneSide s = case s.content of
      SideParsed ps ->
        let src = source s ps
         in Just (map (sideUnit mp.module_ s src) (moduleUnits src))
      SideNotParsed -> Nothing

source :: ModuleSide -> ParsedSide -> SideSource
source s p =
  SideSource
    { lines = sourceLines p.text,
      parsed = p.parsed,
      settings = s.settings,
      used = p.used
    }

ref :: ModuleId -> ModuleSide -> Unit -> DeclRef
ref m s u =
  DeclRef {module_ = m, path = s.path, id = u.id, kind = u.kind, extent = u.extent}

sideUnit :: ModuleId -> ModuleSide -> SideSource -> Unit -> SideUnit
sideUnit m s src u = SideUnit {ref = ref m s u, unit = u, source = src}

-- | Pair the units of a module by id, in order, and compare the pairs.
-- Units left go to the pools.
matchModule :: ModuleId -> Pair ModuleSide -> Pair SideSource -> ModuleDiff
matchModule m sides src =
  noDiff
    { entries = concatMap (.entries) perKey,
      notices = concatMap (.notices) perKey,
      pools =
        Pair
          { base = concatMap (.pools.base) perKey,
            head = concatMap (.pools.head) perKey
          }
    }
  where
    baseUnits = byId (moduleUnits src.base)
    headUnits = byId (moduleUnits src.head)
    perKey =
      [ keyDiff k (units k baseUnits) (units k headUnits)
      | k <- Map.keys (Map.union baseUnits headUnits)
      ]
    units = Map.findWithDefault []
    keyDiff k bs hs =
      let changed = catMaybes (zipWith changedEntry bs hs)
          removed = [sideUnit m sides.base src.base u | u <- drop (length hs) bs]
          added = [sideUnit m sides.head src.head u | u <- drop (length bs) hs]
          shared =
            SharedKey
              { module_ = m,
                id = k,
                count = Pair {head = length hs, base = length bs}
              }
          touched = not (null changed && null removed && null added)
       in noDiff
            { entries = changed,
              notices = [SharedKeys shared | length bs > 1 || length hs > 1, touched],
              pools = Pair {base = removed, head = added}
            }
    changedEntry b h =
      fmap
        ( \c ->
            Changed
              ChangedEntry
                { base = ref m sides.base b,
                  head = ref m sides.head h,
                  change = Compared c,
                  link = ByKey
                }
        )
        (compareUnits AsWritten src.base src.head b h)

-- | What 'unqualifiedPairs' gives: the entries of its pairs, and the
-- units left.
data Loose = Loose
  { entries :: [Entry],
    left :: Pair [Pooled]
  }

-- | Step 1 of Note [Moves and renames], second half: instances left in
-- a module also pair when their keys are equal without modules, same
-- kind rank, exactly one on each side. So an import edit that changes
-- a key doesn't give a removed and an added instance (D-407). Compared
-- as by-id pairs: no entry if untouched.
unqualifiedPairs :: Pair [Pooled] -> Loose
unqualifiedPairs pools =
  Loose
    { entries = mapMaybe entry found,
      left =
        Pair
          { base = [p | p <- pools.base, not (IntSet.member p.slot usedB)],
            head = [p | p <- pools.head, not (IntSet.member p.slot usedH)]
          }
    }
  where
    found =
      [ (b, h)
      | (k, [b]) <- Map.toList (groups pools.base),
        Just [h] <- [Map.lookup k (groups pools.head)]
      ]
    groups ps = Map.fromListWith (flip (<>)) [(k, [p]) | p <- ps, Just k <- [looseKey p]]
    looseKey p = case p.ref.id of
      Inst k
        | isInstanceKind p.ref.kind ->
            Just (p.ref.module_, kindRank p.ref.kind, unqualifiedKey k)
      _ -> Nothing
    usedB = IntSet.fromList [b.slot | (b, _) <- found]
    usedH = IntSet.fromList [h.slot | (_, h) <- found]
    entry (b, h) =
      fmap
        ( \c ->
            Changed
              ChangedEntry {base = b.ref, head = h.ref, change = Compared c, link = ByKey}
        )
        (compareUnits AsWritten b.source h.source b.unit h.unit)

-- | Units by id, each list in source order.
byId :: [Unit] -> Map DeclId [Unit]
byId us = Map.map reverse (Map.fromListWith (<>) [(u.id, [u]) | u <- us])

-- | Compare a pair made across modules or names. Untouched or
-- formatting only: moved or renamed only.
linkPair :: NameMode -> Link -> Pooled -> Pooled -> Linked
linkPair mode l b h =
  Linked
    { entry =
        ChangedEntry
          { base = b.ref,
            head = h.ref,
            change = case compared of
              Nothing -> MovedOrRenamedOnly
              Just FormattingOnly -> MovedOrRenamedOnly
              Just c -> Compared c,
            link = l
          },
      compared = compared
    }
  where
    compared = compareUnits mode b.source h.source b.unit h.unit

-- | Step 1 of Note [Moves and renames]: an id removed once and added
-- once, in two modules.
keyMoves :: Pair [Pooled] -> Pass
keyMoves pools =
  Pass
    { links = [linkPair AsWritten ByKey b h | (b, h) <- found],
      notices = [],
      left =
        Pair
          { base = [p | p <- pools.base, not (IntSet.member p.slot usedB)],
            head = [p | p <- pools.head, not (IntSet.member p.slot usedH)]
          }
    }
  where
    ids ps = Map.fromListWith (flip (<>)) [(p.ref.id, [p]) | p <- ps]
    removed = ids pools.base
    added = ids pools.head
    found =
      [ (b, h)
      | (i, [b]) <- Map.toList removed,
        Just [h] <- [Map.lookup i added],
        b.ref.module_ /= h.ref.module_
      ]
    usedB = IntSet.fromList [b.slot | (b, _) <- found]
    usedH = IntSet.fromList [h.slot | (_, h) <- found]

-- | Step 2 of Note [Moves and renames]: the similarity pass, per kind.
renamePass :: RenameThreshold -> Pair [Pooled] -> Pass
renamePass t pools =
  Pass
    { links = map linkMatch matches,
      notices = [RenamesSkipped k | Left k <- perKind],
      left =
        Pair
          { base = [p | p <- pools.base, not (IntSet.member p.slot usedB)],
            head = [p | p <- pools.head, not (IntSet.member p.slot usedH)]
          }
    }
  where
    -- Units pair only within one kind. The kinds left (types, classes,
    -- methods, pattern synonyms, values) carry nothing else, so the
    -- rank names the kind. Only kinds with a removed unit can pair.
    kinds =
      Set.toAscList (Set.fromList [kindRank p.ref.kind | p <- pools.base, renamable p])
    renamable p = case p.ref.kind of
      InstanceUnit _ -> False
      FamInstUnit _ -> False
      _ -> True
    ofKind k ps = [p | p <- ps, renamable p, kindRank p.ref.kind == k]
    perKind = [kindPass (ofKind k pools.base) (ofKind k pools.head) | k <- kinds]
    kindPass rs as = case (rs, as) of
      (r : _, _ : _) -> case pairCandidates t (map candidate rs) (map candidate as) of
        OverCap ->
          Left
            SkippedKind
              { kind = r.ref.kind,
                count = Pair {base = length rs, head = length as}
              }
        Matches ms -> Right ms
      _ -> Right []
    matches = concat [ms | Right ms <- perKind]
    candidate p =
      Candidate
        { item = p,
          tie =
            TieKey
              { module_ = renderModuleId p.ref.module_,
                id = renderDeclId p.ref.id
              },
          tokens = similarityTokens p.source p.unit
        }
    linkMatch m =
      let mode
            | m.base.ref.id == m.head.ref.id = AsWritten
            | otherwise = ownNames Pair {base = m.base.ref.id, head = m.head.ref.id}
       in linkPair mode (Inferred m.score) m.base m.head
    usedB = IntSet.fromList [m.base.slot | m <- matches]
    usedH = IntSet.fromList [m.head.slot | m <- matches]

-- | The renamed types and classes, by old name. Instances follow them.
-- See Note [Moves and renames].
type Renames = Map Text Rename

-- | One rename of a type or class. The names are those of the refs'
-- ids, kept here so they aren't a Maybe.
data Rename = Rename
  { old :: Text,
    new :: Text,
    refs :: Pair DeclRef
  }

-- | The renames of types and classes the rename pass made, minus the
-- ones left out (Note [Moves and renames], step 3).
renames :: [Linked] -> Renames
renames links = Map.filter (\r -> Map.lookup r.new newCount == Just 1) once
  where
    once = Map.mapMaybe one (Map.fromListWith (flip (<>)) found)
    -- Copies (a file in several components) count once: the first.
    one = \case
      r : rs | all (sameRename r) rs -> Just r
      _ -> Nothing
    sameRename a b =
      a.new == b.new
        && copies a.refs.base b.refs.base
        && copies a.refs.head b.refs.head
    newCount = Map.fromListWith (+) [(r.new, 1 :: Int) | r <- Map.elems once]
    found =
      [ (old, [Rename {old = old, new = new, refs = Pair {base = e.base, head = e.head}}])
      | l <- links,
        let e = l.entry,
        typeOrClass e.base.kind,
        Just old <- [declName e.base.id],
        Just new <- [declName e.head.id],
        old /= new,
        isSym old == isSym new
      ]
    typeOrClass = \case
      TypeUnit -> True
      ClassUnit -> True
      _ -> False

-- | An instance whose key names renamed types or classes: the key with
-- the new names, and the renames, in key order.
data Followed = Followed
  { unit :: Pooled,
    key :: DeclId,
    follows :: NonEmpty Rename
  }

-- | What step 3 gives.
data FollowPass = FollowPass
  { pass :: Pass,
    -- | The shared-key notices its own notices replace.
    replaced :: Set NoticeKey
  }

-- | Which shared-key notice.
data NoticeKey = NoticeKey
  { module_ :: ModuleId,
    id :: DeclId
  }
  deriving (Eq, Ord)

-- | Followed instances and added units with the same new key, in one
-- module.
data KeyGroup = KeyGroup
  { module_ :: ModuleId,
    key :: DeclId,
    base :: [Followed],
    head :: [Pooled]
  }

-- | Step 3 of Note [Moves and renames]: instances that follow renamed
-- types and classes. It takes the shared-key notices of the per-module
-- matching, to replace them.
followRenames :: Map NoticeKey SharedKey -> Renames -> Pair [Pooled] -> FollowPass
followRenames existing rs pools =
  FollowPass
    { pass =
        Pass
          { links = [followLink f h | (f, h) <- found],
            notices =
              [SharedKeys (groupNotice g) | g <- groups, shared g, newKeyFree g],
            left =
              Pair
                { base = [p | p <- pools.base, not (IntSet.member p.slot usedB)],
                  head = [p | p <- pools.head, not (IntSet.member p.slot usedH)]
                }
          },
      replaced =
        Set.fromList
          [ nk
          | g <- groups,
            i <- nubOrd (g.key : [f.unit.ref.id | f <- g.base]),
            let nk = NoticeKey {module_ = g.module_, id = i},
            Just k <- [Map.lookup nk existing],
            covered g k
          ]
    }
  where
    followed = mapMaybe (followKey rs) pools.base
    added = [p | p <- pools.head, isInstanceKind p.ref.kind]
    groups = sameModule followed added
    inGroups = concat [zip g.base g.head | g <- groups]
    groupedB = IntSet.fromList [f.unit.slot | (f, _) <- inGroups]
    groupedH = IntSet.fromList [h.slot | (_, h) <- inGroups]
    across =
      acrossModules
        [f | f <- followed, not (IntSet.member f.unit.slot groupedB)]
        [p | p <- added, not (IntSet.member p.slot groupedH)]
    exact = inGroups <> across
    exactB = IntSet.fromList [f.unit.slot | (f, _) <- exact]
    exactH = IntSet.fromList [h.slot | (_, h) <- exact]
    unqualified =
      unqualifiedFollowed
        [f | f <- followed, not (IntSet.member f.unit.slot exactB)]
        [p | p <- added, not (IntSet.member p.slot exactH)]
    found = exact <> unqualified
    usedB = IntSet.fromList [f.unit.slot | (f, _) <- found]
    usedH = IntSet.fromList [h.slot | (_, h) <- found]
    shared g = length g.base > 1 || length g.head > 1
    -- A notice is replaced only when the group holds every unit it
    -- counts. Else it stays, and the group adds none for its new key.
    covered g k =
      k.count.base == length [() | f <- g.base, f.unit.ref.id == k.id]
        && k.count.head == length [() | h <- g.head, h.ref.id == k.id]
    newKeyFree g =
      let nk = NoticeKey {module_ = g.module_, id = g.key}
       in maybe True (covered g) (Map.lookup nk existing)
    groupNotice g =
      SharedKey
        { module_ = g.module_,
          id = g.key,
          count = Pair {base = length g.base, head = length g.head}
        }

-- | The new key of a removed instance or family instance, if its key
-- names an old name.
followKey :: Renames -> Pooled -> Maybe Followed
followKey rs p = case p.ref.id of
  Inst k | isInstanceKind p.ref.kind -> do
    let newNames = Map.map (\r -> r.new) rs
        -- A class with a module is not one of ours: names match by
        -- spelling, so it would hit a local class of the same name.
        cls = if isNothing k.module_ then Map.lookup k.name newNames else Nothing
        renamedHead = renameKeyNames newNames k.head
        inHead = foldMap (\r -> NonEmpty.toList r.hits) renamedHead
        olds = [k.name | Just _ <- [cls]] <> inHead
    fs <- NonEmpty.nonEmpty (mapMaybe (`Map.lookup` rs) (nubOrd olds))
    let key =
          InstanceKey
            { name = fromMaybe k.name cls,
              module_ = k.module_,
              head = maybe k.head (\r -> r.head) renamedHead
            }
    Just Followed {unit = p, key = Inst key, follows = fs}
  _ -> Nothing

-- | Same module: by kind rank and key. Only groups with both sides.
sameModule :: [Followed] -> [Pooled] -> [KeyGroup]
sameModule fs ps =
  [ KeyGroup {module_ = m, key = k, base = bs, head = hs}
  | ((m, r, k), bs) <- Map.toList (inOrder followedKey fs),
    Just hs <- [Map.lookup (m, r, k) heads]
  ]
  where
    followedKey f = (f.unit.ref.module_, kindRank f.unit.ref.kind, f.key)
    heads = inOrder (\p -> (p.ref.module_, kindRank p.ref.kind, p.ref.id)) ps

-- | Across modules: a new key removed once and added once. Copies (a
-- file in several components) count once: they pair in order, one to
-- one.
acrossModules :: [Followed] -> [Pooled] -> [(Followed, Pooled)]
acrossModules fs ps =
  [ (f, h)
  | (k, f1 : fr) <- Map.toList (inOrder (\f -> (kindRank f.unit.ref.kind, f.key)) fs),
    Just (h1 : hr) <- [Map.lookup k heads],
    all (copies f1.unit.ref . (.unit.ref)) fr,
    all (copies h1.ref . (.ref)) hr,
    (f, h) <- zip (f1 : fr) (h1 : hr)
  ]
  where
    heads = inOrder (\p -> (kindRank p.ref.kind, p.ref.id)) ps

-- | Left after the exact keys: a new key and an added one that are
-- equal without modules, one of each over the whole diff (a type moved
-- and renamed, named qualified elsewhere: @P.Qux@ to @Q.Quux@). Copies
-- of a file in several components count once, as in 'acrossModules'.
unqualifiedFollowed :: [Followed] -> [Pooled] -> [(Followed, Pooled)]
unqualifiedFollowed fs ps =
  [ (f, h)
  | (k, f1 : fr) <- Map.toList (inOrder followedKey fs),
    Just (h1 : hr) <- [Map.lookup k heads],
    all (copies f1.unit.ref . (.unit.ref)) fr,
    all (copies h1.ref . (.ref)) hr,
    (f, h) <- zip (f1 : fr) (h1 : hr)
  ]
  where
    followedKey x = (kindRank x.unit.ref.kind, unqualifiedId x.key)
    heads = inOrder (\p -> (kindRank p.ref.kind, unqualifiedId p.ref.id)) ps

-- | The same unit of a file in another module (another component).
copies :: DeclRef -> DeclRef -> Bool
copies a b =
  a.module_ /= b.module_
    && a.path == b.path
    && a.id == b.id
    && a.kind == b.kind
    && a.extent == b.extent

-- | Group by a key, each group in list order.
inOrder :: (Ord k) => (a -> k) -> [a] -> Map k [a]
inOrder f xs = Map.fromListWith (flip (<>)) [(f x, [x]) | x <- xs]

-- | Link a followed instance and its added unit.
followLink :: Followed -> Pooled -> Linked
followLink f h =
  linkPair
    (followedNames (fmap (\r -> Pair {base = r.old, head = r.new}) f.follows))
    (FollowsRenames (fmap (\r -> r.refs) f.follows))
    f.unit
    h

-- | An instance or a family instance.
isInstanceKind :: UnitKind -> Bool
isInstanceKind = \case
  InstanceUnit _ -> True
  FamInstUnit _ -> True
  _ -> False

-- | Step 4 of Note [Moves and renames]: whole modules moved.
moduleMoves :: Pair (Map ModuleId Int) -> [Linked] -> ModuleMoves
moduleMoves oneSided links =
  ModuleMoves
    { moved = [mv | Right mv <- groups],
      kept = concat [ls | Left ls <- groups]
    }
  where
    byModules =
      Map.fromListWith
        (flip (<>))
        [((l.entry.base.module_, l.entry.head.module_), [l]) | l <- links]
    groups = [check ms ls | (ms, ls) <- Map.toList byModules]
    check (m, n) ls = case NonEmpty.nonEmpty ls of
      Just ne
        | Map.lookup m oneSided.base == Just (length ls),
          Map.lookup n oneSided.head == Just (length ls),
          all unchanged ls ->
            Right
              ModuleMove
                { base = m,
                  head = n,
                  entries = NonEmpty.sortWith (entryKey . Changed) (fmap (.entry) ne)
                }
      _ -> Left ls
    unchanged l = isNothing l.compared && l.entry.base.id == l.entry.head.id

each :: (a -> ()) -> [a] -> ()
each f = foldr (\x r -> f x `seq` r) ()

-- | Force one entry.
forceEntry :: Entry -> ()
forceEntry = \case
  Added r -> forceDeclRef r
  Removed r -> forceDeclRef r
  Changed e -> forceChanged e

forceChanged :: ChangedEntry -> ()
forceChanged e =
  forceDeclRef e.base `seq` forceDeclRef e.head `seq` change e.change `seq` link e.link
  where
    change = \case
      Compared (SignatureChanged d) -> d `seq` ()
      Compared (BodyChanged d) -> d `seq` ()
      Compared DocsChanged -> ()
      Compared FormattingOnly -> ()
      MovedOrRenamedOnly -> ()
    link = \case
      ByKey -> ()
      Inferred s -> scoreValue s `seq` ()
      FollowsRenames rs ->
        each (\r -> forceDeclRef r.base `seq` forceDeclRef r.head) (NonEmpty.toList rs)

forceDeclRef :: DeclRef -> ()
forceDeclRef r =
  r.module_ `seq`
    r.path `seq`
      forceDeclId r.id `seq`
        forceKind r.kind `seq`
          each (\(p :: Part) -> p `seq` ()) (NonEmpty.toList r.extent.parts)

forceKind :: UnitKind -> ()
forceKind = \case
  InstanceUnit f -> form f
  FamInstUnit f -> f `seq` ()
  _ -> ()
  where
    form = \case
      WrittenForm -> ()
      StandaloneForm k -> strategy k
      ClauseForm k -> strategy k
    strategy = \case
      ViaKey ts -> each (`seq` ()) ts
      _ -> ()

forceNotice :: Notice -> ()
forceNotice = \case
  SharedKeys k ->
    k.module_ `seq` forceDeclId k.id `seq` k.count.head `seq` k.count.base `seq` ()
  RenamesSkipped k -> forceKind k.kind `seq` k.count.head `seq` k.count.base `seq` ()
  ModuleMoved m ->
    m.base `seq` m.head `seq` each forceChanged (NonEmpty.toList m.entries)

-- * Warm-up

-- | Run every stage, and Other changes, once on small modules, on one
-- thread, before request threads use the code (Q-RTS-BLACKHOLE). The
-- modules have each class of change, a rename, a module move, a
-- module not parsed and one too slow.
warmUpSemanticDiff :: IO ()
warmUpSemanticDiff = do
  a <- path "A.hs"
  b <- path "B.hs"
  c <- path "C.hs"
  d <- path "D.hs"
  e <- path "E.hs"
  let side p t = case parseWithFacts defaultParseSettings t of
        Parse {result = Parsed pm, used = used} ->
          ModuleSide
            { path = p,
              settings = defaultParseSettings,
              content = SideParsed ParsedSide {text = t, parsed = pm, used = used}
            }
        Parse {result = TextOnly _} ->
          ModuleSide {path = p, settings = defaultParseSettings, content = SideNotParsed}
      one p s = ModulePair {module_ = LooseModule p, sides = s}
      both p ls x y =
        let sides = Pair {base = side p x, head = side p y}
         in one p (BothSides OnBoth {sides = sides, lines = ls})
      diffed x y = TextDiffed (lineDiff KeepWhitespace Pair {base = x, head = y}).runs
      bad = "module D where\nx = (\n"
      pairs =
        [ both a (diffed warmBase warmHead) warmBase warmHead,
          one b (BaseOnly (side b moved)),
          one c (HeadOnly (side c moved)),
          both d TextNotDiffed bad (bad <> "\n"),
          both e TextDiffTooSlow "module E where\n" "module E where\nx = 1\n"
        ]
      files = [Renames.Added b, Renames.Removed c]
      m = matchModules pairs
  _ <- evaluate (forceMatched m)
  let l = linkMatched defaultRenameThreshold m
  _ <- evaluate (forceEntryList l)
  _ <- evaluate (forceOthers (otherChanges (touchedModules l) pairs files))
  _ <- evaluate (forceChanges (semanticDiff defaultRenameThreshold pairs files))
  pure ()
  where
    moved = "module M where\n\nmoved :: Int\nmoved = 1\n"
    -- Fixed, good paths: a bad one is a bug.
    path f =
      maybe (ioError (userError "warmUpSemanticDiff: bad path")) pure $
        relPathFromSegments [f]
    -- The main module, base and head.
    warmBase =
      Text.unlines
        [ "{-# LANGUAGE DeriveFunctor #-}",
          "module A (f, g, h, k, oldName, T (..)) where",
          "",
          "import Data.List (sort)",
          "",
          "-- | Docs.",
          "h :: Int",
          "h = 1",
          "",
          "f :: Int -> Int",
          "f x = x",
          "",
          "g :: Int",
          "g = 1",
          "",
          "k :: Int",
          "k = 1",
          "",
          "oldName :: [Int] -> [Int]",
          "oldName xs = sort (map (+ 1) xs) ++ [1, 2, 3]",
          "",
          "data T = T Int deriving Show",
          "",
          "class C a where",
          "  m :: a -> Int",
          "",
          "instance C T where",
          "  m _ = 1"
        ]

    warmHead =
      Text.unlines
        [ "{-# LANGUAGE DeriveFunctor #-}",
          "module A (f, g, h, k, newName, T (..), C (..)) where",
          "",
          "import Data.List (sort)",
          "import Data.Maybe (fromMaybe)",
          "",
          "-- | Other docs.",
          "h :: Int",
          "h = 1",
          "",
          "f :: Integer -> Int",
          "f x = fromInteger x",
          "",
          "g :: Int",
          "g = 2",
          "",
          "k :: Int",
          "k =  1",
          "",
          "newName :: [Int] -> [Int]",
          "newName xs = sort (map (+ 1) xs) ++ [1, 2, 3]",
          "",
          "data T = T Int deriving (Show, Eq)",
          "",
          "class C a where",
          "  m :: a -> Int",
          "",
          "instance C T where",
          "  m _ = 2"
        ]
