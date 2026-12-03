{-# LANGUAGE StrictData #-}

-- | The semantic diff (SPEC §4.6): which declarations a change touches,
-- and how. Pure. See Note [Semantic diff].
module HaskellReviewer.Core.SemanticDiff
  ( -- * Input
    ModulePair (..),
    PairSides (..),
    ModuleSide (..),
    SideContent (..),
    ParsedSide (..),

    -- * Output
    Changes (..),
    Entry (..),
    ChangedEntry (..),
    Change (..),
    DocsAlso (..),
    DeclRef (..),
    UnitKind (..),
    kindRank,
    FormKey (..),
    StrategyKey (..),
    Notice (..),
    SharedKey (..),

    -- * Operations
    semanticDiff,
    forceChanges,
  )
where

import Data.List (sortOn)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import HaskellReviewer.Core.Decls (Extent (..), Part (..))
import HaskellReviewer.Core.ModuleModel (ParsedModule)
import HaskellReviewer.Core.Modules (ModuleId)
import HaskellReviewer.Core.Names (DeclId, forceDeclId, renderDeclId)
import HaskellReviewer.Core.Parser (ParseSettings)
import HaskellReviewer.Core.RelPath (RelPath)
import HaskellReviewer.Core.SemanticDiff.Units
  ( Change (..),
    DocsAlso (..),
    FormKey (..),
    SideSource (..),
    StrategyKey (..),
    Unit (..),
    UnitKind (..),
    compareUnits,
    kindRank,
    moduleUnits,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.SourceText (sourceLines)
import HaskellReviewer.Core.Span (Line, Span (..))

{- Note [Semantic diff]

The Changes view (SPEC §4.6) lists the declarations a change touches,
each with one class. This module finds them from the parsed modules of
both sides. It uses no line diff.

Units ("HaskellReviewer.Core.SemanticDiff.Units"): top-level
declarations, class methods, instances and top-level type or data
instances. An instance is written, a standalone deriving, or one class
of a deriving clause. A class unit is the class minus its methods, cut
down to tokens: blank lines between methods are no one's, comments
there are the class's.
Constructors, fields, associated types and associated instances belong
to their parent. Splices are not units.

Matching is per module, by DeclId (instances by their key, D-20). Keys
drop qualifiers, so two instances can share one (two classes of the
same name from different modules). Units with the same id pair in
source order. If such a key gives an entry, a SharedKeys notice says
so. A unit left on one side is Added or Removed. Only the id counts:
a value that becomes a class method pairs with it, and the two compare
as any pair.

'compareUnits' takes the first step that fits:

1. Each extent part has the same text and the instance form is the
   same: untouched. If the parse settings differ (CPP flags,
   extensions), the tokens must be the same too, kind and text: an
   extension can make a name a keyword (D-380 (c)).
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

A module pair with a side not parsed gives no entries. A module on one
side only gives Added or Removed for each unit.

Order: module, unit kind ('kindRank'), first line, rendered id. A
Removed entry sorts by its base side, the others by their head side.
Notices sort by module and id. Each module is in the input once; then
the input order doesn't change the result.
-}

-- * Input

-- | One module, on the sides it is on. A 'ModuleId' appears once in the
-- input.
data ModulePair = ModulePair
  { module_ :: ModuleId,
    sides :: PairSides
  }

-- | Which sides have the module.
data PairSides
  = BaseOnly ModuleSide
  | HeadOnly ModuleSide
  | BothSides (Pair ModuleSide)

-- | A module on one side.
data ModuleSide = ModuleSide
  { path :: RelPath,
    settings :: ParseSettings,
    content :: SideContent
  }

-- | Did it parse?
data SideContent
  = SideParsed ParsedSide
  | -- | Text only (SPEC §3.1).
    SideNotParsed

-- | A parsed module and its text.
data ParsedSide = ParsedSide
  { text :: Text,
    parsed :: ParsedModule
  }

-- * Output

-- | What the change touches, in order. See Note [Semantic diff].
data Changes = Changes
  { entries :: [Entry],
    notices :: [Notice]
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
    change :: Change
  }
  deriving (Eq, Show)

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
newtype Notice = SharedKeys SharedKey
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

-- * Operations

-- | The semantic diff of some modules. See Note [Semantic diff].
semanticDiff :: [ModulePair] -> Changes
semanticDiff pairs =
  Changes
    { entries = sortOn entryKey (concatMap (.entries) results),
      notices = sortOn noticeKey (concatMap (.notices) results)
    }
  where
    results = map diffModule pairs
    entryKey e =
      let r = mainRef e
       in (r.module_, kindRank r.kind, firstLine r.extent, renderDeclId r.id)
    noticeKey (SharedKeys k) = (k.module_, renderDeclId k.id)

-- | Force the whole result, so no thunk is shared with other threads
-- (Q-RTS-BLACKHOLE).
forceChanges :: Changes -> ()
forceChanges c = each entry c.entries `seq` each notice c.notices
  where
    entry = \case
      Added r -> declRef r
      Removed r -> declRef r
      Changed e -> declRef e.base `seq` declRef e.head `seq` change e.change
    change = \case
      SignatureChanged d -> d `seq` ()
      BodyChanged d -> d `seq` ()
      DocsChanged -> ()
      FormattingOnly -> ()
    declRef r =
      r.module_ `seq`
        r.path `seq`
          forceDeclId r.id `seq`
            kind r.kind `seq`
              each (\(p :: Part) -> p `seq` ()) (NonEmpty.toList r.extent.parts)
    kind = \case
      InstanceUnit f -> form f
      _ -> ()
    form = \case
      WrittenForm -> ()
      StandaloneForm k -> strategy k
      ClauseForm k -> strategy k
    strategy = \case
      ViaKey ts -> each (`seq` ()) ts
      _ -> ()
    notice (SharedKeys k) =
      k.module_ `seq` forceDeclId k.id `seq` k.count.head `seq` k.count.base `seq` ()

-- * Internal

-- | The ref an entry sorts by: base for Removed, else head.
mainRef :: Entry -> DeclRef
mainRef = \case
  Added r -> r
  Removed r -> r
  Changed c -> c.head

firstLine :: Extent -> Line
firstLine e = (NonEmpty.head e.parts).span.startLine

-- | Entries and notices of one module.
data ModuleDiff = ModuleDiff
  { entries :: [Entry],
    notices :: [Notice]
  }

noDiff :: ModuleDiff
noDiff = ModuleDiff {entries = [], notices = []}

diffModule :: ModulePair -> ModuleDiff
diffModule mp = case mp.sides of
  BaseOnly s -> oneSide Removed s
  HeadOnly s -> oneSide Added s
  BothSides p -> case (p.base.content, p.head.content) of
    (SideParsed b, SideParsed h) ->
      matchModule mp.module_ p Pair {base = source p.base b, head = source p.head h}
    _ -> noDiff
  where
    oneSide mk s = case s.content of
      SideParsed ps ->
        ModuleDiff
          { entries = [mk (ref mp.module_ s u) | u <- moduleUnits (source s ps)],
            notices = []
          }
      SideNotParsed -> noDiff

source :: ModuleSide -> ParsedSide -> SideSource
source s p =
  SideSource {lines = sourceLines p.text, parsed = p.parsed, settings = s.settings}

ref :: ModuleId -> ModuleSide -> Unit -> DeclRef
ref m s u =
  DeclRef {module_ = m, path = s.path, id = u.id, kind = u.kind, extent = u.extent}

-- | Pair the units of a module by id, in order, and compare the pairs.
matchModule :: ModuleId -> Pair ModuleSide -> Pair SideSource -> ModuleDiff
matchModule m sides src =
  ModuleDiff
    { entries = concatMap (.entries) perKey,
      notices = concatMap (.notices) perKey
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
      let changed =
            catMaybes (zipWith changedEntry bs hs)
          removed = [Removed (ref m sides.base u) | u <- drop (length hs) bs]
          added = [Added (ref m sides.head u) | u <- drop (length bs) hs]
          es = changed <> removed <> added
          shared =
            SharedKey
              { module_ = m,
                id = k,
                count = Pair {head = length hs, base = length bs}
              }
       in ModuleDiff
            { entries = es,
              notices =
                [SharedKeys shared | length bs > 1 || length hs > 1, not (null es)]
            }
    changedEntry b h =
      fmap
        ( \c ->
            Changed
              ChangedEntry
                { base = ref m sides.base b,
                  head = ref m sides.head h,
                  change = c
                }
        )
        (compareUnits src.base src.head b h)

-- | Units by id, each list in source order.
byId :: [Unit] -> Map DeclId [Unit]
byId us = Map.map reverse (Map.fromListWith (<>) [(u.id, [u]) | u <- us])

each :: (a -> ()) -> [a] -> ()
each f = foldr (\x r -> f x `seq` r) ()
