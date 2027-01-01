{-# LANGUAGE StrictData #-}

-- | The Affected section (SPEC §4.6, G15, D-393): the declarations
-- the change didn't touch that use one it did. Pure. See Note
-- [Affected].
module HaskellReviewer.Core.SemanticDiff.Affected
  ( -- * The plan
    AffectedPlan (..),
    SidePlan (..),
    Use (..),
    Why (..),
    EntryKey (..),
    ScanSide (..),
    pickSide,
    affectedPlan,
    emptyPlan,
    noTargets,
    forceAffectedPlan,

    -- * Users
    SideUsers (..),
    User (..),
    UserUse (..),
    Drops (..),
    sideUsers,
    noUsers,
    totalDrops,

    -- * The list
    AffectedList (..),
    AffectedUser (..),
    NamedUse (..),
    ListInput (..),
    affectedList,
    affectedLimit,
  )
where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import HaskellReviewer.Core.Cpp.Facts (FactsUsed (..))
import HaskellReviewer.Core.Decls
  ( ClassDecl (..),
    Decl (..),
    DeclInfo (..),
    Extent (..),
    MethodDecl (..),
    NamedDecl (..),
    Part (..),
    declInfo,
    namedDecls,
  )
import HaskellReviewer.Core.ModuleModel (ParsedModule (..))
import HaskellReviewer.Core.Modules (ModuleId)
import HaskellReviewer.Core.Names (DeclId, declName, forceDeclId, renderDeclId)
import HaskellReviewer.Core.Parser (defaultParseSettings)
import HaskellReviewer.Core.References
  ( RefKind (..),
    RefMatch (..),
    RefTarget (..),
    ScanAnswer (..),
    TargetMatch (..),
  )
import HaskellReviewer.Core.RelPath (RelPath)
import HaskellReviewer.Core.Resolve (ParsedInput (..))
import HaskellReviewer.Core.SemanticDiff
  ( Change (..),
    ChangedEntry (..),
    DeclRef (..),
    Entry (..),
    EntryChange (..),
    ModulePair (..),
    ModuleSide (..),
    OnBoth (..),
    PairSides (..),
    ParsedSide (..),
    SideContent (..),
    UnitKind,
    entryRefs,
    isMoved,
    isRenamed,
  )
import HaskellReviewer.Core.SemanticDiff.Components (MergedEntry (..))
import HaskellReviewer.Core.SemanticDiff.Units (SideSource (..), Unit (..), moduleUnits)
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.SourceText (sourceLines)
import HaskellReviewer.Core.Span (Col, Line, Span (..))

{- Note [Affected]

G15, D-393. Affected lists the declarations the change didn't touch
that use one it did, found by name (find references, no build), on
request.

Targets, from the Changes answer:

- head: the head ref of each signature change. The id only: a use of
  a changed type's constructor is not a use of the type (D-380 (i)).
- base: the base ref of each removed entry, and of each moved or
  renamed one. Plus their nested names (constructors, fields,
  associated types: 'namedDecls', not methods, which are units of
  their own) that are gone at the same (module, id) on head: a
  renamed @data Foo = Foo@ loses its constructor too (D-382).
- not the entries of a module move: a whole module would hit the cap.
- instances have no name: no target.
- a merged entry (a file in several components) gives a target per
  module.

Each target knows why (signature, removed, moved, renamed; renamed
wins over moved) and its /changes entry (the main ref's module and
id: head, base for removed).

One scan per side ('scanRefs' in "HaskellReviewer.Core.References").
Each match goes to its enclosing unit ('moduleUnits': the innermost
part that holds it; a class's parts have its methods cut out, so a
default method maps to the method, an instance's method binding to the
instance). Dropped, and counted for the log:

- import and export lists;
- no unit (a splice, the module header);
- the target itself (recursion);
- touched units: the side's ref of any entry, module moves included.
  Formatting or docs only is touched too;
- users in an unsure module: changed on both sides with a side not
  parsed, so it has no entries and we can't tell;
- on base: a unit touched on head too (it must be the same, untouched,
  on head). Only duplicate keys reach this (D-380 (a): units that share
  a key pair in order, so a base unit can be untouched while a head
  unit with its key is added). Fixture duplicate-keys.

The list ('affectedList'): a user in a file in several components is
one user, listing every module (by path and id, as D-387). A user
found on both sides is one user, on head, with the uses of both. Its
line is the line of its first use. It's a guess when every use was a
heuristic resolution. Order: module id, first line, rendered id. The
first 'affectedLimit' are sent; total counts them all.
-}

-- * The plan

-- | What each side looks for, from the Changes answer. See Note
-- [Affected].
newtype AffectedPlan = AffectedPlan {sides :: Pair SidePlan}

-- | One side's part of the plan.
data SidePlan = SidePlan
  { -- | The names to look for.
    targets :: Map RefTarget Use,
    -- | The units that have an entry: not users.
    touched :: Set RefTarget,
    -- | Changed modules with a side not parsed: users there are
    -- dropped.
    unsure :: Set ModuleId
  }

-- | Why a target is looked for, and its entry.
data Use = Use
  { why :: Why,
    entry :: EntryKey
  }
  deriving (Eq, Ord, Show)

-- | Why a target is looked for.
data Why = WhySignature | WhyRemoved | WhyMoved | WhyRenamed
  deriving (Eq, Ord, Show)

-- | A /changes entry: its main ref's side, module and declaration
-- (field names as 'RefTarget').
data EntryKey = EntryKey
  { side :: ScanSide,
    module_ :: ModuleId,
    decl :: DeclId
  }
  deriving (Eq, Ord, Show)

-- | A side of the diff. Not 'HaskellReviewer.Core.Sides.Side': that
-- one has the tree side of browse mode, and Affected is diff mode only.
data ScanSide = ScanHead | ScanBase
  deriving (Eq, Ord, Show)

-- | This side's half of a pair.
pickSide :: ScanSide -> Pair a -> a
pickSide s p = case s of
  ScanHead -> p.head
  ScanBase -> p.base

-- | The plan, from the module pairs, the list's entries and the module
-- moves' entries. See Note [Affected].
affectedPlan :: [ModulePair] -> [MergedEntry] -> [MergedEntry] -> AffectedPlan
affectedPlan pairs entries moved =
  AffectedPlan
    { sides =
        Pair
          { head = sidePlan headTargets (touchedOn (.head)),
            base = sidePlan baseTargets (touchedOn (.base))
          }
    }
  where
    sidePlan ts t = SidePlan {targets = ts, touched = t, unsure = unsure}
    byModule = Map.fromList [(p.module_, p.sides) | p <- pairs]
    unsure =
      Set.fromList
        [ p.module_
        | p <- pairs,
          BothSides o <- [p.sides],
          notParsed o.sides.base || notParsed o.sides.head
        ]
    notParsed s = case s.content of
      SideParsed _ -> False
      SideNotParsed -> True
    touchedOn :: (forall a. Pair a -> a) -> Set RefTarget
    touchedOn pick =
      Set.fromList
        [ RefTarget {module_ = m, decl = r.id}
        | e <- entries <> moved,
          Just r <- [pick (entryRefs e.entry)],
          m <- r.module_ : pick e.also
        ]
    headTargets =
      firstWins
        [ ( RefTarget {module_ = m, decl = c.head.id},
            Use WhySignature (keyOf ScanHead c.head)
          )
        | e <- entries,
          Changed c <- [e.entry],
          Compared (SignatureChanged _) <- [c.change],
          named c.head.id,
          m <- c.head.module_ : e.also.head
        ]
    baseTargets =
      firstWins
        [ (RefTarget {module_ = m, decl = d}, use)
        | e <- entries,
          Just (r, use) <- [baseUse e.entry],
          m <- r.module_ : e.also.base,
          d <- [r.id | named r.id] <> goneNested m r.id
        ]
    baseUse = \case
      Removed r -> Just (r, Use WhyRemoved (keyOf ScanBase r))
      Changed c
        | isRenamed c -> Just (c.base, Use WhyRenamed (keyOf ScanHead c.head))
        | isMoved c -> Just (c.base, Use WhyMoved (keyOf ScanHead c.head))
      _ -> Nothing
    keyOf s r = EntryKey {side = s, module_ = r.module_, decl = r.id}
    named = isJust . declName
    -- The nested names of a base unit gone at the same (module, id) on
    -- head.
    goneNested m d = case Map.lookup m byModule of
      Just (BaseOnly s) -> nestedIn s d
      Just (BothSides o)
        | SideParsed h <- o.sides.head.content ->
            let names =
                  Set.fromList
                    [n.info.id | x <- h.parsed.declarations, n <- namedDecls x]
             in filter (`Set.notMember` names) (nestedIn o.sides.base d)
      _ -> []
    nestedIn s d = case s.content of
      SideParsed p
        | x : _ <- [x | x <- p.parsed.declarations, ((.id) <$> declInfo x) == Just d] ->
            nestedNames x
      _ -> []

-- | Nothing to look for, on either side.
emptyPlan :: AffectedPlan
emptyPlan = AffectedPlan {sides = Pair {head = none, base = none}}
  where
    none = SidePlan {targets = Map.empty, touched = Set.empty, unsure = Set.empty}

-- | No targets: nothing to look for.
noTargets :: SidePlan -> Bool
noTargets p = Map.null p.targets

-- | Force the plan (Q-RTS-BLACKHOLE): it's shared with request
-- threads.
forceAffectedPlan :: AffectedPlan -> ()
forceAffectedPlan p = side p.sides.head `seq` side p.sides.base
  where
    side s =
      Map.foldrWithKey (\k v r -> target k `seq` v `seq` r) () s.targets `seq`
        foldr (\k r -> target k `seq` r) () s.touched `seq`
          foldr seq () s.unsure
    target t = t.module_ `seq` forceDeclId t.decl

-- * Users

-- | One side's users. See Note [Affected].
data SideUsers = SideUsers
  { users :: Map RefTarget User,
    drops :: Drops
  }

-- | A unit that uses targets.
data User = User
  { kind :: UnitKind,
    extent :: Extent,
    -- | One per match, in token order.
    uses :: NonEmpty UserUse
  }

-- | One match in a user.
data UserUse = UserUse
  { -- | The name used.
    target :: RefTarget,
    use :: Use,
    line :: Line,
    heuristic :: Bool
  }

-- | The matches dropped, by why. See Note [Affected].
data Drops = Drops
  { importExport :: Int,
    noUnit :: Int,
    self :: Int,
    touched :: Int,
    unsure :: Int,
    -- | Base only: touched on head.
    headTouched :: Int
  }
  deriving (Eq, Show)

-- | The users of one side's scan. See Note [Affected].
sideUsers :: AffectedPlan -> ScanSide -> ScanAnswer -> SideUsers
sideUsers plan side answer =
  SideUsers
    { users =
        Map.fromListWith
          (\new old -> old `withMore` new.uses)
          [ (u, User {kind = unit.kind, extent = unit.extent, uses = x :| []})
          | Kept u unit x <- verdicts
          ],
      drops =
        Drops
          { importExport = length [() | m <- answer.matches, importOrExport m],
            noUnit = count NoUnit,
            self = count Self,
            touched = count Touched,
            unsure = count Unsure,
            headTouched = count HeadTouched
          }
    }
  where
    own = pickSide side plan.sides
    importOrExport m = m.match.kind `elem` [RefImport, RefExport]
    verdicts = mapMaybe verdict (filter (not . importOrExport) answer.matches)
    count d = length [() | Dropped d' <- verdicts, d' == d]
    verdict m = do
      use <- Map.lookup m.target own.targets
      pure $ case enclosing m.match of
        Nothing -> Dropped NoUnit
        Just unit
          | u == m.target -> Dropped Self
          | Set.member u own.touched -> Dropped Touched
          | Set.member u.module_ own.unsure -> Dropped Unsure
          | side == ScanBase, Set.member u plan.sides.head.touched -> Dropped HeadTouched
          | otherwise ->
              Kept
                u
                unit
                UserUse
                  { target = m.target,
                    use = use,
                    line = m.match.span.startLine,
                    heuristic = not (null m.match.reasons)
                  }
          where
            u = RefTarget {module_ = m.match.module_, decl = unit.id}
    units =
      Map.fromList
        [ (i, moduleUnits (sourceOf p))
        | i <- Set.toList (Set.fromList [m.match.module_ | m <- answer.matches]),
          Just p <- [Map.lookup i answer.scanned]
        ]
    enclosing r = innermost r.span =<< Map.lookup r.module_ units

-- | A side with nothing found.
noUsers :: SideUsers
noUsers = SideUsers {users = Map.empty, drops = Drops 0 0 0 0 0 0}

-- | All the drops of a side.
totalDrops :: Drops -> Int
totalDrops d = d.importExport + d.noUnit + d.self + d.touched + d.unsure + d.headTouched

-- * The list

-- | The answer of api\/changes\/affected, before the encode. See Note
-- [Affected].
data AffectedList = AffectedList
  { partial :: Bool,
    -- | Every user, before the cap.
    total :: Int,
    -- | The first 'affectedLimit', in order.
    users :: [AffectedUser]
  }

-- | A user, merged across components and sides.
data AffectedUser = AffectedUser
  { -- | Head if found on both.
    side :: ScanSide,
    -- | Its modules on that side, in id order.
    modules :: NonEmpty ModuleId,
    -- | Always there for a parsed module.
    path :: Maybe RelPath,
    id :: DeclId,
    kind :: UnitKind,
    extent :: Extent,
    -- | The first use's line.
    line :: Line,
    -- | Every use was a heuristic resolution.
    guess :: Bool,
    -- | Each name once: head's first.
    uses :: NonEmpty NamedUse
  }

-- | A name a user uses.
data NamedUse = NamedUse
  { -- | Where the name is.
    side :: ScanSide,
    target :: RefTarget,
    use :: Use
  }

-- | At most this many users (G15).
affectedLimit :: Int
affectedLimit = 1000

-- | What 'affectedList' takes.
data ListInput = ListInput
  { -- | At most this many users.
    limit :: Int,
    -- | Each side's file paths.
    paths :: Pair (ModuleId -> Maybe RelPath),
    -- | A scan was partial.
    partial :: Bool,
    found :: Pair SideUsers
  }

-- | The list: merged, in order, cut to the limit. See Note [Affected].
affectedList :: ListInput -> AffectedList
affectedList input =
  AffectedList
    { partial = input.partial,
      total = length ordered,
      users = take input.limit ordered
    }
  where
    headGroups = groups ScanHead input.paths.head input.found.head
    baseGroups = groups ScanBase input.paths.base input.found.base
    -- A head group by each of its (module, id).
    headKeys =
      Map.fromList
        [ (RefTarget {module_ = m, decl = g.id}, k)
        | (k, g) <- Map.toList headGroups,
          m <- NonEmpty.toList g.modules
        ]
    onHead g =
      let keys = [Map.lookup (RefTarget m g.id) headKeys | m <- NonEmpty.toList g.modules]
       in case [k | Just k <- keys] of
            k : _ -> Just k
            [] -> Nothing
    -- Base groups found on head join them, after head's uses.
    joined =
      Map.unionWith
        addUses
        headGroups
        ( Map.fromListWith
            (flip addUses)
            [(k, g) | g <- Map.elems baseGroups, Just k <- [onHead g]]
        )
    addUses a b = withUses a (a.uses <> b.uses) a.modules
    baseOnly = [g | g <- Map.elems baseGroups, Nothing <- [onHead g]]
    ordered =
      sortOn
        (\u -> (NonEmpty.head u.modules, firstLine u.extent, renderDeclId u.id))
        (map finish (Map.elems joined <> baseOnly))
    finish g =
      AffectedUser
        { side = g.side,
          modules = g.modules,
          path = g.path,
          id = g.id,
          kind = g.kind,
          extent = g.extent,
          line = (NonEmpty.head g.uses).use.line,
          guess = all (\x -> x.use.heuristic) g.uses,
          uses = dedupe g.uses
        }
    -- The first stays; later ones with its key go.
    dedupe :: NonEmpty SidedUse -> NonEmpty NamedUse
    dedupe us =
      let n :| ns = fmap named us
          key x = (x.side, x.target.decl, x.use)
       in n :| nubOrdOn key (filter (\x -> key x /= key n) ns)
    named x = NamedUse {side = x.side, target = x.use.target, use = x.use.use}

-- * Internal

-- | Why a match is dropped, past imports and exports.
data Drop = NoUnit | Self | Touched | Unsure | HeadTouched
  deriving (Eq)

-- | What becomes of a match.
data Verdict
  = Kept RefTarget Unit UserUse
  | Dropped Drop

-- | A side's users merged by file: the same path and id.
data Group = Group
  { side :: ScanSide,
    modules :: NonEmpty ModuleId,
    path :: Maybe RelPath,
    id :: DeclId,
    kind :: UnitKind,
    extent :: Extent,
    uses :: NonEmpty SidedUse
  }

-- | A use and its side.
data SidedUse = SidedUse
  { side :: ScanSide,
    use :: UserUse
  }

-- | Group a side's users by path (else module) and id. Users come in
-- module id order, so each group's modules do too.
groups ::
  ScanSide ->
  (ModuleId -> Maybe RelPath) ->
  SideUsers ->
  Map (Either ModuleId RelPath, DeclId) Group
groups side pathOf found =
  Map.fromListWith
    (\new old -> withUses old (old.uses <> new.uses) (old.modules <> new.modules))
    [ ( (maybe (Left t.module_) Right p, t.decl),
        Group
          { side = side,
            modules = t.module_ :| [],
            path = p,
            id = t.decl,
            kind = u.kind,
            extent = u.extent,
            uses = fmap (SidedUse side) u.uses
          }
      )
    | (t, u) <- Map.toList found.users,
      let p = pathOf t.module_
    ]

-- | A user with more uses.
withMore :: User -> NonEmpty UserUse -> User
withMore u more = User {kind = u.kind, extent = u.extent, uses = u.uses <> more}

-- | A group with these uses and modules.
withUses :: Group -> NonEmpty SidedUse -> NonEmpty ModuleId -> Group
withUses g us ms =
  Group
    { side = g.side,
      modules = ms,
      path = g.path,
      id = g.id,
      kind = g.kind,
      extent = g.extent,
      uses = us
    }

-- | The first value of each key wins.
firstWins :: (Ord k) => [(k, v)] -> Map k v
firstWins = Map.fromListWith (\_ old -> old)

-- | The names a declaration brings besides its own, not counting
-- methods (units of their own).
nestedNames :: Decl -> [DeclId]
nestedNames x = [n.info.id | n <- namedDecls x, n.info.id `notElem` own]
  where
    own = [i.id | Just i <- [declInfo x]] <> methods
    methods = case x of
      ClassD c -> [m.info.id | m <- c.methods]
      _ -> []

-- | A module's units need its lines and parse. The settings and the
-- facts used are not read for units.
sourceOf :: ParsedInput -> SideSource
sourceOf p =
  SideSource
    { lines = sourceLines p.text,
      parsed = p.parsed,
      settings = defaultParseSettings,
      used = AnyFact
    }

-- | The unit whose part holds the span's start and starts last: the
-- innermost. The first in unit order on a tie.
innermost :: Span -> [Unit] -> Maybe Unit
innermost s us =
  fmap snd . foldl' pick Nothing $
    [(start p.span, u) | u <- us, p <- NonEmpty.toList u.extent.parts, holds p.span]
  where
    at = start s
    holds p = start p <= at && at < (p.endLine, p.endCol)
    pick best x = case best of
      Just (k, _) | k >= fst x -> best
      _ -> Just x

start :: Span -> (Line, Col)
start s = (s.startLine, s.startCol)

-- | The extent's first line.
firstLine :: Extent -> Line
firstLine e = (NonEmpty.head e.parts).span.startLine
