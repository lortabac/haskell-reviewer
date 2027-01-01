{-# LANGUAGE StrictData #-}

-- | Other changes (SPEC §4.6): what changed outside every declaration,
-- per module, plus settings-only modules and changed files that are not
-- modules. Pure. See Note [Other changes].
module HaskellReviewer.Core.SemanticDiff.Other
  ( -- * Output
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
    otherChanges,
    forceOthers,
  )
where

import Data.Char (isSpace)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector qualified as Vector
import HaskellReviewer.Core.Decls
  ( Decl (..),
    DeclInfo (..),
    Extent (..),
    Part (..),
    declExtent,
    declInfo,
  )
import HaskellReviewer.Core.LineDiff (Op (..), Run (..), diffLines)
import HaskellReviewer.Core.ModuleModel
  ( DocComment (..),
    Import (..),
    Located (..),
    ModuleHeader (haddock, name),
    ParsedModule (..),
  )
import HaskellReviewer.Core.Modules (ModuleId (..))
import HaskellReviewer.Core.Names (DeclId)
import HaskellReviewer.Core.Parser (sameParse)
import HaskellReviewer.Core.Project (ComponentName, PackageName)
import HaskellReviewer.Core.RelPath (RelPath)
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
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens
  ( TokenClass (..),
    Tokens,
    tokenClassAt,
    tokenCount,
    tokenIndexFrom,
    tokenSpanAt,
  )

{- Note [Other changes]

SPEC §4.6, D-384. For a module on both sides, both parsed, with other
texts:

1. Changed lines: the caller's line diff. Base lines from Delete runs,
   head lines from Insert runs. Lines are cut as the diff cuts them
   (D-276), so line n of the diff is line n of the spans.
2. Covered: the extent parts of every declaration but splices (a class
   with its methods). Splices are not covered: they are an area.
3. Pieces: each changed line minus the covered columns, cut where an
   area starts or ends. A blank line not covered is one empty piece.
4. Area, by where the piece starts:
   - in a splice: splice;
   - before the header: file pragmas if it has a pragma token, else
     other (a licence comment). With no module line, "before the
     header" is before the first import or declaration;
   - the header, from the module's Haddock or the @module@ keyword to
     the end of the first @where@ after the name (WARNING included):
     module header; in it, from the first bracket after the name to
     @where@: export list;
   - from the first import's start to the last one's end: imports;
   - else other (top-level comments, a comment after a declaration's
     last token, the Pragmas block).
5. A piece that overlaps a token (a multi-line comment too) is code.
   One with no token and some text (lines CPP leaves out, @#if@ lines,
   literate prose) is "no token". The rest is blank.
6. Per area, the code pieces of all hunks, whitespace removed, are
   compared between the sides; "no token" pieces the same way, as
   their own area. Same as a multiset (moves: a declaration moved in
   its file with its comment, imports reordered) or same once joined
   (text re-wrapped over lines): no change. Export lists and file
   pragmas: their order counts, so the whole area (changed lines or
   not) is joined and compared.
   Splices are compared in order instead, over the whole module: each
   splice's text and which declarations are before it (back to the
   previous splice; only those on both sides). Moving a splice, or a
   declaration across one, is a change: it changes what the splice
   sees. Its line is the first splice that differs.
   Known limit: CPP directive lines moved across code (an import moved
   out of an @#if@ block) give nothing, as the moved lines compare
   equal.
7. Quiet rule: if no area differs and the module has no entry, but
   the pieces differ as written (blank lines, spacing), that's one "no
   token" line. Pieces are compared as a multiset, so moved text gives
   nothing.

Each area change has a line: the first piece of the area on head, else
on base (the quiet line: the first piece the other side lacks).

Other cases:
- a side not parsed, the module on both sides: if the text or the
  settings differ, "not parsed" with the sides. A caller with no text
  for a side not parsed gives no line diff ('TextNotDiffed'): that
  counts as "the text changed". The caller only passes changed
  modules, but a module with an unknown blob (a dirty work-tree file)
  counts as changed even when its text is the same: then it is
  reported as not parsed (rare). Callers always diff two parsed
  sides, so 'TextNotDiffed' never comes with both parsed; if it did,
  it would read as too slow;
- a module on one side only, not parsed: "not parsed" on that side;
  parsed with no declaration but splices (a re-export module): a file
  line, added or removed, always. So a pure rename of such a module
  shows as removed and added, and an unchanged one dropped from a
  component as removed;
- the line diff over its time limit: "too slow";
- same text, other settings, no entry in the module: counted per
  component (loose modules apart). A package CPP didn't ask for is not
  a difference ('sameParse'). If the text changed, the module is
  not settings-only, even when no area differs: then nothing is listed;
- changes from the file pairing, unless every path is a module path on
  its side (non-Haskell files, @.cabal@, a module renamed to a
  non-module): file lines.

Order: modules by id, then settings groups by owner, then files by
path (removed, modified, renamed, added for one path).
-}

-- * Output

-- | One line of Other changes.
data Other
  = InModule ModuleOther
  | -- | Modules with the same text and other settings, and no entry.
    SettingsOnly SettingsGroup
  | -- | A changed file that is not a module on its side, or a module on
    -- one side only with no declaration but splices.
    FileOther Renames.Change
  deriving (Eq, Show)

-- | What changed in one module outside its declarations.
data ModuleOther = ModuleOther
  { module_ :: ModuleId,
    found :: OtherFound
  }
  deriving (Eq, Show)

-- | By the sides the module is on.
data OtherFound
  = -- | On base only, not parsed.
    OnlyBase RelPath
  | -- | On head only, not parsed.
    OnlyHead RelPath
  | Both BothOther
  deriving (Eq, Show)

-- | A module on both sides.
data BothOther = BothOther
  { paths :: Pair RelPath,
    found :: BothFound
  }
  deriving (Eq, Show)

-- | What we found in a module on both sides.
data BothFound
  = NotParsed NotParsedOn
  | -- | Areas that differ, in 'Area' order.
    OutsideUnits (NonEmpty AreaChange)
  | -- | The line diff passed its time limit.
    OtherTooSlow
  deriving (Eq, Show)

-- | Which sides didn't parse.
data NotParsedOn = NotParsedOnBase | NotParsedOnHead | NotParsedOnBoth
  deriving (Eq, Show)

-- | An area that differs, and its first changed line.
data AreaChange = AreaChange
  { area :: Area,
    first :: SideLine
  }
  deriving (Eq, Show)

-- | A line on one side.
data SideLine = OnHead Line | OnBase Line
  deriving (Eq, Show)

-- | Where text outside declarations is. See Note [Other changes].
data Area
  = FilePragmas
  | HeaderArea
  | ExportList
  | Imports
  | SpliceArea
  | OtherText
  | -- | Text with no token, or (quiet rule) whitespace only.
    NoTokenText
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Settings-only modules of one owner.
data SettingsGroup = SettingsGroup
  { owner :: SettingsOwner,
    count :: Int
  }
  deriving (Eq, Show)

-- | Whose modules.
data SettingsOwner
  = InComponent ComponentRef
  | LooseModules
  deriving (Eq, Ord, Show)

-- | A component of a package.
data ComponentRef = ComponentRef
  { package :: PackageName,
    component :: ComponentName
  }
  deriving (Eq, Ord, Show)

-- * Operations

-- | Other changes, from the modules with an entry, the module pairs and
-- the file pairing. See Note [Other changes].
otherChanges :: Set ModuleId -> [ModulePair] -> [Renames.Change] -> [Other]
otherChanges touched pairs changes =
  map InModule (sortOn (.module_) (mapMaybe (moduleOther touched) pairs))
    <> map SettingsOnly groups
    <> map FileOther (sortOn fileKey (fromPairing <> oneSided))
  where
    groups =
      [ SettingsGroup {owner = o, count = n}
      | (o, n) <-
          Map.toList
            (Map.fromListWith (+) [(ownerOf p.module_, 1) | p <- pairs, settingsOnly p])
      ]
    settingsOnly p = case p.sides of
      BothSides o
        | SideParsed b <- o.sides.base.content,
          SideParsed h <- o.sides.head.content ->
            b.text == h.text
              && not (sameSettings (b.used <> h.used) o.sides)
              && not (Set.member p.module_ touched)
      _ -> False
    sameSettings used s = sameParse used s.base.settings s.head.settings
    basePaths = Set.fromList [s.path | p <- pairs, s <- (sidesOf p).base]
    headPaths = Set.fromList [s.path | p <- pairs, s <- (sidesOf p).head]
    sidesOf p = case p.sides of
      BaseOnly s -> Pair {base = [s], head = []}
      HeadOnly s -> Pair {base = [], head = [s]}
      BothSides o -> fmap (: []) o.sides
    -- Every path of the change is a module path on its side.
    allModulePaths = \case
      Renames.Added f -> Set.member f headPaths
      Renames.Removed f -> Set.member f basePaths
      Renames.Modified m -> Set.member m.path basePaths && Set.member m.path headPaths
      Renames.Renamed r -> Set.member r.from basePaths && Set.member r.to headPaths
    fromPairing = [c | c <- changes, not (allModulePaths c)]
    oneSided =
      [ c
      | p <- pairs,
        c <- case p.sides of
          BaseOnly s -> [Renames.Removed s.path | noDecls s]
          HeadOnly s -> [Renames.Added s.path | noDecls s]
          BothSides _ -> []
      ]
    noDecls s = case s.content of
      SideParsed ps -> null [() | d <- ps.parsed.declarations, not (isSplice d)]
      SideNotParsed -> False

-- | Force the whole list, so no thunk is shared with other threads
-- (Q-RTS-BLACKHOLE).
forceOthers :: [Other] -> ()
forceOthers = foldr (\o r -> other o `seq` r) ()
  where
    other = \case
      InModule m -> m.module_ `seq` found m.found
      SettingsOnly g -> g `seq` ()
      FileOther c -> c `seq` ()
    found = \case
      Both b -> b.paths.base `seq` b.paths.head `seq` bothFound b.found
      f -> f `seq` ()
    bothFound = \case
      OutsideUnits as -> foldr (\a r -> a `seq` r) () (NonEmpty.toList as)
      f -> f `seq` ()

-- * Internal

-- | Path, then removed, modified, renamed, added.
fileKey :: Renames.Change -> (RelPath, Int)
fileKey c = (Renames.changePath c, rank)
  where
    rank = case c of
      Renames.Removed _ -> 0
      Renames.Modified _ -> 1
      Renames.Renamed _ -> 2
      Renames.Added _ -> 3

ownerOf :: ModuleId -> SettingsOwner
ownerOf = \case
  ComponentModule p c _ -> InComponent ComponentRef {package = p, component = c}
  LooseModule _ -> LooseModules

isSplice :: Decl -> Bool
isSplice = \case
  SpliceD _ -> True
  _ -> False

-- | Does the module have an entry?
data Entries = WithEntry | NoEntry

-- | The line for one module, if any.
moduleOther :: Set ModuleId -> ModulePair -> Maybe ModuleOther
moduleOther touched p = case p.sides of
  BaseOnly s -> case s.content of
    SideNotParsed -> Just (mk (OnlyBase s.path))
    SideParsed _ -> Nothing
  HeadOnly s -> case s.content of
    SideNotParsed -> Just (mk (OnlyHead s.path))
    SideParsed _ -> Nothing
  BothSides o ->
    (\f -> mk (Both BothOther {paths = fmap (.path) o.sides, found = f}))
      <$> onBoth entries o
  where
    mk f = ModuleOther {module_ = p.module_, found = f}
    entries = if Set.member p.module_ touched then WithEntry else NoEntry

-- | A module on both sides.
onBoth :: Entries -> OnBoth -> Maybe BothFound
onBoth entries o = case (o.sides.base.content, o.sides.head.content) of
  (SideParsed b, SideParsed h)
    | b.text == h.text -> Nothing
    | otherwise -> case o.lines of
        TextDiffTooSlow -> Just OtherTooSlow
        -- Can't happen: callers diff two parsed sides. See Note
        -- [Other changes].
        TextNotDiffed -> Just OtherTooSlow
        TextDiffed runs ->
          OutsideUnits
            <$> NonEmpty.nonEmpty (areaChanges entries runs Pair {base = b, head = h})
  (bc, hc)
    | textChanged || o.sides.base.settings /= o.sides.head.settings ->
        Just (NotParsed (notParsedOn bc hc))
    | otherwise -> Nothing
  where
    textChanged = case o.lines of
      TextDiffTooSlow -> True
      TextNotDiffed -> True
      TextDiffed rs -> any (\r -> r.op /= Equal) rs
    notParsedOn bc hc = case (bc, hc) of
      (SideNotParsed, SideNotParsed) -> NotParsedOnBoth
      (SideNotParsed, _) -> NotParsedOnBase
      _ -> NotParsedOnHead

-- | Steps 1 to 7 of Note [Other changes].
areaChanges :: Entries -> [Run] -> Pair ParsedSide -> [AreaChange]
areaChanges entries runs sides = case (found, entries) of
  ([], NoEntry) -> maybeToList quiet
  _ -> found
  where
    changed = changedLines runs
    infos = fmap (\s -> sideInfo s.text s.parsed) sides
    pieces =
      Pair
        { base = sidePieces sides.base infos.base changed.base,
          head = sidePieces sides.head infos.head changed.head
        }
    found = mapMaybe areaChange [minBound .. maxBound]
    areaChange = \case
      SpliceArea -> AreaChange SpliceArea <$> spliceChange
      a ->
        let bs = [x | x <- pieces.base, pieceArea x.kind == Just a]
            hs = [x | x <- pieces.head, pieceArea x.kind == Just a]
         in if sameText a bs hs then Nothing else AreaChange a <$> firstOf hs bs
    sameText a bs hs = case inOrder a of
      AnyOrder ->
        joined bs == joined hs || sort (map squash bs) == sort (map squash hs)
      -- The whole area, not only the changed lines: a swap of two lines
      -- changes only one.
      InOrder -> joined (inArea a tops.base) == joined (inArea a tops.head)
    inArea a xs = [x | x <- xs, pieceArea x.kind == Just a]
    joined xs = Text.concat (map squash xs)
    -- Every line up to the end of the header.
    tops =
      Pair
        { base = sidePieces sides.base infos.base (headerLines infos.base),
          head = sidePieces sides.head infos.head (headerLines infos.head)
        }
    squash x = Text.filter (not . isSpace) x.text
    quiet =
      AreaChange NoTokenText
        <$> firstOf
          (unmatched pieces.head pieces.base)
          (unmatched pieces.base pieces.head)
    common = Set.intersection (declIds sides.base) (declIds sides.head)
    spliceChange =
      firstSpliceDiff
        (spliceItems common infos.base sides.base)
        (spliceItems common infos.head sides.head)

-- | The lines from the first to the header's last one (with no module
-- line: to where code starts).
headerLines :: SideInfo -> [Line]
headerLines info = [Line l | l <- [1 .. lastLine]]
  where
    Line lastLine = case info.layout.header of
      NoModuleLine c -> c.line
      ModuleLine h -> h.end.line

-- | Does an area's order count? See Note [Other changes], step 6.
data Order = InOrder | AnyOrder
  deriving (Eq)

inOrder :: Area -> Order
inOrder = \case
  ExportList -> InOrder
  FilePragmas -> InOrder
  _ -> AnyOrder

-- | The first piece on head, else on base.
firstOf :: [Piece] -> [Piece] -> Maybe SideLine
firstOf hs bs = case (hs, bs) of
  (x : _, _) -> Just (OnHead x.line)
  ([], x : _) -> Just (OnBase x.line)
  ([], []) -> Nothing

-- | The pieces of the first list whose text the second lacks, as
-- multisets.
unmatched :: [Piece] -> [Piece] -> [Piece]
unmatched xs ys = go (Map.fromListWith (+) [(y.text, 1 :: Int) | y <- ys]) xs
  where
    go seen = \case
      [] -> []
      x : rest -> case Map.lookup x.text seen of
        Just n | n > 0 -> go (Map.insert x.text (n - 1) seen) rest
        _ -> x : go seen rest

-- | The lines each side's runs change, in order, from 1.
changedLines :: [Run] -> Pair [Line]
changedLines = go 1 1
  where
    go :: Int -> Int -> [Run] -> Pair [Line]
    go b h = \case
      [] -> Pair {base = [], head = []}
      r : rs -> case r.op of
        Equal -> go (b + r.count) (h + r.count) rs
        Delete ->
          let rest = go (b + r.count) h rs
           in Pair {base = numbers b r.count <> rest.base, head = rest.head}
        Insert ->
          let rest = go b (h + r.count) rs
           in Pair {base = rest.base, head = numbers h r.count <> rest.head}
    numbers from n = [Line (fromIntegral l) | l <- [from .. from + n - 1]]

-- | The ids of a side's declarations.
declIds :: ParsedSide -> Set DeclId
declIds s = Set.fromList [i.id | d <- s.parsed.declarations, Just i <- [declInfo d]]

-- | A splice, the declarations before it (back to the previous splice,
-- only those in the set) and its text, whitespace removed.
data SpliceItem = SpliceItem
  { before :: [DeclId],
    text :: Text,
    line :: Line
  }

-- | The splices of a side, in order.
spliceItems :: Set DeclId -> SideInfo -> ParsedSide -> [SpliceItem]
spliceItems common info side = go [] (sortOn firstPart side.parsed.declarations)
  where
    firstPart d = startOf (NonEmpty.head (declExtent d).parts).span
    go seen = \case
      [] -> []
      SpliceD e : ds ->
        SpliceItem
          { before = sort seen,
            text =
              Text.filter (not . isSpace) (foldMap (sliceText info.texts) spans),
            line = (NonEmpty.head e.parts).span.startLine
          }
          : go [] ds
        where
          spans = [p.span | p <- NonEmpty.toList e.parts]
      d : ds -> case declInfo d of
        Just i | Set.member i.id common -> go (i.id : seen) ds
        _ -> go seen ds

-- | The first splice that differs: on head, else on base.
firstSpliceDiff :: [SpliceItem] -> [SpliceItem] -> Maybe SideLine
firstSpliceDiff bs hs = case (bs, hs) of
  (b : bs', h : hs')
    | b.before == h.before && b.text == h.text -> firstSpliceDiff bs' hs'
    | otherwise -> Just (OnHead h.line)
  ([], h : _) -> Just (OnHead h.line)
  (b : _, []) -> Just (OnBase b.line)
  ([], []) -> Nothing

-- | A piece of a changed line outside every declaration.
data Piece = Piece
  { line :: Line,
    text :: Text,
    kind :: PieceKind
  }

-- | See Note [Other changes], step 5.
data PieceKind
  = -- | Overlaps a token: code, in this area.
    Code Area
  | -- | No token, some text.
    NoToken
  | Blank

-- | The area a piece is compared in. Blank pieces only count for the
-- quiet rule.
pieceArea :: PieceKind -> Maybe Area
pieceArea = \case
  Code a -> Just a
  NoToken -> Just NoTokenText
  Blank -> Nothing

-- | A place in the text.
data Pos = Pos
  { line :: Line,
    col :: Col
  }
  deriving (Eq, Ord)

-- | From a place to another, end excluded.
data Range = Range
  { from :: Pos,
    to :: Pos
  }

startOf :: Span -> Pos
startOf s = Pos {line = s.startLine, col = s.startCol}

endOf :: Span -> Pos
endOf s = Pos {line = s.endLine, col = s.endCol}

inRange :: Pos -> Range -> Bool
inRange p r = r.from <= p && p < r.to

colInt :: Col -> Int
colInt (Col c) = fromIntegral c

lineInt :: Line -> Int
lineInt (Line l) = fromIntegral l

-- | The text of a span, lines joined with nothing (it is only compared
-- with whitespace removed).
sliceText :: Vector.Vector Text -> Span -> Text
sliceText texts s = Text.concat (map cut [lineInt s.startLine .. lineInt s.endLine])
  where
    cut l = case texts Vector.!? (l - 1) of
      Nothing -> Text.empty
      Just t ->
        let from = if l == lineInt s.startLine then colInt s.startCol else 1
            to = if l == lineInt s.endLine then colInt s.endCol else Text.length t + 1
         in Text.take (to - from) (Text.drop (from - 1) t)

-- | Spans merged into disjoint ranges, by start.
mergeSpans :: [Span] -> Map Pos Pos
mergeSpans ss = Map.fromList (go (sortOn fst [(startOf s, endOf s) | s <- ss]))
  where
    go = \case
      (a, b) : (c, d) : rest | c <= b -> go ((a, max b d) : rest)
      x : rest -> x : go rest
      [] -> []

-- | Is the place inside one of the merged ranges?
inside :: Map Pos Pos -> Pos -> Bool
inside m p = case Map.lookupLE p m of
  Just (_, e) -> p < e
  Nothing -> False

-- | What a side's pieces are cut and named by.
data SideInfo = SideInfo
  { texts :: Vector.Vector Text,
    covered :: Map Pos Pos,
    splices :: Map Pos Pos,
    layout :: Layout
  }

sideInfo :: Text -> ParsedModule -> SideInfo
sideInfo text pm =
  SideInfo
    { texts = texts,
      covered =
        mergeSpans
          [ p.span
          | d <- pm.declarations,
            not (isSplice d),
            p <- NonEmpty.toList (declExtent d).parts
          ],
      splices =
        mergeSpans [p.span | SpliceD e <- pm.declarations, p <- NonEmpty.toList e.parts],
      layout = moduleLayout texts pm
    }
  where
    texts = Vector.fromList (diffLines text)

-- | The pieces of a side's changed lines. Steps 2 to 5 of Note [Other
-- changes].
sidePieces :: ParsedSide -> SideInfo -> [Line] -> [Piece]
sidePieces side info = concatMap linePieces
  where
    bounds =
      Set.fromList
        (layoutBounds info.layout <> concat [[s, e] | (s, e) <- Map.toList info.splices])
    linePieces l = case info.texts Vector.!? (lineInt l - 1) of
      Nothing -> []
      Just t
        | Text.null t ->
            [Piece {line = l, text = t, kind = Blank} | not (inside info.covered start)]
        | otherwise -> concatMap (map (piece l t) . cutAt bounds) (free whole)
        where
          start = Pos {line = l, col = Col 1}
          whole =
            Range
              { from = start,
                to = Pos {line = l, col = Col (fromIntegral (Text.length t + 1))}
              }
    -- The line minus the covered ranges.
    free whole = gaps whole.from (coversOn whole)
      where
        gaps from = \case
          [] -> [Range {from = from, to = whole.to} | from < whole.to]
          c : cs ->
            [Range {from = from, to = c.from} | from < c.from] <> gaps (max from c.to) cs
    coversOn whole =
      [ Range {from = s, to = e}
      | (s, e) <-
          [(s, e) | Just (s, e) <- [Map.lookupLT whole.from info.covered], e > whole.from]
            <> Map.toAscList
              ( Map.takeWhileAntitone
                  (< whole.to)
                  (Map.dropWhileAntitone (< whole.from) info.covered)
              )
      ]
    piece l t r =
      let a = colInt r.from.col
          x = Text.take (colInt r.to.col - a) (Text.drop (a - 1) t)
          kind = case tokensOver side.parsed.tokens r of
            [] | Text.all isSpace x -> Blank
            [] -> NoToken
            ks -> Code (areaAt info ks r.from)
       in Piece {line = l, text = x, kind = kind}

-- | Cut a range where an area starts or ends.
cutAt :: Set Pos -> Range -> [Range]
cutAt bounds r = zipWith (\a b -> Range {from = a, to = b}) points (drop 1 points)
  where
    inner =
      Set.toAscList
        (Set.takeWhileAntitone (< r.to) (Set.dropWhileAntitone (<= r.from) bounds))
    points = r.from : inner <> [r.to]

-- | The classes of the tokens that overlap the range. Tokens are
-- sorted and don't overlap, so only the one before the range can reach
-- into it.
tokensOver :: Tokens -> Range -> [TokenClass]
tokensOver ts r =
  [tokenClassAt ts (i - 1) | i > 0, endOf (tokenSpanAt ts (i - 1)) > r.from]
    <> [ tokenClassAt ts k
       | k <- takeWhile (\k -> startOf (tokenSpanAt ts k) < r.to) [i .. tokenCount ts - 1]
       ]
  where
    i = tokenIndexFrom ts r.from.line r.from.col

-- | Where the areas are. See Note [Other changes], step 4.
data Layout = Layout
  { header :: Header,
    imports :: Maybe Range
  }

-- | The module line, or where code starts without one.
data Header
  = NoModuleLine Pos
  | ModuleLine HeaderRange

-- | From the Haddock or @module@ to the end of @where@.
data HeaderRange = HeaderRange
  { start :: Pos,
    exports :: Maybe Range,
    end :: Pos
  }

layoutBounds :: Layout -> [Pos]
layoutBounds l =
  ( case l.header of
      NoModuleLine p -> [p]
      ModuleLine h -> [h.start, h.end] <> concat [[r.from, r.to] | Just r <- [h.exports]]
  )
    <> concat [[r.from, r.to] | Just r <- [l.imports]]

-- | The area of a code piece, by where it starts and its tokens.
areaAt :: SideInfo -> [TokenClass] -> Pos -> Area
areaAt info ks p
  | inside info.splices p = SpliceArea
  | otherwise = case info.layout.header of
      NoModuleLine c | p < c -> beforeHeader
      ModuleLine h
        | p < h.start -> beforeHeader
        | p < h.end -> case h.exports of
            Just r | inRange p r -> ExportList
            _ -> HeaderArea
      _ -> case info.layout.imports of
        Just r | inRange p r -> Imports
        _ -> OtherText
  where
    beforeHeader = if Pragma `elem` ks then FilePragmas else OtherText

-- | Where the header and the imports are, from the tokens.
moduleLayout :: Vector.Vector Text -> ParsedModule -> Layout
moduleLayout texts pm =
  Layout
    { header = case pm.header.name of
        Nothing -> NoModuleLine codeStart
        Just n -> ModuleLine (headerRange n.span),
      imports = case pm.imports of
        [] -> Nothing
        is ->
          Just
            Range
              { from = minimum [startOf i.span | i <- is],
                to = maximum [endOf i.span | i <- is]
              }
    }
  where
    ts = pm.tokens
    spanAt = tokenSpanAt ts
    endOfFile = Pos {line = Line (fromIntegral (Vector.length texts + 1)), col = Col 1}
    codeStart =
      minimum $
        endOfFile
          : [startOf i.span | i <- pm.imports]
            <> [startOf (NonEmpty.head (declExtent d).parts).span | d <- pm.declarations]
    -- The header, from the module name's span.
    headerRange name =
      HeaderRange
        { start = minimum (keyword : [startOf d.span | Just d <- [pm.header.haddock]]),
          exports = case (pm.exports, whereIx) of
            (Just _, Just w) -> case [i | i <- [afterName .. w - 1], isSpecial i] of
              i : _ -> Just Range {from = startOf (spanAt i), to = startOf (spanAt w)}
              [] -> Nothing
            _ -> Nothing,
          end = maybe (endOf name) (endOf . spanAt) whereIx
        }
      where
        nameIx = tokenIndexFrom ts name.startLine name.startCol
        -- The only keyword before the name is @module@ (or @signature@).
        keyword = case [i | i <- [nameIx - 1, nameIx - 2 .. 0], isKeyword i] of
          i : _ -> startOf (spanAt i)
          [] -> startOf name
        afterName = tokenIndexFrom ts name.endLine name.endCol
        whereIx = listToMaybe [i | i <- [afterName .. tokenCount ts - 1], isWhere i]
    isKeyword i = tokenClassAt ts i == Keyword
    isSpecial i = tokenClassAt ts i == Special
    isWhere i = isKeyword i && oneLine (spanAt i) && sliceText texts (spanAt i) == "where"
    oneLine s = s.startLine == s.endLine
