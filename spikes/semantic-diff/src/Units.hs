-- | The units of the semantic diff (G1) and their token streams.
-- Throwaway spike code.
module Units
  ( Kind (..),
    kindText,
    Unit (..),
    Streams (..),
    ModuleUnits (..),
    moduleUnits,
    unitName,
    renderId,
    Pos,
    spanLines,
    partText,
    areaStreams,
    collapse,
  )
where

import Data.List (sortOn)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Decls
import HaskellReviewer.Core.ModuleModel (Import (..), ParsedModule (..))
import HaskellReviewer.Core.Names (DeclId (..), renderDeclId)
import HaskellReviewer.Core.SourceText (SourceLines, sliceSpan, sourceLines)
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens (Token (..), TokenClass (..), tokenList, tokensIn)

-- | What a unit is.
data Kind = KType | KClass | KMethod | KValue | KPatSyn | KInstance | KFamInst
  deriving (Eq, Ord, Show)

kindText :: Kind -> Text
kindText = \case
  KType -> "type"
  KClass -> "class"
  KMethod -> "method"
  KValue -> "value"
  KPatSyn -> "patsyn"
  KInstance -> "instance"
  KFamInst -> "faminst"

-- | One unit of one side.
data Unit = Unit
  { declId :: DeclId,
    kind :: Kind,
    -- | The spans, after the class cut.
    spans :: [(Span, PartRole)],
    -- | Instance form and strategy, as text. Empty for others.
    form :: Text,
    firstLine :: Int,
    lastLine :: Int,
    streams :: Streams,
    exported :: Bool,
    -- | The parent type or class of nested names, for Affected.
    nested :: [DeclId]
  }

-- | What we compare.
data Streams = Streams
  { -- | Each part's text, in order (G2).
    text :: [Text],
    -- | Head tokens, no comments or Haddock.
    head :: [Text],
    -- | WARNING / DEPRECATED pragma tokens.
    sigPragma :: [Text],
    -- | Body tokens, no comments or Haddock.
    body :: [Text],
    -- | Other pragma tokens (INLINE, SPECIALISE, ...).
    bodyPragma :: [Text],
    -- | Haddock tokens and doc parts.
    docs :: [Text],
    -- | Plain comment tokens.
    comments :: [Text],
    -- | Every token, comments too.
    allTokens :: [Text],
    -- | For renames: tokens minus comments and Haddock, the own name
    -- as a placeholder.
    renameTokens :: [Text]
  }

-- | A module's units, splices and area streams.
data ModuleUnits = ModuleUnits
  { units :: [Unit],
    -- | Splice texts, in order.
    splices :: [(Span, Text)],
    -- | Area name to token texts outside every unit (G19).
    areas :: Map Text [Text],
    -- | Ids seen more than once.
    duplicates :: [DeclId]
  }

type Pos = (Line, Col)

startP :: Span -> Pos
startP s = (s.startLine, s.startCol)

endP :: Span -> Pos
endP s = (s.endLine, s.endCol)

mkSpan :: Pos -> Pos -> Span
mkSpan (l1, c1) (l2, c2) = Span l1 c1 l2 c2

-- | The name of a named unit.
unitName :: Unit -> Maybe Text
unitName u = case u.declId of
  Named _ n -> Just n
  Field _ n -> Just n
  Inst _ -> Nothing

renderId :: DeclId -> Text
renderId = renderDeclId

-- | Lines a span covers (end exclusive at column 1).
spanLines :: Span -> [Int]
spanLines s = [l1 .. l2']
  where
    Line a = s.startLine
    Line b = s.endLine
    Col c = s.endCol
    l1 = fromIntegral a
    l2 = fromIntegral b
    l2' = if c <= 1 && l2 > l1 then l2 - 1 else l2

partText :: SourceLines -> Span -> Text
partText = sliceSpan

-- | Whitespace runs to one space.
collapse :: Text -> Text
collapse = Text.unwords . Text.words

-- | The units of a parsed module (G1).
moduleUnits :: Text -> ParsedModule -> ModuleUnits
moduleUnits txt pm =
  ModuleUnits
    { units = us,
      splices =
        [ ((NonEmpty.head e.parts).span, Text.intercalate "\n" (map (sliceSpan src) (extentSpans e)))
        | SpliceD e <- pm.declarations
        ],
      areas = areaStreams src pm (concatMap (map fst . (.spans)) us <> spliceSpans),
      duplicates = [k | (k, n) <- Map.toList counts, n > (1 :: Int)]
    }
  where
    src = sourceLines txt
    us = concatMap (declUnits src pm) pm.declarations
    counts = Map.fromListWith (+) [(u.declId, 1) | u <- us]
    spliceSpans = concat [extentSpans e | SpliceD e <- pm.declarations]

extentSpans :: Extent -> [Span]
extentSpans e = [p.span | p <- NonEmpty.toList e.parts]

extentParts :: Extent -> [(Span, PartRole)]
extentParts e = [(p.span, p.role) | p <- NonEmpty.toList e.parts]

declUnits :: SourceLines -> ParsedModule -> Decl -> [Unit]
declUnits src pm = \case
  TypeD t -> [mk KType t.info (extentParts t.info.extent) "" (typeNested t)]
  ValueD v -> [mk KValue v.info (extentParts v.info.extent) "" []]
  PatSynD p -> [mk KPatSyn p.info (extentParts p.info.extent) "" []]
  FamInstD f -> [mk KFamInst f.info (extentParts f.info.extent) "" []]
  InstanceD i -> [mk KInstance i.info (extentParts i.info.extent) (formText i.form) []]
  ClassD c ->
    let methodSpans = concat [extentSpans m.info.extent | m <- c.methods]
        classParts =
          [ (s', r)
          | (s, r) <- extentParts c.info.extent,
            s' <- subtractSpans s methodSpans
          ]
        nestedIds = [m.info.id | m <- c.methods] <> [a.info.id | a <- c.associated]
     in mk KClass c.info classParts "" nestedIds
          : [mk KMethod m.info (extentParts m.info.extent) "" [] | m <- c.methods]
  SpliceD _ -> []
  where
    mk k info parts form nest =
      Unit
        { declId = info.id,
          kind = k,
          spans = parts,
          form = form,
          firstLine = if null parts then 0 else minimum (map (lineOf . (.startLine) . fst) parts),
          lastLine = if null parts then 0 else maximum (map (lineOf . (.endLine) . fst) parts),
          streams = unitStreams src pm info parts,
          exported = info.exported,
          nested = nest
        }
    lineOf (Line l) = fromIntegral l
    formText = \case
      ExplicitInstance _ -> "explicit"
      StandaloneDeriving s -> "standalone " <> strat s
      DerivedInstance d -> "clause " <> strat d.strategy
    strat = \case
      NoStrategy -> "none"
      StockStrategy -> "stock"
      NewtypeStrategy -> "newtype"
      AnyclassStrategy -> "anyclass"
      ViaStrategy s -> "via " <> collapse (sliceSpan src s)
    typeNested t =
      concat
        [ c.info.id : fieldIds c.args
        | c <- formConstructors t.form
        ]
    fieldIds = \case
      RecordArgs fs -> [f.info.id | f <- fs]
      GadtRecordArgs fs -> [f.info.id | f <- fs]
      _ -> []

-- | The parts of a span outside the cuts.
subtractSpans :: Span -> [Span] -> [Span]
subtractSpans s cuts = go (startP s) (sortOn startP [c | c <- cuts, startP c < endP s, endP c > startP s])
  where
    go from = \case
      [] -> [mkSpan from (endP s) | from < endP s]
      c : cs ->
        [mkSpan from (min (startP c) (endP s)) | from < startP c]
          <> go (max from (endP c)) cs

unitStreams :: SourceLines -> ParsedModule -> DeclInfo -> [(Span, PartRole)] -> Streams
unitStreams src pm info parts =
  Streams
    { text = [sliceSpan src s | (s, _) <- parts],
      head = [txt t | (r, t) <- toks, r == HeadPart, plain t],
      sigPragma = [txt t | (r, t) <- toks, r == PragmaPart, isWarn t, plain t],
      body = [txt t | (r, t) <- toks, r == BodyPart, plain t],
      bodyPragma = [txt t | (r, t) <- toks, r == PragmaPart, not (isWarn t), plain t],
      docs =
        [txt t | (_, t) <- toks, t.kind == Haddock]
          <> [sliceSpan src s | (s, DocPart) <- parts],
      comments = [txt t | (_, t) <- toks, t.kind == Comment],
      allTokens = [txt t | (_, t) <- toks],
      renameTokens = [own (txt t) | (_, t) <- toks, plain t]
    }
  where
    toks = [(r, t) | (s, r) <- parts, t <- tokensIn s pm.tokens]
    txt t = sliceSpan src t.span
    plain t = t.kind `notElem` [Comment, Haddock]
    warnSpan = (.span) <$> info.warning
    isWarn t = case warnSpan of
      Just w -> startP t.span >= startP w && startP t.span < endP w
      Nothing -> False
    ownName = case info.id of
      Named _ n -> Just n
      _ -> Nothing
    own x
      | Just x == ownName = "\0SELF"
      | otherwise = x

-- | Token texts outside every unit and splice, by area (G19): file
-- pragmas, module header, export list, imports, other.
areaStreams :: SourceLines -> ParsedModule -> [Span] -> Map Text [Text]
areaStreams src pm taken =
  Map.fromListWith (flip (<>)) [(areaOf i t, [sliceSpan src t.span]) | (i, t) <- free]
  where
    all' = zip [0 :: Int ..] (tokenList pm.tokens)
    merged = mergeSpans taken
    inTaken t = case Map.lookupLE (startP t.span) merged of
      Just (_, e) -> startP t.span < e
      Nothing -> False
    free = [(i, t) | (i, t) <- all', not (inTaken t)]
    texts = Map.fromList [(i, sliceSpan src t.span) | (i, t) <- all']
    moduleIx = [i | (i, t) <- all', t.kind == Keyword, Map.lookup i texts == Just "module"]
    whereIx = case moduleIx of
      m : _ -> [i | (i, t) <- all', i > m, t.kind == Keyword, Map.lookup i texts == Just "where"]
      [] -> []
    headerEnd = case whereIx of
      w : _ -> w
      [] -> -1
    moduleStart = case moduleIx of
      m : _ -> m
      [] -> -1
    exportOpen = case moduleIx of
      m : _ ->
        take 1 [i | (i, _) <- all', i > m, i < headerEnd, Map.lookup i texts == Just "("]
      [] -> []
    inExports i = case exportOpen of
      o : _ -> i >= o && i < headerEnd
      [] -> False
    importSpans = [imp.span | imp <- pm.imports]
    inImport t = any (\s -> startP t.span >= startP s && startP t.span < endP s) importSpans
    areaOf i t
      | i < moduleStart || (moduleStart < 0 && t.kind == Pragma && null importSpansBefore) = "file-pragmas"
      | inExports i = "export-list"
      | i <= headerEnd = "module-header"
      | inImport t = "imports"
      | otherwise = "other"
      where
        importSpansBefore = [() | s <- importSpans, startP s <= startP t.span]

-- | Spans merged into disjoint ranges, by start.
mergeSpans :: [Span] -> Map Pos Pos
mergeSpans ss = Map.fromList (go (sortOn fst [(startP s, endP s) | s <- ss]))
  where
    go = \case
      (a, b) : (c, d) : rest | c <= b -> go ((a, max b d) : rest)
      x : rest -> x : go rest
      [] -> []
