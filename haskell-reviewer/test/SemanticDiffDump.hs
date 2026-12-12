-- | A JSON dump of a semantic diff, for golden tests: one entry,
-- notice or other change per line. And a text dump of each entry's
-- declaration diff and head marks. Test formats, not the wire.
module SemanticDiffDump (dumpChanges, dumpDeclDiffs) where

import Control.Applicative ((<|>))
import Data.Aeson (Series, pairs, (.=))
import Data.Aeson.Encoding (Encoding, encodingToLazyByteString, pair)
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty qualified as NonEmpty
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import HaskellReviewer.Core.DeclSimilarity (Score, scoreValue)
import HaskellReviewer.Core.Decls (Extent (..), Part (..), PartRole (..))
import HaskellReviewer.Core.LineDiff (Op (..), Run (..), Whitespace (..))
import HaskellReviewer.Core.ModuleModel (ParsedModule (..))
import HaskellReviewer.Core.Modules (renderModuleId)
import HaskellReviewer.Core.Names (renderDeclId)
import HaskellReviewer.Core.Project (PackageName (..), renderComponentName)
import HaskellReviewer.Core.RelPath (relPathText)
import HaskellReviewer.Core.Renames qualified as Renames
import HaskellReviewer.Core.SemanticDiff
  ( Area (..),
    AreaChange (..),
    BothFound (..),
    BothOther (..),
    Change (..),
    ChangedEntry (..),
    Changes (..),
    ComponentRef (..),
    DeclRef (..),
    DocsAlso (..),
    Entry (..),
    EntryChange (..),
    FamFlavour (..),
    FormKey (..),
    Link (..),
    ModuleMove (..),
    ModuleOther (..),
    ModulePair (..),
    ModuleSide (..),
    NotParsedOn (..),
    Notice (..),
    OnBoth (..),
    Other (..),
    OtherFound (..),
    PairSides (..),
    ParsedSide (..),
    SettingsGroup (..),
    SettingsOwner (..),
    SharedKey (..),
    SideContent (..),
    SideLine (..),
    SkippedKind (..),
    StrategyKey (..),
    UnitKind (..),
    isMoved,
    isRenamed,
  )
import HaskellReviewer.Core.SemanticDiff.DeclDiff
  ( CodeLineAt (..),
    ColRange (..),
    DeclDiff (..),
    DeclLine (..),
    ElidedLines (..),
    LineMarks,
    declDiff,
    declLines,
    lineMarks,
  )
import HaskellReviewer.Core.SemanticDiff.HeadMarks (HeadSource (..), headMarks)
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.SourceText (sliceSpan, sourceLines)
import HaskellReviewer.Core.Span (Col (..), Line (..), renderSpan)
import HaskellReviewer.Core.Tokens (noTokens)
import Numeric (showFFloat)

-- | The entries, then the notices, then the other changes (only if
-- there are some, so older dumps don't change).
dumpChanges :: Changes -> LBS.ByteString
dumpChanges c =
  "{\"entries\": [\n"
    <> rows (map entry c.entries)
    <> "],\n\"notices\": [\n"
    <> rows (map notice c.notices)
    <> "]"
    <> ( if null c.others
           then ""
           else ",\n\"others\": [\n" <> rows (concatMap other c.others) <> "]"
       )
    <> "}\n"
  where
    -- A comma after each row but the last.
    rows xs = mconcat (zipWith (<>) xs (map (const ",\n") (drop 1 xs) <> ["\n"]))

entry :: Entry -> LBS.ByteString
entry = \case
  Added r -> obj ("class" .= ("added" :: Text) <> pair "head" (ref r))
  Removed r -> obj ("class" .= ("removed" :: Text) <> pair "base" (ref r))
  Changed e -> obj (changed e)

-- | Moved, renamed, inferred and follows only when set, so older dumps
-- don't change.
changed :: ChangedEntry -> Series
changed e =
  changeFields e.change
    <> (if isMoved e then "moved" .= True else mempty)
    <> (if isRenamed e then "renamed" .= True else mempty)
    <> ( case e.link of
           ByKey -> mempty
           Inferred s -> "inferred" .= scoreText s
           FollowsRenames rs -> "follows" .= map follow (NonEmpty.toList rs)
       )
    <> pair "base" (ref e.base)
    <> pair "head" (ref e.head)

-- | A rename an instance follows: @A.hs type:Foo -> A.hs type:Bar@.
follow :: Pair DeclRef -> Text
follow p = name p.base <> " -> " <> name p.head
  where
    name r = renderModuleId r.module_ <> " " <> renderDeclId r.id

-- | Like @0.906 (29/32)@.
scoreText :: Score -> Text
scoreText s =
  Text.pack (showFFloat (Just 3) (fromRational r :: Double) "")
    <> " ("
    <> Text.pack (show (numerator r))
    <> "/"
    <> Text.pack (show (denominator r))
    <> ")"
  where
    r = scoreValue s

changeFields :: EntryChange -> Series
changeFields = \case
  Compared c -> compared c
  MovedOrRenamedOnly -> "class" .= ("moved-or-renamed" :: Text)

compared :: Change -> Series
compared = \case
  SignatureChanged d -> "class" .= ("signature" :: Text) <> docsAlso d
  BodyChanged d -> "class" .= ("body" :: Text) <> docsAlso d
  DocsChanged -> "class" .= ("docs" :: Text)
  FormattingOnly -> "class" .= ("formatting" :: Text)
  where
    docsAlso = \case
      DocsSame -> "docsAlso" .= False
      DocsChangedToo -> "docsAlso" .= True

-- | Each part as @role span@.
ref :: DeclRef -> Encoding
ref r =
  pairs $
    "module" .= renderModuleId r.module_
      <> "path" .= relPathText r.path
      <> "id" .= renderDeclId r.id
      <> "kind" .= kindText r.kind
      <> "parts" .= map part (NonEmpty.toList r.extent.parts)
  where
    part p = roleText p.role <> " " <> renderSpan p.span

kindText :: UnitKind -> Text
kindText = \case
  TypeUnit -> "type"
  ClassUnit -> "class"
  MethodUnit -> "method"
  FamInstUnit TypeFamilyInst -> "family-instance"
  FamInstUnit DataFamilyInst -> "data-instance"
  InstanceUnit f -> "instance " <> formText f
  PatSynUnit -> "pattern-synonym"
  ValueUnit -> "value"

formText :: FormKey -> Text
formText = \case
  WrittenForm -> "written"
  StandaloneForm k -> "standalone" <> strategyText k
  ClauseForm k -> "clause" <> strategyText k
  where
    strategyText = \case
      NoStrategyKey -> ""
      StockKey -> " stock"
      NewtypeKey -> " newtype"
      AnyclassKey -> " anyclass"
      ViaKey _ -> " via"

roleText :: PartRole -> Text
roleText = \case
  HeadPart -> "head"
  BodyPart -> "body"
  PragmaPart -> "pragma"
  DocPart -> "doc"

notice :: Notice -> LBS.ByteString
notice = \case
  SharedKeys k ->
    obj $
      "notice" .= ("shared-keys" :: Text)
        <> "module" .= renderModuleId k.module_
        <> "id" .= renderDeclId k.id
        <> "base" .= k.count.base
        <> "head" .= k.count.head
  RenamesSkipped k ->
    obj $
      "notice" .= ("renames-skipped" :: Text)
        <> "kind" .= kindText k.kind
        <> "base" .= k.count.base
        <> "head" .= k.count.head
  -- The entries as ids: they are moved or renamed only, by definition.
  ModuleMoved m ->
    obj $
      "notice" .= ("module-moved" :: Text)
        <> "base" .= renderModuleId m.base
        <> "head" .= renderModuleId m.head
        <> "ids" .= [renderDeclId e.head.id | e <- NonEmpty.toList m.entries]

obj :: Series -> LBS.ByteString
obj = encodingToLazyByteString . pairs

-- | A module's areas: one row each.
other :: Other -> [LBS.ByteString]
other = \case
  InModule m -> case m.found of
    OnlyBase p -> [onlyNotParsed m p NotParsedOnBase]
    OnlyHead p -> [onlyNotParsed m p NotParsedOnHead]
    Both b -> case b.found of
      OutsideUnits as ->
        [ obj $
            "other" .= ("area" :: Text)
              <> "module" .= renderModuleId m.module_
              <> "path" .= pathsText b.paths
              <> "area" .= areaText a.area
              <> "at" .= sideLine a.first
        | a <- NonEmpty.toList as
        ]
      NotParsed on -> [notParsed m on]
      OtherTooSlow ->
        [obj ("other" .= ("too-slow" :: Text) <> "module" .= renderModuleId m.module_)]
  SettingsOnly g ->
    [ obj $
        "other" .= ("settings-only" :: Text)
          <> "component" .= ownerText g.owner
          <> "modules" .= g.count
    ]
  FileOther ch ->
    [obj ("other" .= ("file" :: Text) <> fileChange ch)]
  where
    notParsed m on =
      obj $
        "other" .= ("not-parsed" :: Text)
          <> "module" .= renderModuleId m.module_
          <> "side" .= notParsedText on
    onlyNotParsed m p on =
      obj $
        "other" .= ("not-parsed" :: Text)
          <> "module" .= renderModuleId m.module_
          <> "path" .= relPathText p
          <> "side" .= notParsedText on
    pathsText p
      | p.base == p.head = relPathText p.head
      | otherwise = relPathText p.base <> " -> " <> relPathText p.head
    sideLine = \case
      OnHead (Line n) -> "head " <> Text.pack (show n)
      OnBase (Line n) -> "base " <> Text.pack (show n)
    notParsedText = \case
      NotParsedOnBase -> "base" :: Text
      NotParsedOnHead -> "head"
      NotParsedOnBoth -> "both"
    ownerText = \case
      InComponent r ->
        let PackageName n = r.package in n <> ":" <> renderComponentName r.component
      LooseModules -> "loose" :: Text
    fileChange = \case
      Renames.Added p -> "change" .= ("added" :: Text) <> "path" .= relPathText p
      Renames.Removed p -> "change" .= ("removed" :: Text) <> "path" .= relPathText p
      Renames.Modified m ->
        "change" .= ("modified" :: Text) <> "path" .= relPathText m.path
      Renames.Renamed r ->
        "change" .= ("renamed" :: Text)
          <> "path" .= (relPathText r.from <> " -> " <> relPathText r.to)

-- | Area names in the dump.
areaText :: Area -> Text
areaText = \case
  FilePragmas -> "file-pragmas"
  HeaderArea -> "module-header"
  ExportList -> "export-list"
  Imports -> "imports"
  SpliceArea -> "splice"
  OtherText -> "other"
  NoTokenText -> "outside-units-no-token"

-- * Declaration diffs

-- | Per entry: a title, the diff rows (@op base-line head-line | text@),
-- the line marks of each side (@line marks base 2: 6-9 Int@), and for
-- a signature change the head marks of each side.
dumpDeclDiffs :: [ModulePair] -> Changes -> LBS.ByteString
dumpDeclDiffs ps c =
  LBS.fromStrict (Text.Encoding.encodeUtf8 (Text.unlines (concatMap declEntry c.entries)))
  where
    declEntry = \case
      Added r ->
        section r r [] (sideLines WhichHead r) noTokens (sideTokens WhichHead r) []
      Removed r ->
        section r r (sideLines WhichBase r) [] (sideTokens WhichBase r) noTokens []
      Changed e ->
        section
          e.base
          e.head
          (sideLines WhichBase e.base)
          (sideLines WhichHead e.head)
          (sideTokens WhichBase e.base)
          (sideTokens WhichHead e.head)
          ( case e.change of
              Compared (SignatureChanged _) -> marks e
              _ -> []
          )
    section b h bl hl bt ht extra =
      let d = declDiff KeepWhitespace Pair {head = hl, base = bl}
          lm = lineMarks Pair {head = ht, base = bt} d.lines d.runs
       in ("== " <> title b h)
            : rowsOf d
              <> lineMarkRows "base" bl lm.base
              <> lineMarkRows "head" hl lm.head
              <> extra
    sideTokens which r = (parsedOf which r).parsed.tokens
    title b h
      | b.path == h.path && b.id == h.id = renderDeclId b.id <> " " <> relPathText b.path
      | otherwise =
          renderDeclId b.id
            <> " "
            <> relPathText b.path
            <> " -> "
            <> renderDeclId h.id
            <> " "
            <> relPathText h.path
    parsedOf which r = case [s | p <- ps, p.module_ == r.module_, s <- sideOf which p] of
      ModuleSide {content = SideParsed s} : _ -> s
      _ -> error ("no parsed side for " <> show (renderDeclId r.id))
    sideOf which p = case p.sides of
      BaseOnly s | which == WhichBase -> [s]
      HeadOnly s | which == WhichHead -> [s]
      BothSides o -> [pick which o.sides]
      _ -> []
    sideLines which r = declLines (parsedOf which r).text r.extent
    marks e =
      let src which r =
            let s = parsedOf which r
             in HeadSource
                  { lines = sourceLines s.text,
                    tokens = s.parsed.tokens,
                    extent = r.extent
                  }
          m = headMarks Pair {head = src WhichHead e.head, base = src WhichBase e.base}
          shown label which r spans =
            Text.unwords $
              label
                : [ renderSpan sp <> " " <> sliceSpan text sp
                  | let text = sourceLines (parsedOf which r).text,
                    sp <- spans
                  ]
       in [ shown "marks base:" WhichBase e.base m.base,
            shown "marks head:" WhichHead e.head m.head
          ]

-- | A side's line marks, one row per marked line.
lineMarkRows :: Text -> [DeclLine] -> LineMarks -> [Text]
lineMarkRows side ls ms =
  [ Text.unwords (["line marks", side, showT n <> ":"] <> map (shown l.text) (toList rs))
  | (i, rs) <- IntMap.toList ms,
    CodeLine l : _ <- [drop i ls],
    let Line n = l.line
  ]
  where
    showT = Text.pack . show
    shown t r =
      let Col a = r.start
          Col b = r.end
          piece = Text.take (fromIntegral (b - a)) (Text.drop (fromIntegral a - 1) t)
       in showT a <> "-" <> showT b <> " " <> piece

-- | A side, for the dump.
data Which = WhichBase | WhichHead
  deriving (Eq)

pick :: Which -> Pair a -> a
pick w p = case w of
  WhichBase -> p.base
  WhichHead -> p.head

-- | The rows of a diff: lines taken from each side as the runs say.
rowsOf :: DeclDiff -> [Text]
rowsOf d = go d.runs d.lines.base d.lines.head
  where
    go [] _ _ = []
    go (r : rs) bs hs = case r.op of
      Equal ->
        zipWith (\b h -> row "=" (Just b) (Just h)) (take r.count bs) (take r.count hs)
          <> go rs (drop r.count bs) (drop r.count hs)
      Delete ->
        map (\b -> row "-" (Just b) Nothing) (take r.count bs)
          <> go rs (drop r.count bs) hs
      Insert ->
        map (\h -> row "+" Nothing (Just h)) (take r.count hs)
          <> go rs bs (drop r.count hs)
    row op b h = Text.unwords [op, num b, num h, "|", body (b <|> h) h]
    num = \case
      Just (CodeLine l) -> let Line n = l.line in Text.pack (show n)
      Just (Elided _) -> "~"
      Nothing -> "."
    body b h = case (b, h) of
      (Just (Elided (ElidedLines n)), Just (Elided (ElidedLines m)))
        | n /= m -> Text.unwords ["...", showT n, "/", showT m, "lines"]
      (Just (Elided (ElidedLines n)), _) -> Text.unwords ["...", showT n, "lines"]
      (Just (CodeLine l), _) -> l.text
      _ -> ""
    showT = Text.pack . show
