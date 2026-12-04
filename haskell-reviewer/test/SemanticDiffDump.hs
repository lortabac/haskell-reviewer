-- | A JSON dump of a semantic diff, for golden tests: one entry or
-- notice per line. A test format, not the wire.
module SemanticDiffDump (dumpChanges) where

import Data.Aeson (Series, pairs, (.=))
import Data.Aeson.Encoding (Encoding, encodingToLazyByteString, pair)
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NonEmpty
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.DeclSimilarity (Score, scoreValue)
import HaskellReviewer.Core.Decls (Extent (..), Part (..), PartRole (..))
import HaskellReviewer.Core.Modules (renderModuleId)
import HaskellReviewer.Core.Names (renderDeclId)
import HaskellReviewer.Core.RelPath (relPathText)
import HaskellReviewer.Core.SemanticDiff
  ( Change (..),
    ChangedEntry (..),
    Changes (..),
    DeclRef (..),
    DocsAlso (..),
    Entry (..),
    EntryChange (..),
    FormKey (..),
    Link (..),
    ModuleMove (..),
    Notice (..),
    SharedKey (..),
    SkippedKind (..),
    StrategyKey (..),
    UnitKind (..),
    isMoved,
    isRenamed,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (renderSpan)
import Numeric (showFFloat)

-- | The entries, then the notices.
dumpChanges :: Changes -> LBS.ByteString
dumpChanges c =
  "{\"entries\": [\n"
    <> rows (map entry c.entries)
    <> "],\n\"notices\": [\n"
    <> rows (map notice c.notices)
    <> "]}\n"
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
  FamInstUnit -> "family-instance"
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
