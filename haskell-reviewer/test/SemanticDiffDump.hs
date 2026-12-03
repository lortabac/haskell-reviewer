-- | A JSON dump of a semantic diff, for golden tests: one entry or
-- notice per line. A test format, not the wire.
module SemanticDiffDump (dumpChanges) where

import Data.Aeson (Series, pairs, (.=))
import Data.Aeson.Encoding (Encoding, encodingToLazyByteString, pair)
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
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
    FormKey (..),
    Notice (..),
    SharedKey (..),
    StrategyKey (..),
    UnitKind (..),
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (renderSpan)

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
  Changed e ->
    obj $
      changeFields e.change
        <> pair "base" (ref e.base)
        <> pair "head" (ref e.head)

changeFields :: Change -> Series
changeFields = \case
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
notice (SharedKeys k) =
  obj $
    "notice" .= ("shared-keys" :: Text)
      <> "module" .= renderModuleId k.module_
      <> "id" .= renderDeclId k.id
      <> "base" .= k.count.base
      <> "head" .= k.count.head

obj :: Series -> LBS.ByteString
obj = encodingToLazyByteString . pairs
