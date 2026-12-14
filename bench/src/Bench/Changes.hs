-- | Reads the Changes answers (@api\/changes@, CBOR, D-386; and
-- @api\/changes\/affected@, JSON, D-393) and picks the entries the
-- bench times on @api\/changes\/decl@ (D-395).
module Bench.Changes
  ( -- * Types
    ChangeRef (..),
    ChangeEntry (..),
    RenamesSkipped (..),
    ChangesReady (..),
    Pending (..),
    ChangesAnswer (..),
    ChangesKind (..),
    DeclCandidate (..),
    ChangesPick (..),
    AffectedReady (..),
    AffectedAnswer (..),

    -- * Reading
    parseChangesAnswer,
    parseChangesKind,
    parseAffectedAnswer,
    renamedCount,
    movedCount,
    inferredCount,

    -- * Picking
    declCandidates,
    maxDeclLines,
  )
where

import Data.Aeson ((.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Server.CborJson (cborToJson, renderCborJsonError)

-- * Types

-- | One side of an entry: what the bench needs of it.
data ChangeRef = ChangeRef
  { modules :: [Text],
    path :: Maybe Text,
    declId :: Text,
    firstLine :: Int,
    lastLine :: Int
  }
  deriving (Eq, Show)

-- | One entry of the list.
data ChangeEntry = ChangeEntry
  { change :: Text,
    moved :: Bool,
    renamed :: Bool,
    -- | @link.kind@: by-key, inferred, follows; 'Nothing' if no link.
    linkKind :: Maybe Text,
    base :: Maybe ChangeRef,
    head :: Maybe ChangeRef
  }
  deriving (Eq, Show)

-- | A @renames-skipped@ notice: the rename pass was skipped for this
-- kind, too many candidate pairs.
data RenamesSkipped = RenamesSkipped
  { unitKind :: Text,
    base :: Int,
    head :: Int
  }
  deriving (Eq, Show)

-- | The parts of a ready answer the bench keeps.
data ChangesReady = ChangesReady
  { -- | The top-level entries.
    entries :: [ChangeEntry],
    -- | The entries of the @module-moved@ notices.
    moveEntries :: [ChangeEntry],
    notices :: !Int,
    others :: !Int,
    renamesSkipped :: [RenamesSkipped]
  }
  deriving (Eq, Show)

-- | Changed modules indexed so far, of all of them.
data Pending = Pending
  { ready :: Int,
    total :: Int
  }
  deriving (Eq, Show)

-- | @api\/changes@: still waiting for changed modules, or the list.
data ChangesAnswer
  = ChangesPending Pending
  | ChangesReadyAnswer ChangesReady
  deriving (Eq, Show)

-- | Only the kind of an @api\/changes@ answer.
data ChangesKind = KindPending Pending | KindReady
  deriving (Eq, Show)

-- | An entry to ask @api\/changes\/decl@ for, as the client asks: head
-- side, its first module, the id, the first line.
data DeclCandidate = DeclCandidate
  { moduleRef :: Text,
    declId :: Text,
    line :: Int,
    -- | Head's path, for the order.
    path :: Maybe Text,
    baseLines :: Int,
    headLines :: Int,
    change :: Text
  }
  deriving (Eq, Show)

-- | What the list session learns in diff mode (D-395).
data ChangesPick = ChangesPick
  { answer :: ChangesReady,
    -- | Of the answer: as it is, and on the wire (gzip).
    bodyBytes :: !Int,
    wireBytes :: !Int,
    -- | 'declCandidates'.
    candidates :: !Int,
    -- | How many @api\/changes\/decl@ requests the pick took.
    asked :: !Int,
    -- | Largest first; up to 'Bench.DiffFiles.pickCount'.
    picked :: [DeclCandidate]
  }
  deriving (Eq, Show)

-- | The parts of a ready Affected answer the bench keeps.
data AffectedReady = AffectedReady
  { partial :: !Bool,
    total :: !Int,
    -- | Users in the answer (it has a limit).
    shown :: !Int
  }
  deriving (Eq, Show)

-- | @api\/changes\/affected@.
data AffectedAnswer
  = AffectedPending Pending
  | AffectedReadyAnswer AffectedReady
  deriving (Eq, Show)

-- * Reading

-- | Parse the CBOR body.
parseChangesAnswer :: ByteString -> Either String ChangesAnswer
parseChangesAnswer body = do
  v <- cborValue body
  Aeson.Types.parseEither parser v
  where
    parser = Aeson.withObject "changes" $ \o -> do
      kind <- o .: "kind" :: Aeson.Types.Parser Text
      case kind of
        "pending" -> ChangesPending <$> pending o
        "ready" -> do
          es <- o .: "entries" >>= mapM entry
          ns <- o .: "notices" :: Aeson.Types.Parser [Aeson.Value]
          os <- o .: "others" :: Aeson.Types.Parser [Aeson.Value]
          parsed <- mapM notice ns
          pure . ChangesReadyAnswer $
            ChangesReady
              { entries = es,
                moveEntries = concat [m | Moved m <- parsed],
                notices = length ns,
                others = length os,
                renamesSkipped = [r | Skipped r <- parsed]
              }
        other -> fail ("unknown kind: " <> Text.unpack other)
    notice = Aeson.withObject "notice" $ \o -> do
      kind <- o .: "kind" :: Aeson.Types.Parser Text
      case kind of
        "module-moved" -> Moved <$> (o .: "entries" >>= mapM entry)
        "renames-skipped" ->
          Skipped <$> (RenamesSkipped <$> o .: "unitKind" <*> o .: "base" <*> o .: "head")
        _ -> pure OtherNotice
    entry = Aeson.withObject "entry" $ \o -> do
      link <- o .:? "link"
      lk <- traverse (Aeson.withObject "link" (.: "kind")) (link >>= nonNull)
      ChangeEntry
        <$> o .: "change"
        <*> o .: "moved"
        <*> o .: "renamed"
        <*> pure lk
        <*> (o .:? "base" >>= traverse ref . (>>= nonNull))
        <*> (o .:? "head" >>= traverse ref . (>>= nonNull))
    ref = Aeson.withObject "ref" $ \o -> do
      ms <- o .: "modules"
      p <- o .:? "path"
      i <- o .: "id"
      ls <- o .: "lines"
      case ls of
        [a, b] ->
          pure ChangeRef {modules = ms, path = p, declId = i, firstLine = a, lastLine = b}
        _ -> fail "lines: not two numbers"
    nonNull Aeson.Null = Nothing
    nonNull x = Just x

-- | Only the kind of the CBOR body: cheaper than 'parseChangesAnswer',
-- which reads every entry.
parseChangesKind :: ByteString -> Either String ChangesKind
parseChangesKind body = do
  v <- cborValue body
  Aeson.Types.parseEither parser v
  where
    parser = Aeson.withObject "changes" $ \o -> do
      kind <- o .: "kind" :: Aeson.Types.Parser Text
      case kind of
        "pending" -> KindPending <$> pending o
        "ready" -> pure KindReady
        other -> fail ("unknown kind: " <> Text.unpack other)

-- | Parse the JSON body.
parseAffectedAnswer :: ByteString -> Either String AffectedAnswer
parseAffectedAnswer body = do
  v <- Aeson.eitherDecodeStrict body
  Aeson.Types.parseEither parser v
  where
    parser = Aeson.withObject "affected" $ \o -> do
      kind <- o .: "kind" :: Aeson.Types.Parser Text
      case kind of
        "pending" -> AffectedPending <$> pending o
        "ready" -> do
          p <- o .: "partial"
          t <- o .: "total"
          us <- o .: "users" :: Aeson.Types.Parser [Aeson.Value]
          -- Forced: a lazy count would keep the users list alive.
          let !n = length us
          pure . AffectedReadyAnswer $
            AffectedReady {partial = p, total = t, shown = n}
        other -> fail ("unknown kind: " <> Text.unpack other)

-- | Entries marked renamed, over the list and the module moves.
renamedCount :: ChangesReady -> Int
renamedCount = countAll (.renamed)

-- | Entries marked moved.
movedCount :: ChangesReady -> Int
movedCount = countAll (.moved)

-- | Entries linked by the similarity pass (@link.kind@ inferred).
inferredCount :: ChangesReady -> Int
inferredCount = countAll ((== Just "inferred") . (.linkKind))

-- * Picking

-- | The client asks for no entry diff whose longer side is over this
-- many lines: it links to the file diff. A copy of @maxDeclLines@ in
-- @web\/src\/changes\/declRows.ts@: keep them the same.
maxDeclLines :: Int
maxDeclLines = 400

-- | Entries with both sides, each at most 'maxDeclLines' lines (an added
-- or removed one's diff is all inserts or all deletes), module-move
-- entries too. By base + head lines, largest first; ties by head path,
-- then id.
declCandidates :: ChangesReady -> [DeclCandidate]
declCandidates a =
  sortOn
    (\c -> (Down (c.baseLines + c.headLines), c.path, c.declId))
    [ DeclCandidate
        { moduleRef = m,
          declId = h.declId,
          line = h.firstLine,
          path = h.path,
          baseLines = bl,
          headLines = hl,
          change = e.change
        }
    | e <- a.entries <> a.moveEntries,
      Just b <- [e.base],
      Just h <- [e.head],
      m : _ <- [h.modules],
      let bl = lineCount b
          hl = lineCount h,
      bl <= maxDeclLines,
      hl <= maxDeclLines
    ]
  where
    lineCount r = r.lastLine - r.firstLine + 1

-- * Internal

-- | One notice: the bench keeps two kinds.
data Notice = Moved [ChangeEntry] | Skipped RenamesSkipped | OtherNotice

-- | CBOR to an aeson value.
cborValue :: ByteString -> Either String Aeson.Value
cborValue body = do
  json <-
    either (Left . Text.unpack . renderCborJsonError) Right $
      cborToJson (LBS.fromStrict body)
  Aeson.eitherDecode json

pending :: Aeson.Object -> Aeson.Types.Parser Pending
pending o = Pending <$> o .: "ready" <*> o .: "total"

countAll :: (ChangeEntry -> Bool) -> ChangesReady -> Int
countAll f a = length (filter f (a.entries <> a.moveEntries))
