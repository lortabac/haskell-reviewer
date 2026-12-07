-- | The routes that read the snapshot: file list, file text, module
-- tree, one module, indexing progress.
module HaskellReviewer.Server.Api
  ( -- * Types
    FilesApi (..),

    -- * Snapshots
    snapshotFor,
    fromSideSnapshot,
    newSnapshot,
    warmUpSideNames,

    -- * Routes
    filesApp,
    fileApp,
    modulesApp,
    moduleApp,
    sourceApp,
    markdownApp,
    indexingApp,

    -- * Responses
    json,
    jsonWith,
    cbor,
    serverError,
    cannotList,
    readFailed,
    There (..),
    stillThere,

    -- * Internal, for tests
    cborWarmUp,
    computed,
  )
where

import Control.Concurrent.STM (atomically)
import Control.Exception (evaluate)
import Control.Monad (guard, void)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Eol (Filtering (..))
import HaskellReviewer.Core.FileContent
  ( FileContent (..),
    FileNotes (..),
    FileSize (..),
    LinkInfo (..),
    TooLargeInfo (..),
    unfiltered,
  )
import HaskellReviewer.Core.FileList (CommitId (..), EntryKind (..), FileList (..))
import HaskellReviewer.Core.Lang (Langs, langFor)
import HaskellReviewer.Core.Markdown (MarkdownEnv (..), isMarkdownPath)
import HaskellReviewer.Core.Markers (Marker)
import HaskellReviewer.Core.Modules
  ( ComponentModules (..),
    FoundModule (..),
    GeneratedFile (..),
    HaskellFile (..),
    ModuleId,
    ModuleIndex (..),
    ModuleSource (..),
    PackageModules (..),
    PreprocessedFile (..),
    findModule,
    forceSettings,
    moduleAtPath,
    resolveModuleRef,
  )
import HaskellReviewer.Core.Project (GhcVersion (..))
import HaskellReviewer.Core.RelPath (RelPath, relPathFromSegments, relPathText)
import HaskellReviewer.Core.Resolve (ModuleState (..), ParsedInput (..), isPartial)
import HaskellReviewer.Core.Search
  ( fileCandidates,
    forceCandidates,
    forceFileCandidates,
    moduleCandidates,
  )
import HaskellReviewer.Core.Sides (Side, parseSide, sideName, sideTag)
import HaskellReviewer.Core.SourceLinks (LinksInput, linksInput, pageLinks, sourceLinks)
import HaskellReviewer.Effects.FileSystem (ListError, ReadError (..), missingReason)
import HaskellReviewer.Effects.Log (Logger, logInfo)
import HaskellReviewer.Effects.Parser (markdownGuarded)
import HaskellReviewer.Effects.Source (EntrySource, sharedBlob)
import HaskellReviewer.Server.Security (methodNotAllowed, notFound)
import HaskellReviewer.Server.Wire
  ( encodeFileList,
    encodeFileNotFound,
    encodeFileNotLocal,
    encodeFileView,
    encodeIndexing,
    encodeModuleNotFound,
    encodeModuleTree,
  )
import HaskellReviewer.Server.Wire.Markdown
  ( MarkdownAnswer (..),
    encodeMarkdownPage,
    markdownSource,
    warmUpMarkdown,
  )
import HaskellReviewer.Server.Wire.Page
  ( ModuleAnswer (..),
    ModuleView (..),
    NotParsed (..),
    encodeModulePage,
  )
import HaskellReviewer.Server.Wire.Source
  ( SourceBody (..),
    SourceView (..),
    encodeSource,
    langSource,
    parsedSource,
    textOnlySource,
  )
import HaskellReviewer.Session.Index
  ( IndexFailure (..),
    Indexed (..),
    ParsedSource (..),
    awaitModule,
    newIndex,
    readProgress,
    withRequest,
  )
import HaskellReviewer.Session.Resolve
  ( awaitImports,
    importWait,
    newResolver,
    resolveModuleWith,
  )
import HaskellReviewer.Session.Snapshot
  ( Generation,
    SessionShare (..),
    Snapshot (..),
  )
import HaskellReviewer.Session.TextStore (newTextStore)
import Network.HTTP.Types
  ( Status,
    hContentLength,
    hContentType,
    methodGet,
    status200,
    status404,
    status500,
  )
import Network.Wai (Application, Request (..), Response, ResponseReceived, responseLBS)

-- | What the snapshot routes need. Tests plug in fakes.
data FilesApi = FilesApi
  { -- | The snapshot of a side, if the session has that side. Waits
    -- until the list is made.
    snapshotOn :: Side -> Maybe (IO (Either ListError Snapshot)),
    -- | Read one entry from the snapshot's source. See Note [Entry
    -- sources] in "HaskellReviewer.Effects.Source".
    readEntry :: Snapshot -> RelPath -> EntryKind -> IO (Either ReadError FileContent),
    -- | What the snapshot's source says about a file (@filtered@).
    -- Production: 'HaskellReviewer.Effects.Source.fileNotes'.
    fileNotes :: Snapshot -> RelPath -> FileNotes,
    -- | The highlighting rules for other languages.
    langs :: Langs,
    -- | For read errors.
    logger :: Logger
  }

-- | The snapshot for the side in a URL. 'Nothing' if it's not a side
-- of this session: a plain 404, on every route (D-313).
snapshotFor :: FilesApi -> Text -> Maybe (IO (Either ListError Snapshot))
snapshotFor api t = parseSide t >>= api.snapshotOn

-- | Build the side names' shared values (the texts 'parseSide' matches
-- and 'sideName' gives) before request threads race on them
-- (Q-RTS-BLACKHOLE). Run before warp listens.
warmUpSideNames :: IO ()
warmUpSideNames = do
  mapM_ (evaluate . parseSide) ["tree", "base", "head", "x"]
  mapM_ (\s -> evaluate (sideName s) >> evaluate (sideTag s)) [minBound .. maxBound]

-- | Like 'snapshotFor', with what a route reads from the snapshot.
fromSideSnapshot ::
  FilesApi -> Text -> (Snapshot -> a) -> Maybe (IO (Either ListError a))
fromSideSnapshot api side f = case snapshotFor api side of
  Nothing -> Nothing
  Just get -> Just (fmap f <$> get)

{- Note [Forced snapshot]

On GHC 9.12 and 9.14, threads that force the same thunk at once can
livelock the RTS (Q-RTS-BLACKHOLE). Request threads and parse workers
all read the same snapshot. So 'newSnapshot' builds it fully
('forceSnapshot', 'newIndex', the search's module and file lists, the resolver's
module graph) before the listing thread fills the slot: the other
threads then find no thunk to force.

The listing thread also warms up before the fill: it runs the parser
(warmUpParser), so the workers find the parser's shared values built,
resolves a small project (warmUpResolve in
"HaskellReviewer.Session.Resolve"), and encodes some pages (Note [Page
warm-up] in "HaskellReviewer.Server.Wire.Page"). 'newSnapshot' encodes
a file view of each kind ('cborWarmUp'), so the shared values of cborg
and of our CBOR code are built before request threads race on them. The
gzip path gets the same before warp listens (Note [Compression] in
"HaskellReviewer.Server.Router"), and so does the search route
(warmUpSearch in "HaskellReviewer.Server.Search"). The listing thread
runs the refs route too (warmUpRefs in "HaskellReviewer.Server.Refs"),
and the text search route runs before warp listens (warmUpTextSearch in
"HaskellReviewer.Server.TextSearch"), as does the reload route
(warmUpReload in "HaskellReviewer.Server.Reload"). A reload builds its
snapshots on the listing thread too, forced before the swap; the
warm-ups don't run again.

What the workers put in the slots is forced before it gets there (Note
[Indexing] in "HaskellReviewer.Session.Index").
-}

-- | The snapshot of one side's file list and its modules (from
-- 'HaskellReviewer.Core.Modules.buildModuleIndex'), with the JSON
-- bodies (the module tree with these diff markers, D-325; none in
-- browse mode), an index in this pool with every module Pending, and
-- its resolver. Its index and text store share results by blob with
-- the session's other snapshots (D-320). Fully built before it
-- returns. See Note [Forced snapshot].
newSnapshot ::
  Generation ->
  Side ->
  SessionShare ->
  EntrySource ->
  FileList ->
  ModuleIndex ->
  Map ModuleId Marker ->
  IO Snapshot
newSnapshot gen side share source fl modules markers = do
  let fileListJson = encodeFileList gen fl
      moduleTreeJson = encodeModuleTree gen markers modules
  forceSnapshot modules fileListJson moduleTreeJson
  searchModules <- evaluate (moduleCandidates modules)
  _ <- evaluate (forceCandidates searchModules)
  searchFiles <- evaluate (fileCandidates fl)
  _ <- evaluate (forceFileCandidates searchFiles)
  sequence_
    [ evaluate (LBS.length body)
    | n <- [unfiltered, FileNotes {filtered = Filtered}],
      body <-
        encodeFileNotLocal gen n
          : map (encodeFileView gen n) cborWarmUp
    ]
  warmUpMarkdown
  -- Slots read only files of the list (indexAndReport in
  -- "HaskellReviewer.App.Run"): a symlink's blob is not its text.
  let blobOf p = case Map.lookup p fl.entries of
        Just EntryFile -> sharedBlob source p
        _ -> Nothing
  index <- newIndex share.pool blobOf modules
  resolver <- newResolver modules index
  textStore <- newTextStore share.blobTexts
  pure
    Snapshot
      { generation = gen,
        side = side,
        source = source,
        files = fl,
        modules = modules,
        fileListJson = fileListJson,
        moduleTreeJson = moduleTreeJson,
        searchModules = searchModules,
        searchFiles = searchFiles,
        index = index,
        resolver = resolver,
        textStore = textStore
      }

-- | Force both JSON bodies, the module index (strict fields), every
-- list of its name maps, the id set and the parse settings. The JSON
-- walks the rest of the index. See Note [Forced snapshot].
forceSnapshot :: ModuleIndex -> LBS.ByteString -> LBS.ByteString -> IO ()
forceSnapshot idx fileListJson moduleTreeJson = do
  void (evaluate idx)
  mapM_ (mapM_ evaluate) (Map.elems idx.ownedByName)
  mapM_ (mapM_ evaluate) (Map.elems idx.looseByName)
  void (evaluate (Set.size idx.ids))
  void (evaluate (Map.size idx.paths))
  let GhcVersion ghc = idx.ghc
  mapM_ evaluate ghc
  mapM_
    (\c -> evaluate (forceSettings c.settings))
    [c | p <- idx.packages, c <- p.components]
  void (evaluate (LBS.length fileListJson))
  void (evaluate (LBS.length moduleTreeJson))

-- | @GET api\/files\/\<side>@: the file list. A side the session
-- doesn't have is a plain 404 ('snapshotFor').
filesApp :: FilesApi -> Text -> Application
filesApp api side req respond
  | req.requestMethod /= methodGet = respond (methodNotAllowed "GET")
  | Just snapshot <- snapshotFor api side =
      snapshot >>= \case
        Left _ -> respond cannotList
        Right snap -> respond (json snap.fileListJson)
  | otherwise = respond notFound

-- | @GET api\/modules\/\<side>@: the module tree.
modulesApp :: FilesApi -> Text -> Application
modulesApp api side req respond
  | req.requestMethod /= methodGet = respond (methodNotAllowed "GET")
  | Just snapshot <- snapshotFor api side =
      snapshot >>= \case
        Left _ -> respond cannotList
        Right snap -> respond (json snap.moduleTreeJson)
  | otherwise = respond notFound

-- | @GET api\/file\/\<side>\/\<path segments>@: one file of the list,
-- as CBOR ('encodeFileView'). Anything not in the list is a 404. See
-- Note [File containment] in "HaskellReviewer.Core.RelPath".
fileApp :: FilesApi -> Text -> [Text] -> Application
fileApp api side segs req respond
  | req.requestMethod /= methodGet = respond (methodNotAllowed "GET")
  | Just snapshot <- snapshotFor api side,
    Just path <- relPathFromSegments segs =
      snapshot >>= \case
        Left _ -> respond cannotList
        Right snap -> case Map.lookup path snap.files.entries of
          Nothing -> respond notFound
          Just kind ->
            api.readEntry snap path kind >>= \case
              Left ReadGone -> respond notFound
              Left (ReadFailed why) -> respond =<< readFailed api snap path why
              Left (ReadMissing o) -> do
                logCantRead api snap path (missingReason o)
                respond . cbor $
                  encodeFileNotLocal snap.generation (api.fileNotes snap path)
              Right content ->
                respond . cbor $
                  encodeFileView
                    snap.generation
                    (api.fileNotes snap path)
                    (inSnapshot snap content)
  | otherwise = respond notFound

-- | @GET api\/module\/\<side>\/\<ref segments>@: one module's page, as
-- CBOR ('encodeModulePage'), built per request. The segments are joined
-- with @/@, so a loose module's path works too.
--
-- A module we parse comes from its slot: if it's not done, it jumps the
-- queue and we wait for it (Note [Indexing] in
-- "HaskellReviewer.Session.Index"), then for its direct imports of
-- ours, up to 'importWait' ('awaitImports'). Then we resolve it, for the
-- links out of the module (Note [Page links] in
-- "HaskellReviewer.Core.SourceLinks"). Generated, preprocessed and
-- no-source modules answer from the module index, without reading
-- anything.
--
-- An unknown ref, or a module whose file is gone, is a 404 with a JSON
-- body ('encodeModuleNotFound'). A bad side is a plain 404. A blob
-- missing from a partial clone is a 200 with the reason @not-local@
-- (D-359). Exceptions from resolution are not caught: a 500.
moduleApp :: FilesApi -> Text -> [Text] -> Application
moduleApp api side segs req respond
  | req.requestMethod /= methodGet = respond (methodNotAllowed "GET")
  | Just snapshot <- snapshotFor api side =
      snapshot >>= \case
        Left _ -> respond cannotList
        Right snap -> case found snap of
          Nothing -> respond (missing snap)
          Just (i, m) -> case m.source of
            HaskellSource f ->
              whenThere api snap f.path (respond (missing snap)) respond $ do
                awaitImports snap.resolver importWait i
                fromIndex snap i f.path
            GeneratedSource f -> answer snap i (Just f.path) (GeneratedModule f.tool)
            PreprocessedSource f ->
              answer snap i (Just f.path) (PreprocessedModule f.tool)
            NoSource r -> answer snap i Nothing (NoSourceModule r)
  | otherwise = respond notFound
  where
    found snap = do
      -- An escaped / (%2F) in a segment: not a path, as on the file route.
      guard (not (any (Text.elem '/') segs))
      i <- resolveModuleRef snap.modules (Text.intercalate "/" segs)
      m <- findModule snap.modules i
      Just (i, m)
    missing snap = jsonWith status404 (encodeModuleNotFound snap.generation)
    view snap v = viewWith snap (pure v)
    viewWith snap mk =
      computed snap (encodeModulePage snap.generation snap.modules <$> mk) >>= respond
    unlinked i path a =
      ModuleView {moduleId = i, path = path, partial = False, answer = a}
    answer snap i path r = view snap (unlinked i path (NotParsed r))
    fromIndex snap i path =
      awaitModule snap.index i >>= \case
        Just (Right (IndexedParsed p)) -> viewWith snap $ do
          (input, partial) <- linksFor snap i p
          pure
            ModuleView
              { moduleId = i,
                path = Just path,
                partial = partial,
                answer = ParsedAnswer p (pageLinks input)
              }
        Just (Right (IndexedTextOnly t)) ->
          view snap (unlinked i (Just path) (TextOnlyAnswer t))
        Just (Right (IndexedNotText size)) ->
          answer snap i (Just path) (NotTextModule size)
        Just (Right (IndexedTooLarge info)) ->
          answer snap i (Just path) (TooLargeModule info)
        Just (Left SourceNotLocal) -> answer snap i (Just path) NotLocalModule
        Just (Left e) -> respond (indexFailed (missing snap) e)
        -- Every Haskell source has a slot.
        Nothing -> respond (missing snap)

-- | @GET api\/source\/\<side>\/\<path segments>@: one file of the list
-- as the source view, as CBOR ('encodeSource'). See Note [Source view]
-- in "HaskellReviewer.Server.Wire.Source".
--
-- The module at that path ('moduleAtPath'): if we parse it, we wait
-- for its slot and its imports, as for the page, then resolve it and
-- link its tokens. Text only: highlighted, no links. A Markdown file
-- is read and highlighted ("HaskellReviewer.Core.Markdown"), and so is
-- a file whose extension has rules ("HaskellReviewer.Core.Lang").
-- Anything else is plain, and nothing is read.
--
-- A path not in the list (a @%2F@ in a segment too), or a file gone, is
-- a 404 with a JSON body ('encodeFileNotFound'). A bad side is a plain
-- 404. Exceptions from resolution are not caught: a 500.
sourceApp :: FilesApi -> Text -> [Text] -> Application
sourceApp api side segs req respond
  | req.requestMethod /= methodGet = respond (methodNotAllowed "GET")
  | Just snapshot <- snapshotFor api side =
      snapshot >>= \case
        Left _ -> respond cannotList
        Right snap -> case relPathFromSegments segs of
          Just path
            | Map.member path snap.files.entries -> answer snap path
          _ -> respond (missing snap)
  | otherwise = respond notFound
  where
    missing snap = jsonWith status404 (encodeFileNotFound snap.generation)
    view snap v = viewWith snap (pure v)
    viewWith snap mk =
      computed snap (encodeSource snap.generation snap.modules <$> mk) >>= respond
    plain snap path i = viewOf snap path i False PlainBody
    viewOf snap path i partial b =
      SourceView
        { path = path,
          moduleId = i,
          partial = partial,
          notes = api.fileNotes snap path,
          body = b
        }
    answer snap path = case moduleAtPath snap.modules path of
      Nothing
        | isMarkdownPath path ->
            withMarkdown api snap path (respond (missing snap)) respond $ \md ->
              view snap (viewOf snap path Nothing False (markdownSource md))
        | Just lang <- langFor api.langs path ->
            withText api snap path (respond (missing snap)) respond $ \t ->
              -- Lazy: scanned when the body is built, inside the request.
              let body = case t of
                    GotText x -> langSource lang x
                    GotNotText -> PlainBody
                    GotNotLocal -> NotLocalBody
               in view snap (viewOf snap path Nothing False body)
        | otherwise -> view snap (plain snap path Nothing)
      Just i -> case (.source) <$> findModule snap.modules i of
        Just (HaskellSource _) ->
          whenThere api snap path (respond (missing snap)) respond $ do
            awaitImports snap.resolver importWait i
            fromIndex snap path i
        _ -> view snap (plain snap path (Just i))
    fromIndex snap path i =
      awaitModule snap.index i >>= \case
        Just (Right (IndexedParsed s)) -> viewWith snap $ do
          (input, partial) <- linksFor snap i s
          let lexed = parsedSource s.parsed (sourceLinks input)
          pure (viewOf snap path (Just i) partial (LexedBody lexed))
        Just (Right (IndexedTextOnly t)) ->
          view snap (viewOf snap path (Just i) False (textOnlySource t))
        Just (Right (IndexedNotText _)) -> view snap (plain snap path (Just i))
        Just (Right (IndexedTooLarge _)) -> view snap (plain snap path (Just i))
        Just (Left SourceNotLocal) ->
          view snap (viewOf snap path (Just i) False NotLocalBody)
        Just (Left e) -> respond (indexFailed (missing snap) e)
        -- Every Haskell source has a slot.
        Nothing -> respond (missing snap)

-- | @GET api\/markdown\/\<side>\/\<path segments>@: a Markdown file,
-- rendered, as CBOR ('encodeMarkdownPage'). Not text: @not-text@. Not
-- local: @not-local@ (D-343). A
-- path not in the list or not Markdown, or a file gone, is a 404 with a
-- JSON body ('encodeFileNotFound'). A bad side is a plain 404.
markdownApp :: FilesApi -> Text -> [Text] -> Application
markdownApp api side segs req respond
  | req.requestMethod /= methodGet = respond (methodNotAllowed "GET")
  | Just snapshot <- snapshotFor api side =
      snapshot >>= \case
        Left _ -> respond cannotList
        Right snap -> case relPathFromSegments segs of
          Just path
            | isMarkdownPath path,
              Map.member path snap.files.entries ->
                withMarkdown api snap path (respond (missing snap)) respond $ \md ->
                  let notes = api.fileNotes snap path
                   in computed snap (pure (encodeMarkdownPage snap.generation notes md))
                        >>= respond
          _ -> respond (missing snap)
  | otherwise = respond notFound
  where
    missing snap = jsonWith status404 (encodeFileNotFound snap.generation)

-- | Read a Markdown file of the list and parse it ('markdownGuarded').
-- Gone: the first action. A read error: its 500.
withMarkdown ::
  FilesApi ->
  Snapshot ->
  RelPath ->
  IO ResponseReceived ->
  (Response -> IO ResponseReceived) ->
  (MarkdownAnswer -> IO ResponseReceived) ->
  IO ResponseReceived
withMarkdown api snap path gone respond k =
  withText api snap path gone respond $ \case
    GotText t -> k . maybe MarkdownTooSlow MarkdownDoc =<< markdownGuarded env t
    GotNotText -> k MarkdownNotText
    GotNotLocal -> k MarkdownNotLocal
  where
    env = MarkdownEnv {path = path, exists = (`Map.member` snap.files.entries)}

-- | What 'stillThere' found.
data There
  = StillThere
  | -- | Gone, or not a file any more (a link).
    NotThere
  | -- | A read error, logged.
    ThereUnreadable Text

-- | Is a module's file still there? The index keeps the parse, so
-- without this a file deleted after indexing still gets a 200 (B-2).
-- We read it again, so we agree with api/file. A link counts as gone,
-- as the index worker says. A file read from a blob can't change, so
-- it isn't read. A blob not in the local repo is there: the slot
-- answers not-local, and the worker logged it. Costs a full read per
-- request, as api/file; a stat would do if that ever matters.
stillThere :: FilesApi -> Snapshot -> RelPath -> IO There
stillThere api snap path
  | Just _ <- sharedBlob snap.source path = pure StillThere
  | otherwise = case Map.lookup path snap.files.entries of
      Nothing -> pure NotThere
      Just kind ->
        api.readEntry snap path kind >>= \case
          Left ReadGone -> pure NotThere
          Left (ReadFailed why) -> do
            logCantRead api snap path why
            pure (ThereUnreadable why)
          Left (ReadMissing _) -> pure StillThere
          Right (TextContent _) -> pure StillThere
          Right (Binary _) -> pure StillThere
          Right (TooLarge _) -> pure StillThere
          Right _ -> pure NotThere

-- | Run the last action if the module's file is still there
-- ('stillThere'). Gone: the first action. A read error: a 500.
whenThere ::
  FilesApi ->
  Snapshot ->
  RelPath ->
  IO ResponseReceived ->
  (Response -> IO ResponseReceived) ->
  IO ResponseReceived ->
  IO ResponseReceived
whenThere api snap path gone respond k =
  stillThere api snap path >>= \case
    StillThere -> k
    NotThere -> gone
    ThereUnreadable _ -> respond (serverError "cannot read file")

-- | What 'withText' read.
data TextRead = GotText Text | GotNotText | GotNotLocal

-- | Read a file of the list: its text, or why not. Gone: the first
-- action. A read error: its 500.
withText ::
  FilesApi ->
  Snapshot ->
  RelPath ->
  IO ResponseReceived ->
  (Response -> IO ResponseReceived) ->
  (TextRead -> IO ResponseReceived) ->
  IO ResponseReceived
withText api snap path gone respond k = case Map.lookup path snap.files.entries of
  Nothing -> gone
  Just kind ->
    api.readEntry snap path kind >>= \case
      Left ReadGone -> gone
      Left (ReadFailed why) -> respond =<< readFailed api snap path why
      Left (ReadMissing o) -> logCantRead api snap path (missingReason o) >> k GotNotLocal
      Right (TextContent t) -> k (GotText t)
      Right _ -> k GotNotText

-- | Build and force a CBOR body inside 'withRequest'. No slot waits in
-- here (Note [Indexing] in "HaskellReviewer.Session.Index").
computed :: Snapshot -> IO LBS.ByteString -> IO Response
computed snap mk =
  withRequest snap.index $ do
    body <- mk
    _ <- evaluate (LBS.length body)
    pure (cbor body)

-- | What the links of a parsed module read, resolved, and whether it's
-- partial. For the source view and the page.
linksFor :: Snapshot -> ModuleId -> ParsedSource -> IO (LinksInput, Bool)
linksFor snap i s = do
  -- i is Ready: resolveModuleWith doesn't wait.
  resolved <- resolveModuleWith snap.resolver i
  let res = fst <$> resolved
      state = maybe (const ModuleNotParsed) snd resolved
      p = ParsedInput {text = s.text, parsed = s.parsed}
  pure (linksInput snap.modules state i p res, maybe False isPartial res)

-- | @GET api\/indexing\/\<side>@: how far indexing is on that side.
-- The same body as the @indexing@ event.
indexingApp :: FilesApi -> Text -> Application
indexingApp api side req respond
  | req.requestMethod /= methodGet = respond (methodNotAllowed "GET")
  | Just snapshot <- snapshotFor api side =
      snapshot >>= \case
        Left _ -> respond cannotList
        Right snap -> do
          p <- atomically (readProgress snap.index)
          respond (json (LBS.fromStrict (encodeIndexing snap.generation snap.side p)))
  | otherwise = respond notFound

-- * Internal

-- | A file view of each kind. See Note [Forced snapshot].
cborWarmUp :: [FileContent]
cborWarmUp =
  [ TextContent "x",
    Binary (FileSize 1),
    TooLarge TooLargeInfo {size = FileSize 2, limit = FileSize 1},
    Link LinkInfo {target = "x", resolved = Nothing},
    Submodule (CommitId "0"),
    NestedRepo
  ]

-- | A symlink target is shown as resolved only if it's in the list.
inSnapshot :: Snapshot -> FileContent -> FileContent
inSnapshot snap = \case
  Link info ->
    Link info {resolved = keep =<< info.resolved}
  other -> other
  where
    keep p
      | Map.member p snap.files.entries = Just p
      | otherwise = Nothing

-- | A 200 JSON body. No Cache-Control: Security adds no-store.
json :: LBS.ByteString -> Response
json = jsonWith status200

-- | A JSON body with this status.
jsonWith :: Status -> LBS.ByteString -> Response
jsonWith = withLength "application/json"

-- | A 200 CBOR body.
cbor :: LBS.ByteString -> Response
cbor = withLength "application/cbor" status200

-- | With a Content-Length, so warp doesn't send it chunked (gzip may
-- still do). See Note [Compression] in "HaskellReviewer.Server.Router".
withLength :: ByteString -> Status -> LBS.ByteString -> Response
withLength contentType st body =
  responseLBS
    st
    [ (hContentType, contentType),
      (hContentLength, Char8.pack (show (LBS.length body)))
    ]
    body

-- | Log a file we can't read. A blob missing from a partial clone is
-- logged too, but the route answers 200 (D-343).
logCantRead :: FilesApi -> Snapshot -> RelPath -> Text -> IO ()
logCantRead api snap path why =
  logInfo api.logger $
    "haskell-reviewer: "
      <> sideTag snap.side
      <> "cannot read "
      <> relPathText path
      <> ": "
      <> why

-- | A read error: logged, then a 500.
readFailed :: FilesApi -> Snapshot -> RelPath -> Text -> IO Response
readFailed api snap path why = do
  logCantRead api snap path why
  pure (serverError "cannot read file")

-- | A slot with no answer: the route's 404 if the file is gone, else a
-- 500. The worker logged read errors and crashes already.
indexFailed :: Response -> IndexFailure -> Response
indexFailed gone = \case
  SourceGone -> gone
  SourceUnreadable _ -> serverError "cannot read file"
  -- Unused: the routes answer not-local first (D-343, D-359).
  SourceNotLocal -> serverError "cannot read file"
  IndexCrashed _ -> serverError "cannot index module"

-- | The listing failed. The reason is on stderr.
cannotList :: Response
cannotList = serverError "cannot list files"

-- | A plain-text 500.
serverError :: LBS.ByteString -> Response
serverError =
  responseLBS status500 [(hContentType, "text/plain; charset=utf-8")]
