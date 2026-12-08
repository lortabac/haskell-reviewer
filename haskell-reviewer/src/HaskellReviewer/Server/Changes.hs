-- | GET api\/changes and api\/changes\/decl: the Changes view (D-386,
-- D-387). See Note [Changes route].
module HaskellReviewer.Server.Changes
  ( -- * Routes
    changesApp,
    changesDeclApp,

    -- * Warm-up
    warmUpChangesRoute,
  )
where

import Control.Concurrent.STM (atomically)
import Control.Exception
  ( SomeAsyncException,
    SomeException,
    evaluate,
    fromException,
    throwIO,
    try,
  )
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isDigit)
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding qualified as Text.Encoding
import HaskellReviewer.Core.Decls (Extent (..), Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.LineDiff (Whitespace (..))
import HaskellReviewer.Core.Modules (resolveModuleRef)
import HaskellReviewer.Core.RelPath (relPathFromSegments)
import HaskellReviewer.Core.SemanticDiff.DeclDiff (DeclDiff (..), DeclLine, declLines)
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens (Tokens, noTokens)
import HaskellReviewer.Effects.DiffLimit
  ( GuardedDeclDiff (..),
    diffTimeLimit,
    guardedDeclDiff,
  )
import HaskellReviewer.Effects.Log (exceptionMessage, logInfo)
import HaskellReviewer.Server.Api (FilesApi (..), cannotList, cbor, jsonWith, serverError)
import HaskellReviewer.Server.Diff (DiffRoutes (..), badRequest, whitespaceParam)
import HaskellReviewer.Server.Security (methodNotAllowed, notFound)
import HaskellReviewer.Server.Wire.Changes
  ( DeclRuns (..),
    DeclView (..),
    SideLines (..),
    encodeChangesNotFound,
    encodeChangesPending,
    encodeDeclAnswer,
  )
import HaskellReviewer.Session.Changes
  ( ChangesNow (..),
    ChangesReady (..),
    DeclKey (..),
    DeclSide (..),
    DeclTarget (..),
    RenderedId (..),
    Waiting (..),
    changesNowSTM,
  )
import HaskellReviewer.Session.Diff (DiffProblem (..), awaitDiff)
import HaskellReviewer.Session.Index (withRequest)
import HaskellReviewer.Session.Live (DiffLive (..))
import HaskellReviewer.Session.Snapshot
  ( Generation,
    Snapshot (..),
    awaitSnapshot,
    firstGeneration,
  )
import Network.HTTP.Types (methodGet, parseQueryReplacePlus, status404)
import Network.Wai (Application, Request (..), Response)

{- Note [Changes route]

GET api/changes: the Changes view of the current generation, as CBOR
(Note [Changes view] in "HaskellReviewer.Server.Wire.Changes").

- Not GET: 405 (HEAD too). Then browse mode: a plain 404.
- Then we wait for the pairing, as api/diff does: 500 "cannot list
  files" or "cannot pair files".
- Then the Changes slot (Note [Changes slot] in
  "HaskellReviewer.Session.Changes"): while changed modules are not
  indexed, 200 with "pending" and the counts. The client asks again
  on indexing events. Once they are all done, the request waits for
  the answer, then gets the body made in the background. No answer
  (a side not built, the job stopped by a reload, a crash): 500
  "cannot compute changes".

No 'withRequest': the route only waits and sends bytes made already.
Pending answers are encoded here: small, and their code warmed up
('warmUpChangesRoute').

GET api/changes/decl?side=head|base&module=<ref>&decl=<id>[&line=<n>]
[&ws=ignore]: one entry's diff (Note [Declaration answer] in
"HaskellReviewer.Server.Wire.Changes", D-387).

- 405, browse 404 and the pairing's 500s as above.
- Params as on api/refs: parseQueryReplacePlus False (a + stays a +),
  the first of each counts. side, module and decl must be there, UTF-8,
  side head or base; line, if there, a number from 1. Else a plain
  400 "bad query". ws as on api/diff: else a plain 400 "bad ws".
- Pending and no answer as above.
- module is a module ref of that side, decl an id as rendered. The
  entry is found in the answer's decls: one with a ref on that side
  in this module (for a merged entry: any of its modules) with this
  id. Units that share a key (instances) can give several entries
  there: line picks the one whose extent starts on that line; no
  line, or none starts there: the first in the list's order. No
  entry, or an unknown module: 404 with JSON.
- Then, in 'withRequest' on head's index: the lines of each side's
  extent, their diff and line marks, with the 2 s limit (Note [Diff
  time limit] in "HaskellReviewer.Effects.DiffLimit"), and the encode.
  A crash: one log line, 500 "cannot diff declaration".

No cache: each request diffs again. The decls were forced before the
slot was filled (Q-RTS-BLACKHOLE).
-}

-- | See Note [Changes route]. 'Nothing': browse mode.
changesApp :: Maybe DiffRoutes -> Application
changesApp routes req respond
  | req.requestMethod /= methodGet = respond (methodNotAllowed "GET")
  | Nothing <- routes = respond notFound
  | Just r <- routes = do
      live <- r.current
      awaitDiff live.pairing >>= \case
        Left DiffNotListed -> respond cannotList
        Left (DiffNotPaired _) -> respond (serverError "cannot pair files")
        Right _ ->
          atomically (changesNowSTM live.changes) >>= \case
            ChangesDone (Right ready) -> respond (cbor ready.body)
            ChangesDone (Left _) -> respond cannotCompute
            ChangesPending w -> respond =<< pending live w

-- | See Note [Changes route]. 'Nothing': browse mode.
changesDeclApp :: FilesApi -> Maybe DiffRoutes -> Application
changesDeclApp api routes req respond
  | req.requestMethod /= methodGet = respond (methodNotAllowed "GET")
  | Nothing <- routes = respond notFound
  | Just r <- routes = do
      live <- r.current
      awaitDiff live.pairing >>= \case
        Left DiffNotListed -> respond cannotList
        Left (DiffNotPaired _) -> respond (serverError "cannot pair files")
        Right _ -> case (declQuery query, whitespaceParam query) of
          (Nothing, _) -> respond (badRequest "bad query")
          (_, Nothing) -> respond (badRequest "bad ws")
          (Just q, Just ws) ->
            atomically (changesNowSTM live.changes) >>= \case
              ChangesDone (Right ready) -> do
                h <- awaitSnapshot live.sides.head
                b <- awaitSnapshot live.sides.base
                case (h, b) of
                  (Right hs, Right bs) ->
                    respond =<< declAnswer api r ws ready Pair {base = bs, head = hs} q
                  _ -> respond cannotList
              ChangesDone (Left _) -> respond cannotCompute
              ChangesPending w -> respond =<< pending live w
  where
    query = req.rawQueryString

-- | The bodies, the errors, the params and a diff, built once on one
-- thread (Q-RTS-BLACKHOLE).
warmUpChangesRoute :: IO ()
warmUpChangesRoute = do
  let w = Waiting {ready = 0, total = 1}
  _ <- evaluate (LBS.length (encodeChangesPending firstGeneration w))
  _ <- evaluate cannotList
  _ <- evaluate cannotCompute
  _ <- evaluate cannotDiff
  _ <- evaluate (notFoundBody firstGeneration)
  mapM_
    (evaluate . fmap forceQuery . declQuery)
    [ "",
      "side=head&module=A&decl=val:f",
      "side=base&module=A&decl=val%3A%2B&line=3&ws=ignore",
      "side=x&module=A&decl=f",
      "side=head&module=A&decl=f&line=0",
      "side=head&module=%ff&decl=f"
    ]
  path <- maybe (ioError (userError "warm-up path")) pure (relPathFromSegments ["A.hs"])
  let text = "f :: A\n-- x\nf = 1\n"
      extent = mkExtent (part 1 HeadPart :| [part 3 BodyPart])
      part l role = Part {span = Span (Line l) (Col 1) (Line l) (Col 6), role = role}
      one = DeclSide {path = path, extent = extent, text = text, tokens = noTokens}
      target = DeclTarget {sides = Pair {base = Just one, head = Nothing}}
  _ <- evaluate (startsAt (Line 3) target.sides.base)
  v <- diffView (guardedDeclDiff diffTimeLimit KeepWhitespace) KeepWhitespace target
  _ <- evaluate (LBS.length (encodeDeclAnswer firstGeneration v))
  pure ()
  where
    forceQuery q =
      let ModuleRefText m = q.module_
          RenderedId d = q.decl
       in m `seq` d `seq` q.line `seq` ()

-- * Internal

-- | The pending body, with head's generation.
pending :: DiffLive -> Waiting -> IO Response
pending live w =
  awaitSnapshot live.sides.head >>= \case
    Right snap -> pure (cbor (encodeChangesPending snap.generation w))
    Left _ -> pure cannotList

-- | No answer. The reason is on stderr, if any.
cannotCompute :: Response
cannotCompute = serverError "cannot compute changes"

-- | The declaration diff crashed. The reason is on stderr.
cannotDiff :: Response
cannotDiff = serverError "cannot diff declaration"

notFoundBody :: Generation -> Response
notFoundBody g = jsonWith status404 (encodeChangesNotFound g)

-- | Which side the request names.
data QuerySide = QueryBase | QueryHead

-- | The params of api\/changes\/decl.
data DeclQuery = DeclQuery
  { side :: QuerySide,
    module_ :: ModuleRefText,
    decl :: RenderedId,
    line :: Maybe Line
  }

-- | A module ref as the client sends it (D-44).
newtype ModuleRefText = ModuleRefText Text

-- | See Note [Changes route]. 'Nothing': a 400.
declQuery :: ByteString -> Maybe DeclQuery
declQuery query = do
  side <-
    param "side" >>= \case
      "head" -> Just QueryHead
      "base" -> Just QueryBase
      _ -> Nothing
  m <- param "module"
  d <- param "decl"
  l <- case lookup "line" params of
    Nothing -> Just Nothing
    Just v -> Just <$> (lineNumber =<< v)
  Just
    DeclQuery
      { side = side,
        module_ = ModuleRefText m,
        decl = RenderedId d,
        line = l
      }
  where
    params = parseQueryReplacePlus False query
    param :: ByteString -> Maybe Text
    param k = case lookup k params of
      Just (Just bytes) -> either (const Nothing) Just (Text.Encoding.decodeUtf8' bytes)
      _ -> Nothing
    -- Digits only, from 1. Short, so no overflow.
    lineNumber bytes
      | not (BS.null bytes),
        BS.length bytes <= 9,
        Char8.all isDigit bytes,
        Just (n, _) <- Char8.readInt bytes,
        n >= 1 =
          Just (Line (fromIntegral n))
      | otherwise = Nothing

pick :: QuerySide -> Pair a -> a
pick s p = case s of
  QueryBase -> p.base
  QueryHead -> p.head

-- | Find the entry, diff it, encode. See Note [Changes route].
declAnswer ::
  FilesApi ->
  DiffRoutes ->
  Whitespace ->
  ChangesReady ->
  Pair Snapshot ->
  DeclQuery ->
  IO Response
declAnswer api r ws ready snaps q =
  case found of
    Nothing -> pure (notFoundBody generation)
    Just target -> withRequest snaps.head.index $ do
      result <- try @SomeException $ do
        body <- encodeDeclAnswer generation <$> diffView (r.declDiff ws) ws target
        _ <- evaluate (LBS.length body)
        pure (cbor body)
      case result of
        Right resp -> pure resp
        Left e
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> do
              logInfo api.logger $
                "haskell-reviewer: cannot diff declaration "
                  <> moduleText
                  <> "@"
                  <> declText
                  <> ": "
                  <> exceptionMessage e
              pure cannotDiff
  where
    generation = snaps.head.generation
    ModuleRefText moduleText = q.module_
    RenderedId declText = q.decl
    found = do
      m <- resolveModuleRef (pick q.side snaps).modules moduleText
      ts <- Map.lookup DeclKey {module_ = m, id = q.decl} (pick q.side ready.decls)
      let starts l t = startsAt l (pick q.side t.sides)
      pure $ case q.line of
        Just l | t : _ <- filter (starts l) (NonEmpty.toList ts) -> t
        _ -> NonEmpty.head ts

-- | The side's extent starts on this line.
startsAt :: Line -> Maybe DeclSide -> Bool
startsAt l = \case
  Just s -> (NonEmpty.head s.extent.parts).span.startLine == l
  Nothing -> False

-- | Both sides' lines and their diff. The lines come from the guard,
-- forced in its limit: none if it ran out first.
diffView ::
  (Pair Tokens -> Pair [DeclLine] -> IO GuardedDeclDiff) ->
  Whitespace ->
  DeclTarget ->
  IO DeclView
diffView diff ws target = do
  let cut s = declLines s.text s.extent
      none = Pair {base = IntMap.empty, head = IntMap.empty}
  d <- diff (maybe noTokens (.tokens) <$> target.sides) (maybe [] cut <$> target.sides)
  let (ls, marks, runs) = case d of
        DeclDiffDone x m -> (x.lines, m, DeclRuns x.runs)
        DeclDiffTimedOut (Just l) -> (l, none, DeclTooSlow)
        DeclDiffTimedOut Nothing -> (Pair {base = [], head = []}, none, DeclTooSlow)
      side s l m = SideLines {path = s.path, lines = l, marks = m}
  pure
    DeclView
      { whitespace = ws,
        sides =
          Pair
            { base = side <$> target.sides.base <*> pure ls.base <*> pure marks.base,
              head = side <$> target.sides.head <*> pure ls.head <*> pure marks.head
            },
        diff = runs
      }
