-- | GET api\/changes: the Changes view (D-386). See Note [Changes
-- route].
module HaskellReviewer.Server.Changes
  ( -- * Route
    changesApp,

    -- * Warm-up
    warmUpChangesRoute,
  )
where

import Control.Concurrent.STM (atomically)
import Control.Exception (evaluate)
import Data.ByteString.Lazy qualified as LBS
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Server.Api (cannotList, cbor, serverError)
import HaskellReviewer.Server.Diff (DiffRoutes (..))
import HaskellReviewer.Server.Security (methodNotAllowed, notFound)
import HaskellReviewer.Server.Wire.Changes (encodeChangesPending)
import HaskellReviewer.Session.Changes
  ( ChangesNow (..),
    ChangesReady (..),
    Waiting (..),
    changesNowSTM,
  )
import HaskellReviewer.Session.Diff (DiffProblem (..), awaitDiff)
import HaskellReviewer.Session.Live (DiffLive (..))
import HaskellReviewer.Session.Snapshot (Snapshot (..), awaitSnapshot, firstGeneration)
import Network.HTTP.Types (methodGet)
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
            ChangesPending w ->
              awaitSnapshot live.sides.head >>= \case
                Right snap -> respond (cbor (encodeChangesPending snap.generation w))
                Left _ -> respond cannotList

-- | The pending body and the errors, built once on one thread
-- (Q-RTS-BLACKHOLE).
warmUpChangesRoute :: IO ()
warmUpChangesRoute = do
  let w = Waiting {ready = 0, total = 1}
  _ <- evaluate (LBS.length (encodeChangesPending firstGeneration w))
  _ <- evaluate cannotList
  _ <- evaluate cannotCompute
  pure ()

-- * Internal

-- | No answer. The reason is on stderr, if any.
cannotCompute :: Response
cannotCompute = serverError "cannot compute changes"
