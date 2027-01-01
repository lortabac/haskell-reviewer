{-# LANGUAGE StrictData #-}

-- | Which modules changed between the two sides of a diff, so they are
-- indexed first (SPEC §10.2, D-317). Pure. See Note [Changed modules].
module HaskellReviewer.Core.Changed
  ( -- * Keys
    ModuleKey (..),
    moduleKey,
    moduleKeys,
    forceModuleKey,

    -- * Facts read
    FactsRead (..),
    noFactsRead,
    factsOf,
    factsToRead,

    -- * Changed
    changedModules,
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import HaskellReviewer.Core.Cpp.Facts (FactsUsed (..))
import HaskellReviewer.Core.Git (ObjectId (..))
import HaskellReviewer.Core.IndexQueue (Job (..), indexJobs)
import HaskellReviewer.Core.Modules (HaskellFile (..), ModuleId, ModuleIndex (..))
import HaskellReviewer.Core.Parser
  ( ParseSettings,
    forceParseSettings,
    moduleParseSettings,
    sameCore,
    sameParse,
  )
import HaskellReviewer.Core.RelPath (RelPath)
import HaskellReviewer.Core.Sides (Pair (..))

{- Note [Changed modules]

SPEC §10.2, D-317, D-430. Modules are paired by 'ModuleId' across the
sides. A module is changed if:

- it is on one side only (added or removed), or
- its blob differs, or its 'ParseSettings' differ in something its
  text can use (extensions, CPP flags, ...: a .cabal change). That is
  'sameParse', the rule of the parse cache: a package counts only if
  CPP asked for it (Note [Package facts] in
  "HaskellReviewer.Core.Cpp.Facts").

What CPP asked for is in the text. 'factsToRead' picks the texts to
read: modules on both sides whose settings differ only in package facts.
It picks base's text, and head's too unless the blobs are equal. The
caller reads them ('FactsRead') before anything is shown. The module
markers use the same answer ("HaskellReviewer.Core.Markers"). A text it
could not read counts as using every package.

A blob we don't know ('Nothing', a disk side) counts as changed: the
safe side. A module moved by hs-source-dirs with the same blob and
settings is not changed: its parse is the same.

Limits: a module that is a symlink is keyed by the link's own blob,
so a change in its target alone doesn't mark it. Nor does a change in
a file it #includes. It is only a priority, so both are fine.
-}

-- | What a module's parse depends on.
data ModuleKey = ModuleKey
  { -- | 'Nothing': not known (a disk side).
    blob :: Maybe ObjectId,
    settings :: ParseSettings
  }
  deriving (Eq, Show)

-- | Every module of the index that needs a parse, with its key, in
-- background order.
moduleKeys :: (RelPath -> Maybe ObjectId) -> ModuleIndex -> [(ModuleId, ModuleKey)]
moduleKeys blobOf idx = [(job.id, moduleKey blobOf idx job) | job <- indexJobs idx]

-- | One module's key.
moduleKey :: (RelPath -> Maybe ObjectId) -> ModuleIndex -> Job -> ModuleKey
moduleKey blobOf idx job =
  ModuleKey
    { blob = blobOf job.file.path,
      settings = moduleParseSettings idx.ghc job.settings job.file
    }

-- | Force the key fully: parse workers compare keys in STM
-- (Q-RTS-BLACKHOLE).
forceModuleKey :: ModuleKey -> ()
forceModuleKey k =
  maybe () (\(ObjectId t) -> t `seq` ()) k.blob `seq` forceParseSettings k.settings

-- * Facts read

-- | The package facts some modules use, on either side. Only needed for
-- the modules of 'factsToRead'.
newtype FactsRead = FactsRead (Map ModuleId FactsUsed)
  deriving (Eq, Show)

-- | Nothing read: every package fact counts.
noFactsRead :: FactsRead
noFactsRead = FactsRead Map.empty

-- | The facts a module uses. Not read: all of them.
factsOf :: FactsRead -> ModuleId -> FactsUsed
factsOf (FactsRead m) i = Map.findWithDefault AnyFact i m

-- | The modules whose text we must read to know if their settings
-- changed, per side. In the order given. See Note [Changed modules].
factsToRead :: Pair [(ModuleId, ModuleKey)] -> Pair [ModuleId]
factsToRead keys =
  Pair
    { head = [i | (i, h, b) <- unsure, not (sameBlob h b)],
      base = [i | (i, _, _) <- unsure]
    }
  where
    unsure =
      [ (i, h, b)
      | (i, h) <- keys.head,
        Just b <- [Map.lookup i base],
        -- Same core, but not equal: the facts differ.
        h.settings /= b.settings,
        sameCore h.settings b.settings
      ]
    base = Map.fromList keys.base

-- * Changed

-- | Surely the same text. An unknown blob is never the same.
sameBlob :: ModuleKey -> ModuleKey -> Bool
sameBlob a b = isJust a.blob && a.blob == b.blob

-- | The changed modules of each side, in the order given. See Note
-- [Changed modules].
changedModules :: FactsRead -> Pair [(ModuleId, ModuleKey)] -> Pair [ModuleId]
changedModules facts keys =
  Pair {head = changedIn keys.head keys.base, base = changedIn keys.base keys.head}
  where
    changedIn these others =
      let other = Map.fromList others
       in [i | (i, k) <- these, not (same i k (Map.lookup i other))]
    same i k = \case
      Just o -> sameBlob k o && sameParse (factsOf facts i) k.settings o.settings
      Nothing -> False
