-- | GET api\/changes\/affected (D-393), as JSON. See Note [Affected
-- answer].
module HaskellReviewer.Server.Wire.Affected
  ( -- * Bodies
    encodeAffected,
    encodeAffectedPending,

    -- * Warm-up
    coveringAffected,
    warmUpAffectedWire,
  )
where

import Control.Exception (evaluate)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding qualified as Encoding
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import HaskellReviewer.Core.Decls (Extent (..), Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.Modules (ModuleId (..), ModuleIndex, moduleRef)
import HaskellReviewer.Core.Names
  ( DeclId (..),
    DeclNs (..),
    InstanceKey (..),
    keyHead,
    renderDeclId,
  )
import HaskellReviewer.Core.Project
  ( ComponentName (..),
    ModuleName (..),
    PackageName (..),
  )
import HaskellReviewer.Core.References (RefTarget (..))
import HaskellReviewer.Core.RelPath (relPathFromSegments, relPathText)
import HaskellReviewer.Core.ResolveWarmUp (resolveWarmUpIndex)
import HaskellReviewer.Core.SemanticDiff (FormKey (..), UnitKind (..))
import HaskellReviewer.Core.SemanticDiff.Affected
  ( AffectedList (..),
    AffectedUser (..),
    EntryKey (..),
    NamedUse (..),
    ScanSide (..),
    Use (..),
    Why (..),
    pickSide,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Server.Wire.Changes (kindName)
import HaskellReviewer.Session.Changes (Waiting (..))
import HaskellReviewer.Session.Snapshot (Generation (..))

{- Note [Affected answer]

GET api/changes/affected, as JSON. Pending, as api/changes:

> {"generation":1,"kind":"pending","ready":12,"total":40}

Then:

> {"generation":1,"kind":"ready","partial":false,"total":540,
>  "users":[<user>]}

the first 1000 of total users, in order (Note [Affected] in
"HaskellReviewer.Core.SemanticDiff.Affected"). partial: a scanned side
was still indexing, or a module read wasn't ready. A user:

> {"side":"head"|"base","modules":["Callers"],"path":"sem/src/Callers.hs",
>  "id":"val:useSig","kind":"value",
>  "lines":[3,7],"line":5,"guess":false,
>  "uses":[{"id":"val:sigF","module":"Sig","why":"signature",
>           "entry":{"module":"Sig","id":"val:sigF"}}]}

side: where it was found, head if both. modules: module refs (D-44) on
that side, several for a file in several components. path: its file
on that side (null only if the module has none: never for a parsed
one). kind: as in api/changes. lines: the first and last line of its
extent there. line: its first use. guess: every use was a heuristic
resolution.

uses: each name once. id and module: the name used, on the side it
was found (a constructor's id for a nested name). why: "signature",
"removed", "moved", "renamed". entry: the /changes entry, as its hash
has it: its main ref's first module (head, base for removed) and id.
-}

-- | See Note [Affected answer]. The module refs come from each side's
-- modules.
encodeAffected :: Generation -> Pair ModuleIndex -> AffectedList -> LBS.ByteString
encodeAffected (Generation g) idx a =
  Encoding.encodingToLazyByteString . Aeson.pairs $
    ("generation" .= g)
      <> ("kind" .= ("ready" :: Text))
      <> ("partial" .= a.partial)
      <> ("total" .= a.total)
      <> Encoding.pair "users" (Encoding.list user a.users)
  where
    refOn s = moduleRef (pickSide s idx)
    user u =
      Aeson.pairs $
        ("side" .= sideText u.side)
          <> ("modules" .= map (refOn u.side) (NonEmpty.toList u.modules))
          <> ("path" .= fmap relPathText u.path)
          <> ("id" .= renderDeclId u.id)
          <> ("kind" .= kindName u.kind)
          <> ("lines" .= [lineNo first, lineNo final])
          <> ("line" .= lineNo u.line)
          <> ("guess" .= u.guess)
          <> Encoding.pair "uses" (Encoding.list use (NonEmpty.toList u.uses))
      where
        parts = NonEmpty.toList u.extent.parts
        first = (NonEmpty.head u.extent.parts).span.startLine
        final = maximum [p.span.endLine | p <- parts]
    use n =
      Aeson.pairs $
        ("id" .= renderDeclId n.target.decl)
          <> ("module" .= refOn n.side n.target.module_)
          <> ("why" .= whyText n.use.why)
          <> Encoding.pair "entry" (entry n.use.entry)
    entry e =
      Aeson.pairs $
        ("module" .= refOn e.side e.module_) <> ("id" .= renderDeclId e.decl)

-- | See Note [Affected answer].
encodeAffectedPending :: Generation -> Waiting -> LBS.ByteString
encodeAffectedPending (Generation g) w =
  Encoding.encodingToLazyByteString . Aeson.pairs $
    ("generation" .= g)
      <> ("kind" .= ("pending" :: Text))
      <> ("ready" .= w.ready)
      <> ("total" .= w.total)

-- * Warm-up

-- | An answer with every value: both sides, each why, a guess, a file
-- in two components, a missing path. Its modules are the warm-up
-- index's. For the warm-up and the golden test.
coveringAffected :: AffectedList
coveringAffected =
  AffectedList
    { partial = True,
      total = 4,
      users =
        [ AffectedUser
            { side = ScanHead,
              modules = modA :| [modB],
              path = Just pathA,
              id = Named DVal "user",
              kind = ValueUnit,
              extent = extent 3 7,
              line = Line 5,
              guess = False,
              uses =
                sig "f" :| [renamed, moved]
            },
          AffectedUser
            { side = ScanBase,
              modules = modB :| [],
              path = Nothing,
              id =
                Inst InstanceKey {name = "Show", module_ = Nothing, head = keyHead "T"},
              kind = InstanceUnit WrittenForm,
              extent = extent 9 11,
              line = Line 10,
              guess = True,
              uses = removed :| []
            }
        ]
    }
  where
    modA = ComponentModule (PackageName "w") Lib (ModuleName "Defs")
    modB = LooseModule pathB
    pathA = relPath ["w", "src", "Defs.hs"]
    pathB = relPath ["w", "src", "Unlisted.hs"]
    relPath segs = case relPathFromSegments segs of
      Just p -> p
      Nothing -> error "coveringAffected: bad path"
    extent a b = mkExtent (part a a DocPart :| [part (a + 1) b BodyPart])
    part x y r = Part {span = Span (Line x) (Col 1) (Line y) (Col 8), role = r}
    key s m d = EntryKey {side = s, module_ = m, decl = d}
    val = Named DVal
    sig n = use ScanHead modA (val n) WhySignature (key ScanHead modA (val n))
    renamed =
      let new = key ScanHead modB (Named DType "New")
       in use ScanBase modA (Named DCon "Old") WhyRenamed new
    moved = use ScanBase modB (val "m") WhyMoved (key ScanHead modA (val "m"))
    removed = use ScanBase modA (val "gone") WhyRemoved (key ScanBase modA (val "gone"))
    use s m d w e =
      NamedUse
        { side = s,
          target = RefTarget {module_ = m, decl = d},
          use = Use {why = w, entry = e}
        }

-- | Encode 'coveringAffected' and a pending answer, on one thread,
-- before request threads do (Q-RTS-BLACKHOLE).
warmUpAffectedWire :: IO ()
warmUpAffectedWire = do
  let idx = Pair {base = resolveWarmUpIndex, head = resolveWarmUpIndex}
  _ <- evaluate (LBS.length (encodeAffected (Generation 1) idx coveringAffected))
  let w = Waiting {ready = 1, total = 2}
  _ <- evaluate (LBS.length (encodeAffectedPending (Generation 1) w))
  pure ()

-- * Internal

sideText :: ScanSide -> Text
sideText = \case
  ScanHead -> "head"
  ScanBase -> "base"

whyText :: Why -> Text
whyText = \case
  WhySignature -> "signature"
  WhyRemoved -> "removed"
  WhyMoved -> "moved"
  WhyRenamed -> "renamed"

lineNo :: Line -> Int
lineNo (Line n) = fromIntegral n
