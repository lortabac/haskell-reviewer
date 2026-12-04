-- | The Changes view: GET api\/changes (D-386). See Note [Changes view].
module HaskellReviewer.Server.Wire.Changes
  ( -- * Types
    ChangesView (..),
    EntryView (..),

    -- * Bodies
    encodeChanges,
    encodeChangesPending,

    -- * Warm-up
    coveringChanges,
    warmUpChangesWire,
  )
where

import Control.Exception (evaluate)
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set
import Data.Text (Text)
import HaskellReviewer.Core.Code (CodeClass (..), CodeToken (..))
import HaskellReviewer.Core.DeclSimilarity (SimToken (..), scoreValue, similarity)
import HaskellReviewer.Core.Decls (Extent (..), Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.Modules (ModuleId (..), ModuleIndex (..), moduleRef)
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
import HaskellReviewer.Core.Project qualified as Project
import HaskellReviewer.Core.RelPath (RelPath, relPathFromSegments, relPathText)
import HaskellReviewer.Core.Renames qualified as Renames
import HaskellReviewer.Core.ResolveWarmUp (resolveWarmUpIndex)
import HaskellReviewer.Core.SemanticDiff
  ( Area (..),
    AreaChange (..),
    BothFound (..),
    BothOther (..),
    Change (..),
    ChangedEntry (..),
    ComponentRef (..),
    DeclRef (..),
    DocsAlso (..),
    Entry (..),
    EntryChange (..),
    FormKey (..),
    Link (..),
    ModuleMove (..),
    ModuleOther (..),
    NotParsedOn (..),
    Notice (..),
    Other (..),
    OtherFound (..),
    SettingsGroup (..),
    SettingsOwner (..),
    SharedKey (..),
    SideLine (..),
    SkippedKind (..),
    StrategyKey (..),
    UnitKind (..),
    isMoved,
    isRenamed,
  )
import HaskellReviewer.Core.SemanticDiff.HeadMarks (HeadCode (..))
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Similarity qualified as Similarity
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens (TokenClass (..))
import HaskellReviewer.Server.Cbor qualified as Cbor
import HaskellReviewer.Server.Wire.Page (tokenClassName)
import HaskellReviewer.Session.Changes (Waiting (..))
import HaskellReviewer.Session.Snapshot (Generation (..))

{- Note [Changes view]

GET api/changes, as CBOR. In JSON terms, while some changed module is
not indexed yet:

> {"generation":1,"kind":"pending","ready":12,"total":40}

ready and total count the changed modules of both sides. Then:

> {"generation":1,"kind":"ready","entries":[<entry>],
>  "notices":[<notice>],"others":[<other>]}

in the core's order (Note [Semantic diff] in
"HaskellReviewer.Core.SemanticDiff"). An entry:

> {"change":"added"|"removed"|"signature"|"body"|"docs"|"formatting"
>           |"moved-or-renamed",
>  "docsAlso":false,"moved":false,"renamed":false,
>  "link":null|{"kind":"by-key"}|{"kind":"inferred","score":85}
>        |{"kind":"follows","renames":[{"base":<name>,"head":<name>}]},
>  "base":<ref>|null,"head":<ref>|null}

docsAlso only with signature or body. moved and renamed: the two refs
are in other modules, or have other ids. link is null for added and
removed. A score is 0 to 100, rounded down. A name is
{"module":<module ref>,"id":"type:T"}. A ref:

> {"modules":["Data.Foo"],"path":"src/Data/Foo.hs","id":"val:f",
>  "kind":"type"|"class"|"method"|"faminst"|"instance"|"patsyn"|"value",
>  "lines":[3,7],"code":<code>|null,"marks":[0,4]}

modules: module refs (D-44), from that side's module tree; a list for
a file in several components, but always one item until T05b merges
components. lines: the first and last line of
the extent, docs included. code: the head, as on the module page but
with no links ([class, text], "sp" a space), for the entry's main side
(head, base for removed), and for both sides of a signature change;
else null. A value with no signature has the empty list. marks: the
indexes in code of the tokens that differ (Note [Head marks] in
"HaskellReviewer.Core.SemanticDiff.HeadMarks"), only for a signature
change. Entries of a module move have no code.

A notice:

> {"kind":"shared-keys","module":<module ref>,"id":"inst:Show:T",
>  "base":2,"head":2}
> {"kind":"renames-skipped","unitKind":"value","base":1200,"head":1300}
> {"kind":"module-moved","base":<module ref>,"head":<module ref>,
>  "entries":[<entry>]}

Another change (Note [Other changes] in
"HaskellReviewer.Core.SemanticDiff.Other"):

> {"kind":"not-parsed","module":<ref>,"on":"base"|"head"|"both",
>  "basePath":p|null,"headPath":p|null}
> {"kind":"outside","module":<ref>,"basePath":p,"headPath":p,
>  "areas":[{"area":"file-pragmas"|"header"|"export-list"|"imports"
>           |"splice"|"other"|"no-token","side":"base"|"head","line":4}]}
> {"kind":"too-slow","module":<ref>,"basePath":p,"headPath":p}
> {"kind":"settings","package":"p"|null,"component":"lib"|null,
>  "count":3}
> {"kind":"file","status":"added"|"removed"|"modified"|"renamed",
>  "path":p,"oldPath":p|null}

A module ref in a notice or another change comes from head's module
tree if the module is on head, else base's. A settings line with null
package and component is for loose modules. A file path is the head
path (base for removed); oldPath only for renamed.
-}

-- | What the ready answer says, besides the generation.
data ChangesView = ChangesView
  { -- | Each side's modules, for the module refs.
    modules :: Pair ModuleIndex,
    entries :: [EntryView],
    notices :: [Notice],
    others :: [Other]
  }

-- | An entry and its heads, by side. See Note [Changes view].
data EntryView = EntryView
  { entry :: Entry,
    heads :: Pair (Maybe HeadCode)
  }

-- | See Note [Changes view].
encodeChanges :: Generation -> ChangesView -> LBS.ByteString
encodeChanges (Generation g) v =
  Cbor.cborBody . Cbor.obj $
    [ ("generation", Cbor.word64 g),
      ("kind", Cbor.text "ready"),
      ("entries", Cbor.list (entry v.modules) v.entries),
      ("notices", Cbor.list (notice v.modules) v.notices),
      ("others", Cbor.list (other v.modules) v.others)
    ]

-- | See Note [Changes view].
encodeChangesPending :: Generation -> Waiting -> LBS.ByteString
encodeChangesPending (Generation g) w =
  Cbor.cborBody . Cbor.obj $
    [ ("generation", Cbor.word64 g),
      ("kind", Cbor.text "pending"),
      ("ready", Cbor.int w.ready),
      ("total", Cbor.int w.total)
    ]

-- * Warm-up

-- | Every value of the answer: each change, link, kind, notice and
-- other, code and marks. For the warm-up and the golden test.
coveringChanges :: ChangesView
coveringChanges =
  ChangesView
    { modules = Pair {base = resolveWarmUpIndex, head = resolveWarmUpIndex},
      entries =
        [ EntryView {entry = Added (declRef modA TypeUnit typeT), heads = onHead},
          EntryView {entry = Removed (declRef modA ClassUnit classC), heads = onBase},
          changed (Compared (SignatureChanged DocsChangedToo)) ByKey sameId withMarks,
          changed (Compared (SignatureChanged DocsSame)) ByKey sameId bothNoMarks,
          changed (Compared (BodyChanged DocsChangedToo)) ByKey sameId onHead,
          changed (Compared (BodyChanged DocsSame)) ByKey sameId onHead,
          changed (Compared DocsChanged) ByKey sameId onHead,
          changed (Compared FormattingOnly) ByKey methods noSig,
          changed MovedOrRenamedOnly (Inferred score) renamedId onHead,
          changed MovedOrRenamedOnly (FollowsRenames (renamePair :| [])) instances onHead
        ],
      notices =
        [ SharedKeys SharedKey {module_ = modA, id = instId, count = counts 2 3},
          RenamesSkipped SkippedKind {kind = ValueUnit, count = counts 1200 1300},
          ModuleMoved ModuleMove {base = modA, head = modB, entries = movedEntry :| []}
        ],
      others =
        [ InModule ModuleOther {module_ = modA, found = OnlyBase pathA},
          InModule ModuleOther {module_ = modB, found = OnlyHead pathB},
          both (NotParsed NotParsedOnBase),
          both (NotParsed NotParsedOnHead),
          both (NotParsed NotParsedOnBoth),
          both (OutsideUnits allAreas),
          both OtherTooSlow,
          SettingsOnly
            SettingsGroup
              { owner = InComponent libW,
                count = 3
              },
          SettingsOnly SettingsGroup {owner = LooseModules, count = 1},
          FileOther (Renames.Added pathB),
          FileOther (Renames.Removed pathA),
          FileOther (Renames.Modified modifiedA),
          FileOther
            ( Renames.Renamed
                Renames.RenamedFile
                  { from = pathA,
                    to = pathB,
                    score = Similarity.maxScore,
                    step = Renames.ExactStep,
                    exec = Renames.SameExec
                  }
            )
        ]
    }
  where
    -- Modules of the warm-up index: refs in their short form.
    modA = ComponentModule (PackageName "w") Lib (ModuleName "Defs")
    modB = LooseModule pathB
    pathA = relPath ["w", "src", "Defs.hs"]
    pathB = relPath ["w", "src", "Unlisted.hs"]
    -- Fixed, good paths.
    relPath segs = case relPathFromSegments segs of
      Just p -> p
      Nothing -> error "coveringChanges: bad path"
    extent a b =
      mkExtent
        ( Part {span = Span (Line a) (Col 1) (Line a) (Col 10), role = DocPart}
            :| [ Part
                   { span = Span (Line (a + 1)) (Col 1) (Line b) (Col 8),
                     role = HeadPart
                   }
               ]
        )
    declRef m k i =
      DeclRef
        { module_ = m,
          path = if m == modA then pathA else pathB,
          id = i,
          kind = k,
          extent = extent 3 7
        }
    score = similarity (map Word ["a", "b", "c", "d", "e"]) (map Word ["a", "b", "c"])
    libW = ComponentRef {package = PackageName "w", component = Lib}
    modifiedA = Renames.ModifiedFile {path = pathA, note = Nothing}
    instId = Inst InstanceKey {name = "Show", head = keyHead "T a"}
    typeT = Named DType "T"
    classC = Named DClass "C"
    counts b h = Pair {base = b, head = h}
    twice m k i = Pair {base = declRef m k i, head = declRef m k i}
    sameId = twice modA ValueUnit (Named DVal "f")
    methods = twice modA MethodUnit (Named DVal "m")
    renamedId =
      Pair
        { base = declRef modA PatSynUnit (Named DPat "P"),
          head = declRef modB PatSynUnit (Named DPat "Q")
        }
    instances =
      Pair
        { base = declRef modA (InstanceUnit (ClauseForm (ViaKey ["V", "a"]))) instId,
          head = declRef modA (InstanceUnit (StandaloneForm StockKey)) instId
        }
    renamePair =
      Pair
        { base = declRef modA TypeUnit typeT,
          head = declRef modA TypeUnit (Named DType "U")
        }
    changed c l p hs =
      let e = ChangedEntry {base = p.base, head = p.head, change = c, link = l}
       in EntryView {entry = Changed e, heads = hs}
    movedEntry =
      ChangedEntry
        { base = declRef modA FamInstUnit (Named DType "F"),
          head = declRef modB FamInstUnit (Named DType "F"),
          change = MovedOrRenamedOnly,
          link = ByKey
        }
    both f =
      InModule
        ModuleOther
          { module_ = modA,
            found = Both BothOther {paths = Pair {base = pathA, head = pathB}, found = f}
          }
    allAreas = areaAt FilePragmas 1 :| zipWith areaAt [HeaderArea ..] [2 ..]
    areaAt a n =
      AreaChange {area = a, first = if even n then OnHead (Line n) else OnBase (Line n)}
    tok k t = CodeToken {kind = Tok k, text = t, link = Nothing, outer = 0}
    sp = CodeToken {kind = Space, text = " ", link = Nothing, outer = 0}
    code = [tok VarId "f", sp, tok ReservedOp "::", sp, tok ConId "Int"]
    headCode ms = Just HeadCode {code = code, marks = ms}
    onHead = Pair {base = Nothing, head = headCode []}
    onBase = Pair {base = headCode [], head = Nothing}
    withMarks = Pair {base = headCode [4], head = headCode [0, 4]}
    bothNoMarks = Pair {base = headCode [], head = headCode []}
    -- A value with no signature.
    noSig = Pair {base = Nothing, head = Just HeadCode {code = [], marks = []}}

-- | Encode 'coveringChanges' and a pending answer, on one thread,
-- before request threads do (Q-RTS-BLACKHOLE).
warmUpChangesWire :: IO ()
warmUpChangesWire = do
  _ <- evaluate (LBS.length (encodeChanges (Generation 1) coveringChanges))
  let w = Waiting {ready = 1, total = 2}
  _ <- evaluate (LBS.length (encodeChangesPending (Generation 1) w))
  pure ()

-- * Internal

entry :: Pair ModuleIndex -> EntryView -> Cbor.Encoding
entry idx v = case v.entry of
  Added r ->
    oneSided "added" Pair {base = Nothing, head = Just (ref idx.head r v.heads.head)}
  Removed r ->
    oneSided "removed" Pair {base = Just (ref idx.base r v.heads.base), head = Nothing}
  Changed c -> changedEntry idx v.heads c

-- | An added or removed entry: no flags, no link, the ref on its side.
oneSided :: Text -> Pair (Maybe Cbor.Encoding) -> Cbor.Encoding
oneSided change refs =
  Cbor.obj
    [ ("change", Cbor.text change),
      ("docsAlso", Cbor.bool False),
      ("moved", Cbor.bool False),
      ("renamed", Cbor.bool False),
      ("link", Cbor.null_),
      ("base", Cbor.nullable id refs.base),
      ("head", Cbor.nullable id refs.head)
    ]

-- | A changed entry, with these heads.
changedEntry :: Pair ModuleIndex -> Pair (Maybe HeadCode) -> ChangedEntry -> Cbor.Encoding
changedEntry idx heads c =
  Cbor.obj
    [ ("change", Cbor.text name),
      ("docsAlso", Cbor.bool (docs == DocsChangedToo)),
      ("moved", Cbor.bool (isMoved c)),
      ("renamed", Cbor.bool (isRenamed c)),
      ("link", link idx c.link),
      ("base", ref idx.base c.base heads.base),
      ("head", ref idx.head c.head heads.head)
    ]
  where
    (name, docs) = case c.change of
      Compared (SignatureChanged d) -> ("signature", d)
      Compared (BodyChanged d) -> ("body", d)
      Compared DocsChanged -> ("docs", DocsSame)
      Compared FormattingOnly -> ("formatting", DocsSame)
      MovedOrRenamedOnly -> ("moved-or-renamed", DocsSame)

link :: Pair ModuleIndex -> Link -> Cbor.Encoding
link idx = \case
  ByKey -> Cbor.obj [kind "by-key"]
  Inferred s -> Cbor.obj [kind "inferred", ("score", Cbor.int (percent s))]
  FollowsRenames rs ->
    Cbor.obj
      [ kind "follows",
        ( "renames",
          Cbor.list
            rename
            (NonEmpty.toList rs)
        )
      ]
  where
    rename r = Cbor.obj [("base", name idx.base r.base), ("head", name idx.head r.head)]
    percent s = floor (100 * scoreValue s)
    name i r =
      Cbor.obj
        [ ("module", Cbor.text (moduleRef i r.module_)),
          ("id", Cbor.text (renderDeclId r.id))
        ]

-- | A ref, with its head if it has one.
ref :: ModuleIndex -> DeclRef -> Maybe HeadCode -> Cbor.Encoding
ref idx r h =
  Cbor.obj
    [ ("modules", Cbor.list Cbor.text [moduleRef idx r.module_]),
      ("path", path r.path),
      ("id", Cbor.text (renderDeclId r.id)),
      ("kind", Cbor.text (kindName r.kind)),
      ("lines", Cbor.list Cbor.int [lineNo first, lineNo final]),
      ("code", Cbor.nullable (Cbor.list token . (.code)) h),
      ("marks", Cbor.list Cbor.int (maybe [] (.marks) h))
    ]
  where
    parts = NonEmpty.toList r.extent.parts
    first = (NonEmpty.head r.extent.parts).span.startLine
    final = maximum [p.span.endLine | p <- parts]
    token t = Cbor.list Cbor.text [tokenClassName t.kind, t.text]

kindName :: UnitKind -> Text
kindName = \case
  TypeUnit -> "type"
  ClassUnit -> "class"
  MethodUnit -> "method"
  FamInstUnit -> "faminst"
  InstanceUnit _ -> "instance"
  PatSynUnit -> "patsyn"
  ValueUnit -> "value"

notice :: Pair ModuleIndex -> Notice -> Cbor.Encoding
notice idx = \case
  SharedKeys k ->
    Cbor.obj
      [ kind "shared-keys",
        ("module", Cbor.text (eitherRef idx k.module_)),
        ("id", Cbor.text (renderDeclId k.id)),
        ("base", Cbor.int k.count.base),
        ("head", Cbor.int k.count.head)
      ]
  RenamesSkipped k ->
    Cbor.obj
      [ kind "renames-skipped",
        ("unitKind", Cbor.text (kindName k.kind)),
        ("base", Cbor.int k.count.base),
        ("head", Cbor.int k.count.head)
      ]
  ModuleMoved m ->
    Cbor.obj
      [ kind "module-moved",
        ("base", Cbor.text (moduleRef idx.base m.base)),
        ("head", Cbor.text (moduleRef idx.head m.head)),
        ( "entries",
          Cbor.list
            (changedEntry idx Pair {base = Nothing, head = Nothing})
            (NonEmpty.toList m.entries)
        )
      ]

other :: Pair ModuleIndex -> Other -> Cbor.Encoding
other idx = \case
  InModule m -> case m.found of
    OnlyBase p -> notParsed m "base" (Just p) Nothing
    OnlyHead p -> notParsed m "head" Nothing (Just p)
    Both b -> case b.found of
      NotParsed on ->
        notParsed m (onName on) (Just b.paths.base) (Just b.paths.head)
      OutsideUnits as ->
        Cbor.obj $
          kind "outside"
            : inModule m b
              <> [("areas", Cbor.list area (NonEmpty.toList as))]
      OtherTooSlow -> Cbor.obj (kind "too-slow" : inModule m b)
  SettingsOnly g ->
    let (package, component) = case g.owner of
          InComponent c ->
            (Just (packageText c.package), Just (Project.renderComponentName c.component))
          LooseModules -> (Nothing, Nothing)
     in Cbor.obj
          [ kind "settings",
            ("package", Cbor.nullable Cbor.text package),
            ("component", Cbor.nullable Cbor.text component),
            ("count", Cbor.int g.count)
          ]
  FileOther c ->
    let (status, old) = case c of
          Renames.Added _ -> ("added", Nothing)
          Renames.Removed _ -> ("removed", Nothing)
          Renames.Modified _ -> ("modified", Nothing)
          Renames.Renamed r -> ("renamed", Just r.from)
     in Cbor.obj
          [ kind "file",
            ("status", Cbor.text status),
            ("path", path (Renames.changePath c)),
            ("oldPath", Cbor.nullable path old)
          ]
  where
    moduleField m = ("module", Cbor.text (eitherRef idx m.module_))
    notParsed m on b h =
      Cbor.obj
        [ kind "not-parsed",
          moduleField m,
          ("on", Cbor.text on),
          ("basePath", Cbor.nullable path b),
          ("headPath", Cbor.nullable path h)
        ]
    inModule m b =
      [ moduleField m,
        ("basePath", path b.paths.base),
        ("headPath", path b.paths.head)
      ]
    onName = \case
      NotParsedOnBase -> "base"
      NotParsedOnHead -> "head"
      NotParsedOnBoth -> "both"
    area a =
      Cbor.obj
        [ ("area", Cbor.text (areaName a.area)),
          ("side", Cbor.text side),
          ("line", Cbor.int (lineNo l))
        ]
      where
        (side, l) = case a.first of
          OnHead x -> ("head", x)
          OnBase x -> ("base", x)
    packageText (PackageName p) = p

areaName :: Area -> Text
areaName = \case
  FilePragmas -> "file-pragmas"
  HeaderArea -> "header"
  ExportList -> "export-list"
  Imports -> "imports"
  SpliceArea -> "splice"
  OtherText -> "other"
  NoTokenText -> "no-token"

-- | Head's ref if the module is on head, else base's.
eitherRef :: Pair ModuleIndex -> ModuleId -> Text
eitherRef idx m
  | Set.member m idx.head.ids = moduleRef idx.head m
  | otherwise = moduleRef idx.base m

kind :: Text -> (Text, Cbor.Encoding)
kind k = ("kind", Cbor.text k)

path :: RelPath -> Cbor.Encoding
path = Cbor.text . relPathText

lineNo :: Line -> Int
lineNo (Line n) = fromIntegral n
