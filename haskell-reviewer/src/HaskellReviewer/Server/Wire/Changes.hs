-- | The Changes view: GET api\/changes (D-386) and api\/changes\/decl
-- (D-387). See Note [Changes view] and Note [Declaration answer].
module HaskellReviewer.Server.Wire.Changes
  ( -- * Types
    ChangesView (..),
    EntryView (..),
    DeclView (..),
    SideLines (..),
    DeclRuns (..),

    -- * Bodies
    encodeChanges,
    encodeChangesPending,
    encodeDeclAnswer,
    encodeChangesNotFound,

    -- * Shared
    kindName,

    -- * Warm-up
    coveringChanges,
    coveringDecls,
    warmUpChangesWire,
  )
where

import Control.Exception (evaluate)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding qualified as Encoding
import Data.ByteString.Lazy qualified as LBS
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set
import Data.Text (Text)
import HaskellReviewer.Core.Code (CodeClass (..), CodeToken (..))
import HaskellReviewer.Core.DeclSimilarity (SimToken (..), scoreValue, similarity)
import HaskellReviewer.Core.Decls (Extent (..), Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.LineDiff (Op (..), Run (..), Whitespace (..))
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
    FamFlavour (..),
    FormKey (..),
    Link (..),
    ModuleMove (..),
    ModuleOther (..),
    NotParsedOn (..),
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
import HaskellReviewer.Core.SemanticDiff.Components
  ( MergedKey (..),
    MergedModuleOther (..),
    MergedMove (..),
    MergedNotice (..),
    MergedOther (..),
  )
import HaskellReviewer.Core.SemanticDiff.DeclDiff
  ( CodeLineAt (..),
    ColRange (..),
    DeclLine (..),
    ElidedLines (..),
    LineMarks,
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
{"module":<module ref>,"id":"type:T"}: one module, the first copy's
for a file in several components (the entry's refs list them all). A ref:

> {"modules":["Data.Foo"],"path":"src/Data/Foo.hs","id":"val:f",
>  "kind":"type"|"class"|"method"|"faminst"|"datainst"|"instance"|"patsyn"|"value",
>  "lines":[3,7],"code":<code>|null,"marks":[0,4]}

kind: "faminst" is a type family instance, "datainst" a data family
instance (@data instance@ or @newtype instance@, D-406).

modules: module refs (D-44), from that side's module tree; more than
one for a file in several components (Note [Components] in
"HaskellReviewer.Core.SemanticDiff.Components"). lines: the first and
last line of the extent, docs included. code: the head, as on the module page but
with no links ([class, text], "sp" a space), for the entry's main side
(head, base for removed), and for both sides of a signature change;
else null. A value with no signature has the empty list. marks: the
indexes in code of the tokens that differ (Note [Head marks] in
"HaskellReviewer.Core.SemanticDiff.HeadMarks"), only for a signature
change. Entries of a module move have no code.

A notice:

> {"kind":"shared-keys","modules":[<module ref>],"id":"inst:Show:T",
>  "base":2,"head":2}
> {"kind":"renames-skipped","unitKind":"value","base":1200,"head":1300}
> {"kind":"module-moved","base":[<module ref>],"head":[<module ref>],
>  "entries":[<entry>]}

The module lists of a module move are each side's modules; its
entries' refs list them too.

Another change (Note [Other changes] in
"HaskellReviewer.Core.SemanticDiff.Other"):

> {"kind":"not-parsed","modules":[<ref>],"on":"base"|"head"|"both",
>  "basePath":p|null,"headPath":p|null}
> {"kind":"outside","modules":[<ref>],"basePath":p,"headPath":p,
>  "areas":[{"area":"file-pragmas"|"header"|"export-list"|"imports"
>           |"splice"|"other"|"no-token","side":"base"|"head","line":4}]}
> {"kind":"too-slow","modules":[<ref>],"basePath":p,"headPath":p}
> {"kind":"settings","package":"p"|null,"component":"lib"|null,
>  "count":3}
> {"kind":"file","status":"added"|"removed"|"modified"|"renamed",
>  "path":p,"oldPath":p|null}

A module ref in a notice or another change comes from head's module
tree if the module is on head, else base's; modules as in a ref. A
settings line with null package and component is for loose modules. A
file path is the head path (base for removed); oldPath only for
renamed.
-}

{- Note [Declaration answer]

GET api/changes/decl (Note [Changes route] in
"HaskellReviewer.Server.Changes"), as CBOR. Pending: as api/changes.
Then:

> {"generation":1,"kind":"ready","ignoreWhitespace":false,
>  "base":<side>|null,"head":<side>|null,"diff":<diff>}

A side is null when the entry has none (added: base). Else:

> {"path":"src/A.hs",
>  "lines":[{"kind":"code","line":5,"text":"f :: Int","marks":[[6,9]]},
>           {"kind":"elided","count":2}]}

the lines of the extent, as in Note [Declaration diff] in
"HaskellReviewer.Core.SemanticDiff.DeclDiff" ([] in the rare case
that cutting them passed the time limit: then the diff is too-slow).
A code line's marks: the column ranges of its tokens that differ from
its paired line (Note [Line marks] there), [from, to], code points
from 1, end exclusive, as api/source's runs. Often []: equal lines,
lines with no pair, too slow. The diff:

> {"kind":"lines","runs":[["equal",1],["delete",1],["insert",2]]}
> {"kind":"too-slow"}

Runs as in api/diff, over these lines: each item counts as one, an
elided one too. A missing side is no lines. No highlight: the client
has the tokens from api/source. Marks are here: they need the tokens
of both sides.

No such entry (or module): a 404 with JSON

> {"generation":1,"kind":"not-found","what":"entry"}
-}

-- | What the ready answer says, besides the generation.
data ChangesView = ChangesView
  { -- | Each side's modules, for the module refs.
    modules :: Pair ModuleIndex,
    entries :: [EntryView],
    notices :: [MergedNotice],
    others :: [MergedOther]
  }

-- | An entry, its other modules and its heads, by side. See Note
-- [Changes view].
data EntryView = EntryView
  { entry :: Entry,
    -- | As in 'HaskellReviewer.Core.SemanticDiff.Components.MergedEntry'.
    also :: Pair [ModuleId],
    heads :: Pair (Maybe HeadCode)
  }

-- | What api\/changes\/decl says, besides the generation. See Note
-- [Declaration answer].
data DeclView = DeclView
  { whitespace :: Whitespace,
    sides :: Pair (Maybe SideLines),
    diff :: DeclRuns
  }

-- | One side of a declaration.
data SideLines = SideLines
  { path :: RelPath,
    lines :: [DeclLine],
    -- | By the index of the line in 'lines'.
    marks :: LineMarks
  }

-- | The diff, or why there is none.
data DeclRuns
  = DeclRuns [Run]
  | DeclTooSlow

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

-- | See Note [Declaration answer].
encodeDeclAnswer :: Generation -> DeclView -> LBS.ByteString
encodeDeclAnswer (Generation g) v =
  Cbor.cborBody . Cbor.obj $
    [ ("generation", Cbor.word64 g),
      ("kind", Cbor.text "ready"),
      ("ignoreWhitespace", Cbor.bool (v.whitespace == IgnoreWhitespace)),
      ("base", Cbor.nullable side v.sides.base),
      ("head", Cbor.nullable side v.sides.head),
      ("diff", diff v.diff)
    ]
  where
    side s =
      Cbor.obj
        [ ("path", path s.path),
          ("lines", Cbor.list id (zipWith (line s.marks) [0 ..] s.lines))
        ]
    line marks i = \case
      CodeLine c ->
        Cbor.obj
          [ kind "code",
            ("line", Cbor.int (lineNo c.line)),
            ("text", Cbor.text c.text),
            ("marks", Cbor.list mark (maybe [] NonEmpty.toList (IntMap.lookup i marks)))
          ]
      Elided (ElidedLines n) -> Cbor.obj [kind "elided", ("count", Cbor.int n)]
    mark r = Cbor.list Cbor.int [colNo r.start, colNo r.end]
    colNo (Col c) = fromIntegral c
    diff = \case
      DeclRuns rs -> Cbor.obj [kind "lines", ("runs", Cbor.list run rs)]
      DeclTooSlow -> Cbor.obj [kind "too-slow"]
    run r = Cbor.list id [Cbor.text (opName r.op), Cbor.int r.count]
    opName = \case
      Equal -> "equal"
      Delete -> "delete"
      Insert -> "insert"

-- | The 404 of api\/changes\/decl, as JSON:
-- @{"generation":1,"kind":"not-found","what":"entry"}@.
encodeChangesNotFound :: Generation -> LBS.ByteString
encodeChangesNotFound (Generation g) =
  Encoding.encodingToLazyByteString . Aeson.pairs $
    ("generation" .= g)
      <> ("kind" .= ("not-found" :: Text))
      <> ("what" .= ("entry" :: Text))

-- * Warm-up

-- | Every value of the answer: each change, link, kind, notice and
-- other, code and marks. For the warm-up and the golden test.
coveringChanges :: ChangesView
coveringChanges =
  ChangesView
    { modules = Pair {base = resolveWarmUpIndex, head = resolveWarmUpIndex},
      entries =
        [ EntryView
            { entry = Added (declRef modA TypeUnit typeT),
              also = noAlso,
              heads = onHead
            },
          -- A file in two components.
          EntryView
            { entry = Removed (declRef modA ClassUnit classC),
              also = Pair {base = [modB], head = []},
              heads = onBase
            },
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
        -- Shared files: other modules.
        [ MergedSharedKeys
            MergedKey
              { key = SharedKey {module_ = modA, id = instId, count = counts 2 3},
                also = [modB]
              },
          MergedSkipped SkippedKind {kind = ValueUnit, count = counts 1200 1300},
          MergedModuleMove
            MergedMove
              { move = ModuleMove {base = modA, head = modB, entries = movedEntry :| []},
                also = Pair {base = [modB], head = [modA]}
              }
        ],
      others =
        plainOthers
          <> [ MergedInModule
                 MergedModuleOther {other = bothOther OtherTooSlow, also = [modB]}
             ]
    }
  where
    plainOthers =
      [ inModule ModuleOther {module_ = modA, found = OnlyBase pathA},
        inModule ModuleOther {module_ = modB, found = OnlyHead pathB},
        both (NotParsed NotParsedOnBase),
        both (NotParsed NotParsedOnHead),
        both (NotParsed NotParsedOnBoth),
        both (OutsideUnits allAreas),
        both OtherTooSlow,
        MergedSettings
          SettingsGroup
            { owner = InComponent libW,
              count = 3
            },
        MergedSettings SettingsGroup {owner = LooseModules, count = 1},
        MergedFile (Renames.Added pathB),
        MergedFile (Renames.Removed pathA),
        MergedFile (Renames.Modified modifiedA),
        MergedFile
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
    instId = Inst InstanceKey {name = "Show", module_ = Nothing, head = keyHead "T a"}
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
       in EntryView {entry = Changed e, also = noAlso, heads = hs}
    noAlso = Pair {base = [], head = []}
    -- Both family kinds, for the warm-up and the vitest kind check; not
    -- a real pair.
    movedEntry =
      ChangedEntry
        { base = declRef modA (FamInstUnit TypeFamilyInst) (Named DType "F"),
          head = declRef modB (FamInstUnit DataFamilyInst) (Named DType "F"),
          change = MovedOrRenamedOnly,
          link = ByKey
        }
    both = inModule . bothOther
    bothOther f =
      ModuleOther
        { module_ = modA,
          found = Both BothOther {paths = Pair {base = pathA, head = pathB}, found = f}
        }
    inModule o = MergedInModule MergedModuleOther {other = o, also = []}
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

-- | Declaration answers with every value: each kind of line and diff,
-- a missing side, both whitespace modes. For the warm-up.
coveringDecls :: [DeclView]
coveringDecls =
  [ DeclView {whitespace = ws, sides = sides, diff = d}
  | ws <- [KeepWhitespace, IgnoreWhitespace],
    sides <- [both, Pair {base = Nothing, head = Just one}],
    d <- [DeclRuns [Run Equal 1, Run Delete 1, Run Insert 2], DeclTooSlow]
  ]
  where
    both = Pair {base = Just one, head = Just one}
    one =
      SideLines
        { path = p,
          lines = [code 1 "f :: A", elided, code 4 "f = 1"],
          marks = IntMap.fromList [(0, ColRange {start = Col 6, end = Col 7} :| [])]
        }
    elided = Elided (ElidedLines 2)
    code n t = CodeLine CodeLineAt {line = Line n, text = t}
    p = case relPathFromSegments ["src", "A.hs"] of
      Just x -> x
      Nothing -> error "coveringDecls: bad path"

-- | Encode 'coveringChanges', 'coveringDecls', a pending answer and the
-- 404, on one thread, before request threads do (Q-RTS-BLACKHOLE).
warmUpChangesWire :: IO ()
warmUpChangesWire = do
  _ <- evaluate (LBS.length (encodeChanges (Generation 1) coveringChanges))
  mapM_ (evaluate . LBS.length . encodeDeclAnswer (Generation 1)) coveringDecls
  _ <- evaluate (LBS.length (encodeChangesNotFound (Generation 1)))
  let w = Waiting {ready = 1, total = 2}
  _ <- evaluate (LBS.length (encodeChangesPending (Generation 1) w))
  pure ()

-- * Internal

entry :: Pair ModuleIndex -> EntryView -> Cbor.Encoding
entry idx v = case v.entry of
  Added r -> oneSided "added" Pair {base = Nothing, head = Just (onHead r)}
  Removed r -> oneSided "removed" Pair {base = Just (onBase r), head = Nothing}
  Changed c -> changedEntry idx v.also v.heads c
  where
    onHead r = ref idx.head v.also.head r v.heads.head
    onBase r = ref idx.base v.also.base r v.heads.base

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

-- | A changed entry, with these other modules and heads.
changedEntry ::
  Pair ModuleIndex ->
  Pair [ModuleId] ->
  Pair (Maybe HeadCode) ->
  ChangedEntry ->
  Cbor.Encoding
changedEntry idx also heads c =
  Cbor.obj
    [ ("change", Cbor.text name),
      ("docsAlso", Cbor.bool (docs == DocsChangedToo)),
      ("moved", Cbor.bool (isMoved c)),
      ("renamed", Cbor.bool (isRenamed c)),
      ("link", link idx c.link),
      ("base", ref idx.base also.base c.base heads.base),
      ("head", ref idx.head also.head c.head heads.head)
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

-- | A ref, with its other modules and its head if it has one.
ref :: ModuleIndex -> [ModuleId] -> DeclRef -> Maybe HeadCode -> Cbor.Encoding
ref idx also r h =
  Cbor.obj
    [ ("modules", Cbor.list (Cbor.text . moduleRef idx) (r.module_ : also)),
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

-- | A unit kind on the wire.
kindName :: UnitKind -> Text
kindName = \case
  TypeUnit -> "type"
  ClassUnit -> "class"
  MethodUnit -> "method"
  FamInstUnit TypeFamilyInst -> "faminst"
  FamInstUnit DataFamilyInst -> "datainst"
  InstanceUnit _ -> "instance"
  PatSynUnit -> "patsyn"
  ValueUnit -> "value"

notice :: Pair ModuleIndex -> MergedNotice -> Cbor.Encoding
notice idx = \case
  MergedSharedKeys m ->
    let k = m.key
     in Cbor.obj
          [ kind "shared-keys",
            ("modules", Cbor.list (Cbor.text . eitherRef idx) (k.module_ : m.also)),
            ("id", Cbor.text (renderDeclId k.id)),
            ("base", Cbor.int k.count.base),
            ("head", Cbor.int k.count.head)
          ]
  MergedSkipped k ->
    Cbor.obj
      [ kind "renames-skipped",
        ("unitKind", Cbor.text (kindName k.kind)),
        ("base", Cbor.int k.count.base),
        ("head", Cbor.int k.count.head)
      ]
  MergedModuleMove mm ->
    let m = mm.move
     in Cbor.obj
          [ kind "module-moved",
            ("base", Cbor.list (Cbor.text . moduleRef idx.base) (m.base : mm.also.base)),
            ("head", Cbor.list (Cbor.text . moduleRef idx.head) (m.head : mm.also.head)),
            ( "entries",
              Cbor.list
                (changedEntry idx mm.also noHeads)
                (NonEmpty.toList m.entries)
            )
          ]
  where
    -- Entries of a module move have no heads.
    noHeads = Pair {base = Nothing, head = Nothing}

other :: Pair ModuleIndex -> MergedOther -> Cbor.Encoding
other idx = \case
  MergedInModule merged -> inModuleOther idx merged
  MergedSettings g ->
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
  MergedFile c ->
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
    packageText (PackageName p) = p

-- | An Other change in a module.
inModuleOther :: Pair ModuleIndex -> MergedModuleOther -> Cbor.Encoding
inModuleOther idx merged = case m.found of
  OnlyBase p -> notParsed "base" (Just p) Nothing
  OnlyHead p -> notParsed "head" Nothing (Just p)
  Both b -> case b.found of
    NotParsed on ->
      notParsed (onName on) (Just b.paths.base) (Just b.paths.head)
    OutsideUnits as ->
      Cbor.obj $
        kind "outside"
          : inModule b
            <> [("areas", Cbor.list area (NonEmpty.toList as))]
    OtherTooSlow -> Cbor.obj (kind "too-slow" : inModule b)
  where
    m = merged.other
    moduleField =
      ("modules", Cbor.list (Cbor.text . eitherRef idx) (m.module_ : merged.also))
    notParsed on b h =
      Cbor.obj
        [ kind "not-parsed",
          moduleField,
          ("on", Cbor.text on),
          ("basePath", Cbor.nullable path b),
          ("headPath", Cbor.nullable path h)
        ]
    inModule b =
      [ moduleField,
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
