# BUGS — adversarial QA of M0–M3

Black-box pass over everything M0, M1, M2 and M3 ship. The spec is the
oracle, not the code and not the tests. Nothing here comes from reading the
implementation, except where a finding says so.

- Revision tested: `d464d79` (master). Binary built from it, unmodified.
- Method: run the real binary, drive it over the CLI and the HTTP API.
  Temporary git repos under `/tmp` are the fixtures. No browser was
  available, so the UI itself was not clicked: the API payloads, the served
  shell and the client source were checked instead.
- Scope: M0–M3. Out of scope: LLM (§6, M6/M7), HIE and the precise tier
  (§3, §11.4.6, M8), the expanded diff (§4.6, M4), M5 items (full CPP,
  `--flag`, dependency links).
- Eight testers in parallel, one area each: CLI, HTTP/security, diff core,
  working-tree side, URL/API surface, Markdown, docs/links/highlighting,
  scale and real projects. Then one independent review pass that tried to
  refute every finding: one was withdrawn, one was promoted to a bug and several were reworded.
  Every finding below was reproduced at least twice.

- Re-check, 2026-12-01, on master `1928e25`: every finding run again by
  hand, and the source read for the causes. All four bugs reproduce. I-1,
  I-2 and N-5 were withdrawn (moved to the end, ids kept, so the numbering
  has gaps); B-1, B-4, I-7 and I-8 got a "Re-check" note. N-6 was only
  re-run on identical sides.

Totals: **10 bugs (B-5 to B-10 found later, in M4 and the UI work), 6 spec inconsistencies, 6 nits.**

## How to reproduce

Every repro uses the same shape:

```sh
export HOME=$(mktemp -d) GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
export GIT_AUTHOR_NAME=T GIT_AUTHOR_EMAIL=t@e GIT_COMMITTER_NAME=T GIT_COMMITTER_EMAIL=t@e
export GIT_AUTHOR_DATE='2026-01-01T00:00:00 +0000' GIT_COMMITTER_DATE="$GIT_AUTHOR_DATE"
BIN=path/to/haskell-reviewer
$BIN --no-open --port 8290 --idle-exit 0 [--diff REV]     # token on the "serving at" line
T=<token>; curl -s -H 'Host: 127.0.0.1:8290' "http://127.0.0.1:8290/$T/api/..."
```

CBOR routes are decoded with `dev/CborJson.hs` (`make cbor-json`). `git
status` is the oracle for the working tree, `git diff --histogram` and
`git diff -M` for the diff.

---

# Bugs

## B-1. A size-only change is reported clean; `git status` says modified

**Harm: a file `git status` lists as modified is missing from the changed
list.** Its clean bytes equal the index blob, so no content is hidden (see
the re-check note).

- spec: §11.4.1 "We compare each index entry's stat data with `lstat`: file
  type and exec bit (a change there is dirty), **size (a change is dirty,
  as in git**; with a recorded size of 0 it makes a candidate), mtime,
  ctime, inode and owner." D-318 names the test explicitly: "a size change
  with the same clean bytes … our lister, then `git status
  --porcelain=v2`. **Never clean where git says dirty**." D-318 also states
  the rule on its own: "A size change (recorded size not 0) is dirty
  without comparing, as git (`git status` says `M` then even if the clean
  bytes match); it is still hashed for its id".

- repro (no attribute involved, only `core.autocrlf`):

  ```sh
  git init -q -b main . && git config core.autocrlf true
  printf 'a\nb\n' > p.hs && git add -A && git commit -qm base
  sleep 1 && printf 'a\r\nb\r\n' > p.hs      # recorded size 4, disk size 6
  git hash-object --path=p.hs p.hs; git rev-parse :p.hs   # identical: clean bytes
  cp -a . /tmp/copy                           # so the oracle can't refresh the index
  $BIN --no-open --port 8296 --idle-exit 0 --diff HEAD
  curl -s -H 'Host: 127.0.0.1:8296' "http://127.0.0.1:8296/$T/api/diff-files"   # files: []
  curl -s -H 'Host: 127.0.0.1:8296' "http://127.0.0.1:8296/$T/api/diff/p.hs"    # status "unchanged"
  cd /tmp/copy && git status --porcelain                                        # " M p.hs"
  ```

- observed: `{"generation":1,…,"files":[]}` and `status:"unchanged"`,
  `runs:[["equal",2]]`. `git status` says ` M p.hs`. Reproduced by two
  testers and by the reviewer, and in a 324-cell matrix (3 `core.autocrlf`
  values × 9 attributes × 4 disk forms × 3 actions): **54 cells where the
  tool says clean and git says modified**, including plain files with no
  attribute under `core.autocrlf=true`/`input` (8 cells), `text=set` (4),
  and `text=auto`/`eol=lf`/`eol=crlf`/`text` (42). No cell with different
  clean bytes was ever missed (0/324), so this is only about the size rule.
  The tool does not touch `.git/index`, so the answer is stable across runs.
- expected: dirty, i.e. the file listed as `modified`.
- reading of the spec: §11.4.1's earlier bullet, "A file on disk can differ
  from its blob and still be unchanged (CRLF, `ident`, encodings, LFS)",
  argues the other way for these very bytes. But that sentence is about the
  blob-vs-disk bytes; the size sentence is unconditional, and D-318 states
  it with git as the reference and calls the mismatch a test failure. Pick
  one and make the code agree.
- Re-check: reproduces. `checkEntry` does say `Modified` for the size
  change; the file is lost later, in `samePathChange` (`Core/Renames.hs`),
  which drops a pair whose blob ids are equal. Following
  git here gives a listed file whose diff is all equal lines, which is what
  B-4 complains about. So B-1 and B-4 are one decision: list what
  `git status` lists, or list what differs in content.
- Fixed: we follow git, as §11.4.1 and D-318 say. A working-tree file
  with a new size but the index's clean bytes carries `statDirty`, and
  `samePathChange` says modified for it even with the same id. A file
  staged then put back is still compared by content, as `git diff REV`.
  The repro now lists `p.hs` as modified, with a "line endings" note
  (D-372). B-4 is fixed too (D-375).

## B-2. A file that disappears between listing and read: 404 on one route, 200 on two

- spec: §11.6.2 "A module or source file that doesn't exist is a 404 with a
  small JSON body (D-166, D-265); other errors are plain text." D-265: "a
  path not listed, `%2F`, a bad segment or a **gone file**: 404
  `{generation, kind: not-found, what: file}`". D-166: "Module route 404s
  (unknown or ambiguous ref, no ref at all, a `%2F` in a segment, **file
  gone**) carry a JSON body `{generation, kind: not-found, what: module}`".

- repro (browse mode; file listed at the current generation, removed before
  the read):

  ```sh
  cp src/Hadd.hs src/Tmp1.hs     # in a cabal project, add Tmp1 to exposed-modules
  curl -X POST -H "Origin: http://127.0.0.1:$P" -H 'Content-Type: application/json' \
       -d '{}' "/$T/api/reload"
  rm src/Tmp1.hs
  curl -i "/$T/api/source/tree/src/Tmp1.hs"   # 200, highlight "lexed", runs
  curl -i "/$T/api/module/tree/Tmp1"          # 200, parse "parsed"
  curl -i "/$T/api/file/tree/src/Tmp1.hs"     # 404 (see below)
  ```

- observed, twice each and also with a cold cache (never requested before
  deletion), for a file replaced by a directory or by a FIFO, and after
  `chmod 000`: `api/source` and `api/module` answer **200** with the parse
  they had cached; `api/markdown` and `api/diff` answer the documented
  `404 {"generation":…,"kind":"not-found","what":"file"}`; `api/file`
  answers `404` with a plain `not found` body.
- expected: the 404 JSON of D-265/D-166 on `api/source` and `api/module`
  too. (`api/file`'s plain `not found` is the route-level shape D-166
  keeps, so it is not wrong; the defect is the 200s.)
- why it matters: the source view takes its text from `api/file` and its
  runs from `api/source` (§11.6.2). Here it gets runs and a 404 for the
  text: a source page that cannot render, instead of a "not found" notice.
- Fixed: the index keeps the parse, so both routes served it. Now they
  read the file again before answering from the index (`whenThere` in
  `Server/Api.hs`), as `api/file` does. Gone, or now a symlink: the 404
  JSON. Unreadable (`chmod 000`): 500 `cannot read file`, as D-265 says.
  A file read from a blob (commit sides, clean working-tree files) isn't
  read again: it can't change. `api/refs` had the same gap for its home
  module; it does the same check now (`stillThere`), so a gone home
  module is a 404 `what: module`, as D-294 says.

## B-3. Code inside Haddock comments is not highlighted

- spec: §5.6 "It applies to the full-source, inline-source, diff and
  expanded-diff views, **and to docs signatures and code inside Haddock
  text (D-300)**."
- repro:

  ```sh
  cat > src/Hadd.hs <<'EOF'
  -- | Header with code:
  --
  -- @
  -- sample x = area (Circle x)
  -- @
  --
  -- Inline: @Int@ and @area@.
  module Hadd where

  -- | A value with @Int@ code.
  bigValue :: Int
  bigValue = 1
  EOF
  curl … "/$T/api/module/tree/Hadd" | cborjson
  ```

- observed: both the block and the inline spans come back as
  `{"kind":"code","inlines":[{"kind":"text","text":"sample x = area (Circle x)\n"}]}`
  and `{"kind":"code","inlines":[{"kind":"text","text":"Int"}]}`: plain
  text, no class anywhere in the payload. Markdown `listing` blocks do carry
  `pieces` with a class, and `web/src/docs/RichText.tsx` renders `listing`
  through `pieces()` but `code` through `inlines()`, so there is nothing to
  colour.
- expected: the code in `@…@` carries the §5.6 classes, as fenced `haskell`
  blocks and docs signatures already do.
- note: `Code`/`CodeBlock` in `Core/RichText.hs` hold `[Inline]`; only
  `CodeListing` holds `[Piece]`. No fixture covers Haddock code, which is
  how the gap survived the tests.
- Fixed (D-373): `@…@` code, block and inline, is lexed when the page is
  encoded (`colourCode` in `Core/CodeColour.hs`, the same lexer as
  Markdown blocks). Its plain text comes as `{kind: token, class, text}`;
  names inside stay links. `RichText.tsx` draws a token with the `hl-*`
  class. `>>>` examples are still plain.

---

## B-4. A clean file is reported modified under `core.autocrlf`, with a diff that is entirely equal

**Harm: the diff view lists a changed file that has no change in it.**

- spec: §11.4.1 "A file on disk can differ from its blob and still be
  unchanged (CRLF, `ident`, encodings, LFS)." and "So is a file whose `text`
  or `crlf` attribute is set or unset, when reading it as the value
  (`text=set`, which `check-attr` prints the same way and git reads as no
  action) **would clean its bytes differently**." With `core.autocrlf` on,
  the fallback reading converts exactly like the attribute reading does, so
  the two agree and the file is clean. D-318's rule text says the same:
  "Never clean where git says dirty" is about the other direction, and its
  test list admits dirty-where-git-clean only for the cells where the
  readings differ (`crlf.t` with `autocrlf=false`, `lfs.bin`).
- repro:

  ```sh
  git init -q -b main . && git config core.autocrlf true
  printf '*.t text\n' > .gitattributes
  printf 'l1\r\nl2\r\n' > p.t && git add -A && git commit -qm base
  sleep 1 && touch p.t                       # racy, so the tool hashes it
  $BIN --no-open --port 8295 --idle-exit 0 --diff HEAD
  curl … "/$T/api/diff-files"     # [{"path":"p.t","status":"modified",…}]
  curl … "/$T/api/diff/p.t"       # {"status":"modified","diff":{"runs":[["equal",2]]}}
  cp -a . /tmp/copy && (cd /tmp/copy && git status --porcelain)   # empty
  git hash-object --path=p.t p.t; git rev-parse :p.t              # identical
  ```

- observed: listed as `modified`, and the diff served for it is two equal
  lines. `git status` is empty and the clean bytes equal the index blob.
  Reproduced in 8 cells (`text` and `text=set`, disk CRLF or CRLF+BOM,
  under `core.autocrlf=true`/`input`), twice each, by two testers.
- expected: clean. With `autocrlf=false` the same bytes are legitimately
  dirty ("the two readings differ"), so only the `autocrlf`-on cells are
  wrong.
- Re-check: reproduces. But D-318 already lists "a touched CRLF file under
  plain `text`" under known differences from git, with no `autocrlf`
  condition, so this is half documented. Cause: `eolSure` (`Core/Eol.hs`)
  compares the possible clean forms of each reading. The `text` reading has
  one form, the `autocrlf` (auto) reading has two (it depends on CRLF in
  the index blob), so they never compare equal, even when the blob settles
  it.
- Fixed (D-375): when only the index blob can settle the readings, we
  read it and compare again. No CRLF in the blob: both readings convert,
  so the file is clean. The repro now gives `files: []` and `status:
  "unchanged"`. With CRLF in the blob the readings still differ: dirty,
  as `git status` says.

## B-5. Resolve property: an exact answer changes once all modules are ready

**Harm: a link or reference can point to one declaration while modules
load, then to another one.** Not found by the QA pass above: the 9.12 test
loop hit it during M4/T02 (2026-12-03). It reproduces on master, so it
predates M4.

- test: `ResolveTest.hs:130`, "exact stays exact once modules are ready"
  (Hedgehog). It says an `Exact` answer given while some modules are
  pending stays the same once all are ready.
- repro (any GHC, from `haskell-reviewer/`):

  ```sh
  TASTY_NO_CREATE=true $TEST_BIN -p '/exact stays exact once modules are ready/' \
    --hedgehog-replay '64:c2Ba10CbAcBeK5lBdEd3 Seed 3111897838184912406 6264038605346730155'
  ```

- observed: while one module is pending, a name resolves `Exact` to
  `con:T0` in M2. Once all modules are ready it resolves `Exact` to
  `type:T0` in M0. Fails every time with this seed; random runs pass
  (5 × 1000 clean).
- expected: the same exact answer, or no exact answer while pending.
- Seen again in M4/T04a's 9.12 loop (2026-12-04) with another seed:
  `--hedgehog-replay '99:bA2cBa3CbAd2EfDgFhCbEd3B6 Seed 174617114959773618 8368065708378723343'`.
- cause: a real Resolve bug. The token is in `import M1 hiding (T0)`. If
  M1's set has no type T0, `lookupImportItem` falls back to constructor T0
  (D-254). While M0 is pending, M1's set has no type T0 yet (M1 re-exports
  M0), so the fallback gave `Exact con:T0`. Ready, M0's `type:T0` wins. A
  pending module can replace the answer, not only add a candidate, so
  D-252 did not cover it.
- Fixed (D-413): while the set has open home parts, that fallback is
  `Heuristic` with the open reasons (`NotReady` here), still linking to
  the constructor. Both seeds pass now. Pending: `Heuristic [not-ready]
  con:T0`; ready: `Exact type:T0`. Once the set has no open home parts,
  the answer is exact; with no type T0 it is `Exact con:T0`.
- Random runs rarely hit this shape (200000 passed before the fix), so
  unit tests pin it: `ResolveTest.hs`,
  `hidingConPending` (the shrunk program, run through the property) and
  `hidingConCase` (source text: pending, splice, ready, no type T).

## B-6. Haddock parser crash on a table right after a code block

**Harm: a doc comment can crash the parse of its page.** Not found by the
QA pass above: the 9.12 test loop hit it during M4/T04a (2026-12-04). It
reproduces on master, so it predates M4.

- test: `HaddockTest.hs:80`, "any text: no crash, every link http(s)"
  (Hedgehog); the unit tests `HaddockTest.hs:345-354` pin the input.
- repro (any GHC, from `haskell-reviewer/`):

  ```sh
  TASTY_NO_CREATE=true $TEST_BIN -p '/any text: no crash, every link http/' \
    --hedgehog-replay '100:bDeDe3GfEgU Seed 15024542393479719512 9948186093760881623'
  ```

  The seed made the crash input before T21. T21 changed the generator
  (`tricky`), so it no longer does: use the unit tests above.

- observed: `parseDoc` on `"@\r\n+---+\n@+---+\n|a|\n"` throws
  `Data.Text.index: index 4 is too large`. The input has a CRLF and a grid
  table; see cause.
- expected: no crash: the text is rendered somehow.
- cause: not the CRLF (`\r` is dropped first). A table border on the same
  line as the `@` that closes a code block (`@+---+`). haddock-library
  starts a table there and takes a shorter row (`|a|`), then indexes past
  its end. `"@\nx\n@ +---+\n|a|\n"` crashes too.
- Fixed (D-412): `badTable` drops one leading `@` before it looks for a
  border, so such a comment is plain text. The module parses.

## B-7. Doc names: a constructor hit can change once modules are ready

**Harm: a doc link (`'T'`) can point to a constructor while modules load,
then to the type.** Found by reading during M4/T22, then by the property
once it compared `docNames` (M4/T23). Same kind as B-5; D-413 notes it.

- where: `docLookup` in `Resolve.hs`. A doc name `'T'` looks in the types,
  then in the constructors. A types miss while a module is not ready is
  only a guess (`MissGuess`), so a constructor hit won as `Exact`. Same
  hole for `'+'` (values, then types) and qualified names (the doc scope,
  then the full module names).
- repro (any GHC, from `haskell-reviewer/`): with the property changed to
  compare `docNames`, on the code before the fix:

  ```sh
  TASTY_NO_CREATE=true $TEST_BIN -p '/exact stays exact once modules are ready/' \
    --hedgehog-tests 20000 \
    --hedgehog-replay '18591:cBa9Ba2D4hFiGcD2 Seed 1719941435805287830 9144011248655122801'
  ```

  The run fails after 18591 tests and shrinks to the B-5 shape (doc name
  `'T0'`). So random runs hit it about 1 in 20000. Source shape: A has
  constructor T only, B has type T, U imports both and has a doc `'T'`.
  B pending: `Exact con:T` in A. Ready: `Exact type:T` in B.
- expected: the same exact answer once all modules are ready, or a
  `Heuristic` while pending.
- Fixed (D-414): a hit that comes after a miss with open parts (not
  ready, splices, ...) is `Heuristic` with those reasons, still linking
  to the hit. Pending: `Heuristic [not-ready] con:T`; ready: `Exact
  type:T`.
- Tests, all in `ResolveTest.hs`: `docsPending` (:1328, the shrunk
  program, run through `monotoneFor`), `docsPendingCase` (:1344, source
  text, pending and ready), `docsQualPending` (:1376, a qualified name,
  when an alias hides a module name), `docsOpPending` (:1395, the
  operator `'+'`), and the property, which now compares plain `'x'` doc
  names too. The seed above passes.

## B-8. Export subs: a pattern synonym hit can change once modules are ready

**Harm: a name in an export list can point to a pattern synonym while
modules load, then to a constructor.** Found by reading during M4/T22
review, run in M4/T23. Same kind as B-5 and B-7.

- where: `lookupChildren` in `ImportScope.hs`, for the subs of an export
  item.
- repro (unit test, GHC 9.12.4 accepts the program): I has `data T = C`;
  A is `module A (T) where import I`; B is `module B (T(..)) where import
  I`; P exports `pattern C`; U is `module U (T(C)) where` with `import A`,
  `import B`, `import P`. B pending: sub `C` is `Exact` pattern C in P.
  Ready: `Exact` constructor C in I (GHC agrees; without `import B` GHC
  rejects the export).
- cause: T comes from the ready A, but the child C comes from B
  (`childrenInScope` looks at every import). With B pending, there was no
  child C, so the pattern synonym fallback gave `Exact`. T's own open
  reasons (from A) are empty, so nothing told us B could matter.
- expected: the same exact answer, or a `Heuristic` while pending.
- Fixed (D-414): on that fallback, `lookupChildren` also returns the open
  reasons of every import in scope (whole, hiding and list). The answer
  is `Heuristic` with them, still linking to the pattern synonym. Ready:
  `Exact` constructor C.
- Tests: `ResolveTest.hs:1418`, `exportSubPending`.

## B-9. Export sets: an imported pattern synonym can be bundled too early

**Harm: a name that uses a re-exported type's pattern synonym can point to
the pattern synonym while modules load, then to the constructor.** Found
during M4/T23 planning, not fixed.

- where: `hitNames` (`Exports.hs:403`) and `bundleable` (`:416`).
- repro (source shape): the modules of B-8 plus V, `module V where import
  U; v = C`. B pending: `C` in V is `Exact` pattern C in P (U's export set
  bundles the imported pattern synonym under T while B is pending). Ready:
  `Exact` constructor C in I. Reproduced as a unit test in the T23
  review; no test kept yet.
- cause: the set of U has the pattern synonym under T until B is ready,
  then T's child C wins. This is the export-set sibling of B-8: the fix
  for B-8 is in the sub lookup and doesn't touch it.
- expected: the same exact answer, or a `Heuristic` while pending.
- No fix yet. A fix changes set contents (D-253, the differential model),
  so it needs its own plan. The generated modules of the property have no
  export list in U, so random runs don't hit it.

## B-10. The revisions popover's Home link loses focus

**Harm: a keyboard user who follows the link loses their place.** Found
during UI/T10, not fixed.

- where: the "N files changed outside ROOT" link in the revisions
  popover (`RevisionInfo.tsx`).
- repro: diff mode with changes outside ROOT, Tab to Revisions, open it,
  Enter on the link.
- cause: the link closes (hides) the popover, so the focused element is
  gone. Home only focuses its h1 after a reload.
- also: that link is a router `<A href="/" end>`, which can throw on a URL
  with a bad %-escape (`/docs/tree/%E0`; the router calls `decodeURI`).
- expected: focus goes to the h1 (or to the Revisions button).
- No fix yet. Small, but it needs a choice of where focus goes.

---

# Spec inconsistencies

Behaviour picks one side of two spec statements. These need a decision, not
a patch. Listed worst first.

## I-3. Error bodies: D-165 says plain text, §11.6.2 and D-166 say JSON

D-165: "one encoding per route, whatever the answer … Errors stay plain
text." §11.6.2: "A module or source file that doesn't exist is a 404 with a
small JSON body (D-166, D-265); other errors are plain text." Observed:
`api/module`, `api/source`, `api/markdown`, `api/diff`, `api/refs` answer
their not-found case with `application/json`; `api/file`'s route-level
not-found, a bad `ws` on `api/diff` (§11.6.2: "a bad `ws` is a plain 400")
and the token/Host rejections are plain text. That split is what D-166
describes, so D-165's blanket "errors stay plain text" is the stale
sentence: amend it.

## I-4. `--idle-exit` is capped at 10080 minutes and `--port` cannot be 0; neither range is documented

§2.1 special-cases only "`0` turns this off". Observed: `--idle-exit 10081`
(and `999999`) exit 2 with `invalid minutes: … (expected 0 to 10080)`;
`--idle-exit 10080` starts. `--port 0` exits 2
(`invalid port: 0 (expected 1 to 65535)`), although `0` is the conventional
"give me a free port", which is also the documented default. `--help` gives
no range for either. Either document the ranges in §2.1 and `--help`, or
accept `0`.

## I-5. "8 token classes", nine are listed and nine are on the wire

§5.6 lists keyword, type/constructor, variable, operator, literal, comment,
pragma, CPP-excluded and CPP-directive (nine); D-31 says "8 token classes".
The wire enum is 0..8, i.e. the nine. Fix D-31 (or merge two classes).

## I-6. Loose `.lhs`: "at least one code block" or "at least one `haskell` block"?

§2.3: "read the same way when it has no Bird or LaTeX code outside fenced
blocks and **at least one code block**". D-221: "**at least one ```haskell
block**". A loose `.lhs` whose only fence is ` ```python ` is read with
GHC's unlit and fails (`GHC-58481 parse error on input '#'`), i.e. D-221
wins. Under §2.3 it should be read as markdown-unlit and come out as an
empty module with the "no Haskell code block" warning.

## I-7. Markdown pages in diff mode: "browse mode only" or on both sides?

§4.2 ends the Markdown paragraph with "Browse mode only for now." and D-328
repeats it. But §5.1 puts "Markdown: the same file, the hash kept" in the
per-view table of the side switch, and §5.3 lets `3` open the diff from a
Markdown page. Observed: `api/markdown/head|base` render both commit sides
correctly (200/404 per side), so the feature exists and the "browse mode
only" sentence is stale.

Re-check: confirmed for the spec text. The "leftover" first reported here
(in diff mode the shell serves `/md/tree/…` and `/md/nosuchside/…` as a
page) is not about Markdown: the shell serves every client route for any
side (`/src/nosuchside/…`, `/docs/tree/…` too) and the page then shows
not-found. That is the gate of D-332.

## I-8. A dotted lookup on the module's own field carries no `record-dot` reason

§3: a guess carries its reasons, "ambiguous, not ready, not parsed,
Template Haskell, CPP, **record dot**, …". Observed: in the module that
declares `val`, `r.val` is a `decl` target labelled `["this-module"]` and
not exact; §4.4 puts "why it's a guess" in the hover card, and
`this-module` says nothing about dotted syntax.

Re-check: the same `r.val` in a module that imports the field's module
does get `["record-dot"]` (`Rec.hs` declares `data R = R { val :: Int }`,
`RecUse.hs` imports it: `g r = r.val`). So the reason is reachable; only
the same-module case loses it to `this-module`.

---

# Nits

## N-1. Warp's own 400s have no `Vary: Accept-Encoding`

D-169: "Every response gets `Vary: Accept-Encoding`." A request warp
rejects itself (bad header, oversized header) gets CSP,
`Referrer-Policy`, `nosniff` and `no-store` but no `Vary`. No body to
compress, so no harm.

## N-2. Repeating a flag says "Invalid option"

`--port 8306 --port 8307` exits 2 with "Invalid option `--port'". The
option is valid; the repetition is the problem. Same for `--diff`, `--ghc`,
`--trace-file`, `--no-open`, `--verbose`. `-h -h` prints help instead.

## N-3. `--ghc 99.99` is accepted

Only the `X.Y[.Z]` shape is checked, so a version no companion can ever
match starts the server silently. M8 concern, cheap to reject or warn.

## N-4. A git whose version cannot be read says "… : " and nothing

With `PATH` pointing at a `git` that prints nothing (`/bin/false`):
`cannot read the version of git at /tmp/fakebin/git: ` — trailing detail
empty. Exit code 2 is right (D-81); just say what happened.

## N-6. The base side's progress sits at 0 until head is done

On wire-server in diff mode `api/indexing/base` stayed `0/1972` while
`api/indexing/head` went 1190 → 1878, then both jumped to 1972 (seen by two
testers). Not a spec violation (§10.2 asks for the changed modules first),
but the header's summed progress (D-333) under-reports and then jumps, so
it cannot be used to estimate the wait.

## N-7. Start-up environment failures exit 2

§2.1: "`2` bad usage or invalid input (unknown revision, not a git repo
when `--diff` is given, unreadable ROOT)". Observed: a busy port, `--port
1` (`EACCES`), and an unwritable or directory `--trace-file` also exit 2
with a clear message (`cannot listen on 127.0.0.1:8303: Address already in
use`). Defensible (an unreadable ROOT is not bad usage either), but the
list in §2.1 does not mention them; add them.

---

# Withdrawn, or not confirmed

- **I-1. `api/search`, `api/refs`, `api/text-search`: which sides?**
  Reported as D-207/D-294 ("side `tree` only") against §4.7 and D-332 (the
  page's side). Withdrawn on re-check: D-207, D-294 and D-307 are each
  marked "Amended by D-313", and D-313 says these routes take the
  session's sides. The log keeps old entries and marks them. Behaviour
  checked under `--diff`: `head` 200, `base` 200, `tree` 404.
- **I-2. `filtered` is false in browse mode.** Reported as missing from
  §11.4.1. Withdrawn on re-check: the `filtered` sentence is in the
  "Working-tree side" bullet, and §11.4.1 defines that side as `--diff
  REV`; for browse mode it says "files are read from disk as they are",
  and D-318/D-319 say the same. Behaviour checked: `filtered:false` in
  browse mode, `true` under `--diff REV` for a dirty `filter=lfs` file.
  What is left is a product question, not a conflict: in browse mode a
  user can look at an LFS pointer with no note.
- **N-5. `via-splice` and `data-kinds` may be dead reason codes.**
  Withdrawn on re-check, both are easy to get. `data-kinds`: `x :: P Red`
  with `DataKinds`, `Red` a constructor imported from another module.
  `via-splice`: `y = $(litE (integerL (fromIntegral helper)))` with
  `helper` declared in the same module (GHC rejects it, stage restriction,
  but the tool only parses). The "silent guess" on `C {..}`
  did not reproduce for a pattern: in `s C {..} = ca + cb` the uses link
  as locals bound at the `..`, not as `field:C.ca`.
- **Pattern synonyms exported by their bare name show `exported:false`.**
  Reported as a bug, withdrawn after checking GHC: `module M (P1)` for a
  pattern synonym is rejected on 9.6/9.10/9.12/9.14 (`GHC-76037 Not in
  scope: type constructor or class 'P1'`), so there is no GHC answer to be
  wrong about. What is left is a *self*-contradiction for that invalid
  input: the declaration says `exported:false` while the same payload lists
  it in `exports` and `api/refs` returns an `export` row at the export
  item's span. All 24 valid export forms checked (bare values, bare
  selectors, `C (..)`, `C (C1, C2)`, `T (..)` with fields, `class C` vs
  `C (..)`, `type T`, `pattern P`, record pattern synonyms, operators,
  `module M` re-exports, instances, fixity, `foreign import`, role
  annotations, standalone kind signatures, `type`/`data family` and their
  instances) agree with GHC. A related note, not a bug: `Con (C1)` and
  `T (.., ff)` are accepted by the tool and compile with GHC (the second
  with a duplicate-export warning).
- **HEAD is exempt from the `Origin` check but 405 on most API routes.**
  Reported as a spec conflict, withdrawn on review: §11.6.1's clause is
  only about the *Origin* check, and each route's HEAD answer is written
  down in its own decision (D-80, D-81, D-207, D-294). Observed: HEAD
  answers on `api/session`, `/` and the assets (200, `Content-Length`, no
  body, no Origin check) and 405 with `Allow:` elsewhere. Consistent with
  the per-route rules.
- **Navigation while indexing above the §10.1 "within an indexed module <
  100 ms" target.** Measured p95 131/116/104/107 ms on wire-server during
  indexing, 8–10 ms after. Measured with eight testers on the same machine,
  so not a result: needs a `make bench` run on an idle machine before
  anyone calls it a miss (§10.3).
- **A port cannot be reused right after exit** (`EADDRINUSE`). Reported by
  one tester; not reproducible (restarted on the same port at once, twice).
  Likely the old process still held the socket.

---

# Coverage

What was checked and behaved. The detailed repro kits are disposable
(`/tmp/qa/<area>/`).

**CLI and lifecycle** (149 runs): the whole revspec matrix (`A..B`,
`A...B`, `REV`, empty end = HEAD, `..`-in-end / base-ending-`.` /
head-starting-`.` rejected with the usage text, `-`-leading revisions,
`HEAD@{0}`, `HEAD~0`, light and annotated tags, dotted tag names,
6000-char specs, control characters escaped in messages); every resolution
error with D-316's wording and the shallow-clone hints; first merge base on
a real criss-cross; no URL before the checks pass; stdout empty in all 149
runs; token 32 base64url chars, 47/47 distinct; Host rules; SIGTERM/SIGINT
and idle exits (0, 60 s, 84 s after a closed stream; `--idle-exit 0` never);
the treeless partial clone (URL, then 500 `cannot list files`); ROOT a
subdirectory with the outside count.

**Git layer** (§11.4.1, during review): exactly the 9 documented calls, no
`status`/`diff`/`hash-object`, the minimal environment with the four
`GIT_*` guards, a `git` planted in `ROOT/bin` not run and that `PATH` entry
dropped, `.git/index` byte-identical after a run, git 2.44.0 rejected and
2.44.1 accepted.

**HTTP, security, protocol**: strict token (404, no leak, headers intact on
every rejection); Host 403 on 19 variants including a raw HTTP/1.0 request
without one; Origin checked first, no CORS preflight answered; body cap
exact at 4095/4096 → 200 and 4097 → 413, chunked too; gzip switching
exactly at 860 bytes, honouring `gzip;q=0`, never the stream, decompression
byte-identical; CSP/`no-referrer`/`nosniff`/`no-store` on
200/400/403/404/405/413/415/500 and on the stream; hashed assets
`immutable`; traversal, `.git`, NUL, backslash and absolute static paths all
404; SSE `hello {}` → per-side `indexing` → `generation` before that
generation's indexing (never on open), 15.0015 s keep-alives,
Last-Event-ID ignored, clean EOF on exit, idle-exit only after the stream
closes.

**Diff core** (0 findings in ~4,500 line-diff pairs and ~7,000 requests):
line diff identical to `git diff --histogram` on 4,540 pairs (exhaustive
63×63 over {a,b}^≤5, compaction stress, 300 KB–1 MiB repetitive files) and
560 `?ws=ignore` pairs vs `git diff -w`; pairing identical to
`git diff -M`, including the exact-rename candidate quirk at 204/205
sources, 50 % inclusive / 49 % excluded, the unique-basename ≥ 75 % step,
the 1000² rename limit, the read budget, the 200 M span-merge budget, the
64 MiB score cap (exact pairing still works), untracked files taking part,
`similarity` = k for every k in 50…100; every `note` and kind (binary, too
large, symlink, submodule, not-local, too-slow at 2.01 s, type/mode change,
CRLF/BOM, filtered, "No changes in this file"); 404 body byte-identical to
`api/source`'s, bad `ws` plain 400, plain 404 in browse mode and for
`api/reload` on a range; the 100,000-row cap; `outside` 152 → 100 paths.

**Working-tree side** (324-cell matrix + hand-built trees): the changed set
against `git status`; ignore sources; `ident`, LFS and
`working-tree-encoding`; skip-worktree, sparse, intent-to-add, unmerged,
recorded size 0; symlinks, FIFOs, symlinked leading dirs, `000` perms,
gitlinks (a moved HEAD is clean, as specified), nested repos, NUL bytes,
files growing while read, the exact 64 MiB cap; browse mode reading disk
bytes as they are vs the index blob in `--diff`; reload (generation,
`generation` before `indexing`, coalescing, 500 `cannot list files`, range
404, outside count refreshed). No content change is ever missed: 0/324
cells with different clean bytes reported clean.

**URLs, sides, API**: every §4.1 URL shape in both modes; a missing side
404s while the page shell still renders and fetches nothing; not-found
pages with the prefilled search box for unknown module/path/decl, bad
percent-encoding, empty and duplicate segments; `api/session` (spec text
with empty ends as `HEAD`, working-tree head with a null commit,
`mergeBases` null vs number); generations agree within a snapshot,
`api/prefs` and `api/session` carry none; `api/modules` (change and
`settingsChanged`, duplicate `Main`s in the short/full form, "listed, no
source", generated modules, `.hs-boot` under Other files); decl ids for
every namespace (`field:Config.port`, pattern-synonym fields,
`field:FInt.fi` for a data-instance field, `inst:Class:Head`); Haddock
anchors' data; `api/refs` (1000-cap with total, 404 shapes, not-local 200,
fields and instances); `api/text-search` (240 code points, hit columns,
files not searched with reasons, `stopped`, limit bounds); `api/search`
(best 50 + total, exact-first, qualifiers, case rules, `partial` while
indexing, 128-code-point cap); `api/file` (1 MiB boundaries at
1048575/1048576/1048577, NUL at 7999/8000/8001, invalid UTF-8, symlink
target, submodule commit, `.git` segments, 100k cap, `not-local`); path
escapes and NUL in the URL; prefs validation and persistence.

**Docs, links, highlighting, refs, search**: every top-level declaration
with its `exported` flag; abstract types, orphans, RULES/COMPLETE, fixity,
roles, kind signatures, family and type instances, shared signatures, no
header (`module Main (main) where`), header without export list, export-list
grouping; a targets table with local/cross-module/external/guessed/module
handles (every handle and link in range across all 42 pages of the fixture;
Hoogle queries; D-88 field parents; locals not links; comments and strings
not links); D-44 identity incl. a loose module; the nine classes on one
file incl. CPP-excluded and directive; parse-failure and lex-failure
payloads (D-234); the "no CPP pass needed" shortcut; refs grouping,
snippets and heuristic flags; search tiers; copy-id data.

**Markdown**: raw HTML of every kind stays text (no HTML node in the AST,
no `eval`/`new Function` in the bundle, one `innerHTML` from Solid's own
runtime); images as links; every relative link form (`#L<n>` kept, http(s)
external, `javascript:`/`data:`/`file:`/`mailto:` as text); GitHub-exact
heading anchors including the `dup, dup-1, dup-1-1, dup-2` and
`""/-1/-2/-3` sequences; `haskell`/`hs` token classes; all markdown-unlit
rules (tilde fences, any fence closes, `.` and `{}` in info strings,
whole-word `haskell`/`ignore`, `-optL` ignored, no-block warning,
`top`/indented fence → "preprocessed, not indexed" with the reason);
`.md`/`.markdown`, CRLF, BOM, huge and not-UTF-8 files, filtered and
not-local notes.

**Scale and real projects** (optparse-applicative, pandoc, wire-server):
URL printed in 18.9–27.7 ms; module tree 179/243/446/712 ms (typical
browse/browse/browse/diff); on-demand module ≤ 72 ms; the 10 largest
changed files' diff p95 48 ms, max 60 ms; wire-server diff mode peak RSS
754–825 MiB against the 2 GiB budget of D-361; sweeps over 359 pandoc
modules + 2,888 files and 6,876 wire-server files with 0 non-200, 0
undecodable CBOR, 0 HTML error pages; hostile input (5 MiB file, 200k
lines, 520k nested parens, 10k declarations, 1,000 fields, a 5,000-name
import list, BOM/CRLF, invalid UTF-8, NUL, a FIFO, 20k files) never crashing
or hanging; 20- and 50-way concurrency, two streams, reload with requests
in flight.

**Not covered by this pass**: the browser UI itself (no browser here), the
§8 banner notices on `api/modules` (`stack`, implicit package, Hpack), and
the content of `--verbose`/`--debug`/`--trace-file` output (only that the
flags are accepted and, for `--trace-file`, that an unusable path exits 2).
