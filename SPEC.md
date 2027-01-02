# haskell-reviewer — Specification

Status: **v1.1 — approved**: v1.0 plus the architecture and tech stack
(§11). The rationale for every decision is in
[DECISIONS.md](DECISIONS.md) (D-01 to D-88). Items to verify during
implementation, none of which block this spec, are in
[OPEN-QUESTIONS.md](OPEN-QUESTIONS.md). Per §10.3 the spec may be revised
from benchmarks; every revision is logged in DECISIONS.md.

§1–§10 specify *behaviour*. §11 gives the high-level architecture and the
tech stack, with no low-level implementation details.

---

## 1. Purpose

`haskell-reviewer` helps a person **understand a Haskell project, and review a
change to it**. It is a reading tool: it never modifies the project, never
builds or runs it (see §9), and never publishes anything.

Guiding principles, in priority order:

1. **Types first.** Type definitions, class definitions and type signatures are
   the most important content of a Haskell project and are always the most
   prominent thing on screen.
2. **Performance.** Start-up and navigation must feel instant. A feature
   whose cost in latency or memory is too high is degraded or dropped,
   rather than kept slow. The targets in §10 are part of the spec, and the
   spec is expected to be **re-adjusted during implementation** according to
   benchmarks (D-36).
3. **Small complexity budget.** Every feature must earn its place. When in
   doubt, leave it out. §12 lists features rejected on purpose.
4. **Familiarity.** The main view looks and behaves like Hackage/Haddock
   documentation, which every Haskeller already knows how to read.
5. **Honesty about precision.** The tool states how exact its semantic
   information is (§3) and never shows a guess as if it were a fact.
6. **Read-only and contained.** Neither the tool nor its LLM integration can
   change anything or reach outside the project.

### 1.1 Non-goals

- Not an editor or IDE: no editing, no refactoring, no building.
- Not a code-review platform: no comments, approvals or GitHub/GitLab
  integration.
- Not a browser for dependencies: external names link out to Hackage.

---

## 2. Invocation and inputs

```
haskell-reviewer [ROOT] [--diff REVSPEC | --branch NAME] [options]
```

- `ROOT` (default: current directory) is the project root: normally a
  directory containing `cabal.project` or `*.cabal` files. **Stack is not
  supported** (D-66): `stack.yaml` is never read. Any other directory is
  accepted in degraded form (§8). In diff mode
  the project structure is determined **separately for each side**, so a
  change to `.cabal` files (new modules, changed extensions or source dirs)
  is reflected correctly.
- `--diff REVSPEC` turns on **diff mode**. `ROOT` must then be inside a git
  work tree. Accepted forms:
  - `BASE..HEAD`: compare two commits (any git rev syntax).
  - `BASE...HEAD`: compare `merge-base(BASE, HEAD)` with `HEAD` (PR semantics).
  - `REV`: compare `REV` with the **working tree** (including uncommitted and
    untracked-but-not-ignored files). Base is `REV`'s commit; head is the
    working tree, as git sees it (§11.4.1, D-319).

  How it is read (D-316): split at the first `...`, else at the first `..`;
  no dots at all is `REV`. An empty end is `HEAD` (`main..` is
  `main..HEAD`); both empty is an error. An end that still has `..`, a base
  that ends with `.` or a head that starts with `.` is an error, so
  `a....b` and `a..b..c` are rejected (git would take `.b` as a name). A
  merge commit or a criss-cross merge can give several merge bases for
  `...`: the first one git prints is used.
- `--branch NAME` is short for `--diff DEFAULT...NAME` (D-377): NAME
  against the default branch, from their merge base, like a PR. DEFAULT
  is where `origin/HEAD` points (`origin/main`), else `main`, else
  `master`; it must name a commit. A short name that git would read as
  something else (a tag `main`, say) is used in full
  (`refs/heads/main`). It can't be given with `--diff`.
- Without `--diff` or `--branch` the tool is in **browse mode** and shows
  the working tree.
- **ROOT bounds everything** (D-43). When ROOT is a subdirectory of the git
  work tree (a monorepo), the views, the diff and the LLM's visible set
  include only paths under ROOT. The header shows the number of changed
  files *outside* ROOT, with their list in a tooltip, so nothing is hidden
  silently.

On start the tool indexes the project, starts a local HTTP server bound to
`127.0.0.1` on a free port (or `--port N`), and opens the browser
(`--no-open` turns this off). The URL contains a random session token, and
requests without it are rejected. In addition, requests whose `Host` header
is not `127.0.0.1:<port>` or `localhost:<port>` are rejected. Together these
protect against other local users and DNS-rebinding attacks.

### 2.1 Process lifecycle and CLI contract

(D-30)
- The tool runs as a **foreground** process, and there is never a daemon.
  The URL is printed to **stderr**, as are progress and warnings; stdout is
  unused.
- It exits on **Ctrl-C / SIGTERM**, or when no browser tab has been
  connected for **5 minutes** (`--idle-exit MINUTES`; `0` turns this off).
  A browser counts as connected while its event stream is open (§11.6.2,
  D-52). The page sends no heartbeat; the server sends a keep-alive on the
  stream. A tab that is reopened within the
  idle timeout reconnects to the same session.
- **Exit codes**: `0` normal exit (including idle exit), `1` internal error,
  `2` bad usage or invalid input (unknown revision, not a git repo when
  `--diff` or `--branch` is given, no default branch for `--branch`,
  unreadable ROOT).
- `--diff` (or `--branch`) is checked and its revisions resolved
  **before the URL line** (D-316). Each of these is exit 2: no git on PATH, ROOT not in a git work
  tree, an end that names no commit (unknown, or a blob or tree), no merge
  base for `...`, no default branch for `--branch`. For `REV`, only
  `REV` is resolved here: the working tree
  is listed after the URL (D-319). Each prints one line
  on stderr; a name in it has its control characters escaped. In a shallow
  clone, "names no commit" and "no merge base" say so. Bad syntax is a
  usage error: exit 2 with the usage text.
- `--help` lists every flag with a one-line description. `--version` prints
  the tool version, the bundled parser's GHC version, and the HIE
  companions found.

### 2.2 Revisions ("sides")

In diff mode there are two **sides**: *base* and *head*. Each side is a
complete, independently indexed snapshot of the project. Files are read
straight from git objects (for the working tree: clean tracked files from
their index blobs, the rest from disk, §11.4.1), so no checkout takes place
and the user's working tree is never touched.

In browse mode there is exactly one side, *tree* (the working tree).
URLs and API routes name the side (`tree`, `base`, `head`); a side the
session doesn't have is a plain 404 (D-313).

### 2.3 Project model

- **Packages**: every local package listed in `cabal.project`
  (`packages:` globs). Without `cabal.project`, the `*.cabal` files in ROOT,
  as cabal itself does.
  **Hpack is not supported** (D-41). A package that has `package.yaml`
  but no `.cabal` file on a side is treated as a directory without a
  project (§8), and the banner says so. Hpack users can commit the
  generated `.cabal` file, or generate it before reviewing.
- **Components**: library (including sub-libraries), executables, test
  suites, benchmarks. Each has its source dirs, default extensions and
  language.
- **Modules**: the `.hs`, `.lhs` and `.hsig` files that belong to a component.
  Files that belong to no component are still indexed and shown under
  "Other files". `.hs-boot` files are not modules (no identity, D-44):
  they show under "Other files" as text, not indexed. `main-is` is
  relative to `hs-source-dirs` and may contain `..`; the path must stay
  inside the snapshot.
- **Generated modules**: modules whose source is a preprocessor input
  (`.hsc`, Alex `.x`, Happy `.y`, `.chs`, …) cannot be produced without
  running tools (§9.1). They are shown as plain text under their component,
  with a "generated: not indexed" banner, and contribute no declarations.
- **Listed, no source** (D-84): a module listed in a `.cabal` file with
  no source file and no preprocessor input (an autogen module like
  `Paths_*`, one made by a custom Setup, or by codegen not listed in
  `autogen-modules`) shows as "listed, no source" under its component.
  It has no declarations.
- **Other preprocessors** (D-84): a module run through `-F -pgmF` (e.g.
  hspec-discover) or any `-pgmL` tool is shown as text, with a
  "preprocessed by <tool>, not indexed" banner, since we never run project
  preprocessors (§9.1). The one exception is `-pgmL markdown-unlit`,
  read with markdown-unlit 0.6.0's rules, as our own code (D-224). A
  fence is a line starting (after indentation) with ```` ``` ```` or
  `~~~`, and any fence closes the open block. A block is Haskell when its
  classes (the info string's words; `.` counts as a space; `{…}` is
  unwrapped up to the first `}`) include `haskell` and not `ignore`.
  `-optL` selectors are ignored (D-226). With no Haskell block, the
  module is empty, with a "no Haskell code block" warning. If
  markdown-unlit would move code (`top`/`top:N` blocks out of file order,
  or an indented Haskell fence, which it dedents), the module is shown as
  text with the "preprocessed by markdown-unlit, not indexed" banner and
  a warning saying why (D-225). A loose `.lhs`/`.lhsig` (no component, so
  no known `-pgmL`) is read the same way when it has no Bird or LaTeX
  code outside fenced blocks and at least one code block, with a
  warning; otherwise it's read as plain `.lhs`, GHC's unlit style (D-218,
  D-221, D-224).
- **Module identity** (D-44): a module is identified by
  `<package>:<component>:<Module.Name>`, because the same module name can
  appear in several components (every executable's `Main`, or the same
  module in a library and a test suite). URLs, matching keys, LLM tools and
  the manifest use the short form `Module.Name` only when it is unique on
  that side, and the full form otherwise.
- **Names from dependencies** (D-42): shown with their package and linked
  to Hackage (the source view links them to Hoogle, D-283). They are not browsable in-app. The owning package is found
  from, in order:
  1. `dist-newstyle/cache/plan.json`, when present (read-only; gives exact
     versions);
  2. HIE files (exact package);
  3. the component's `build-depends`, plus a module lookup in the local
     Cabal package index on disk (read-only, no network);
  4. otherwise a **Hoogle search link** for the name.

  The link is labelled with how it was found, like every other heuristic
  (§3). A version is shown only with source 1 or 2.

---

## 3. Semantic tiers

Semantic information comes from one of two **tiers**, chosen independently
for each side and each module:

| Tier | Source | Gives |
|------|--------|-------|
| **Syntactic** | Parsing with the bundled GHC parser (§7.1), using the project's language edition and extensions | Declarations, signatures, Haddock comments, exports, imports, local scoping. Cross-module resolution is *import-directed*: exact when, after following import and export lists, exactly one declaration of the project remains, every module it went through is parsed, and its mapping is sure; otherwise a guess with the reasons (ambiguous, not ready, not parsed, Template Haskell, CPP, record dot, …), an external module guess, or unresolved (D-251). |
| **Precise** | `.hie` files from a prior build whose recorded sources match this side (see rules) | Exact resolution of every identifier, types of identifiers at their binding and, where different, at each use (including inferred types of bindings without signatures); no expression types. Instance resolution, references. |

Rules:
- The syntactic tier is always available, needs no build, and works on
  broken or uncompilable code.
- The precise tier is used for a module only when its `.hie` file is
  **verified current**: the source stored in the `.hie` file is byte-for-byte
  identical to that module's file on that side. A stale `.hie` file is never
  used. In addition, every home-package module it imports, transitively,
  must also be verified current, because a change in an imported module can
  change resolved names and inferred types even when this module's text is
  unchanged. The component's build-relevant `.cabal` stanza
  (default-extensions, language, cpp-options, ghc-options) must also be
  identical on that side. The check is by content, not by revision, so HIE
  files from a working-tree build also serve a committed side wherever the
  files agree.
- **Only the user's own build output is trusted** (D-56). A `.hie` file
  that is part of a snapshot (tracked in git, or present in the base or
  head revision), or reached through a symlink in the snapshot, is never
  used, since a change under review could ship forged ones. Without git
  (browse mode only) this can't be checked: HIE files are used, and the
  banner says so. HIE reading runs in a separate, resource-limited process
  (§11.4.6).
- Every place that shows semantic information marks heuristic results
  visibly (e.g. a dotted underline on a link, with a tooltip saying "resolved
  heuristically").
- The header shows the active tier for each side, e.g.
  `base: syntactic · head: precise (41/43 modules)`.

> In diff mode, the base side usually has no HIE files, since builds only
> exist for the working tree. This asymmetry is expected and shown clearly.

### 3.1 Things that cannot be parsed

- **CPP** (D-25): modules using `CPP` are preprocessed in-process with
  deterministic assumptions, since no build plan exists:
  - `os(…)` / `arch(…)` conditionals and the platform macros follow the
    **host** platform.
  - Cabal flags take their `.cabal` **default** values, unless
    `cabal.project` sets them (D-67).
  - `MIN_VERSION_pkg(…)` evaluates to **true** for any package, and
    `MIN_TOOL_VERSION_x(…)` for any tool but GHC's. But
    `defined(MIN_VERSION_pkg)` and `#ifdef MIN_VERSION_pkg` are true only
    for packages in the component's `build-depends` on that side and the
    package itself, with `-` in names turned into `_` (D-84, D-431).
    `__GLASGOW_HASKELL__` and
    `MIN_VERSION_GLASGOW_HASKELL(…)` are both derived from the **detected
    project GHC version** (§7.1), falling back to the parser's version, so
    the two can never disagree.
  - Cabal's generated macros are made from the `.cabal` files of that
    side (D-431):
    - `VERSION_pkg` for the same packages: the version for local ones,
      `"unknown"` for others;
    - `CURRENT_PACKAGE_VERSION`, `CURRENT_COMPONENT_ID` and, in a
      library, `CURRENT_PACKAGE_KEY`, with cabal-install's in-place id
      (`p-0.1-inplace`, `p-0.1-inplace-foo`);
    - `TOOL_VERSION_t` and `MIN_TOOL_VERSION_t` for `ghc`, `ghc_pkg` and
      `runghc`, with the detected GHC version.

    A `-D` flag wins over them, but not over a dependency's
    `VERSION_pkg` and `MIN_VERSION_pkg`, which GHC defines after the
    flags. `-U` does nothing to either. As in `cpp`, undefined macros
    evaluate to 0 in `#if`.
  - `#include` is resolved only **inside the side's snapshot**, using the
    component's `include-dirs`. Anything else (system headers, generated
    headers) is treated as empty, and a warning is shown.
  - GHC's `MachDeps.h` is built in, with the host's values and no
    warning: `SIZEOF_*`, `ALIGNMENT_*`, `WORD_SIZE_IN_BITS`(`_FLOAT`),
    `TAG_BITS`, `TAG_MASK`. The other `ghcautoconf.h` names are not
    defined, and `ghcautoconf.h` itself is read as empty like any other
    header (D-432). Once includes are read, a project's own `MachDeps.h`
    wins, if the include search finds it.
  - `--cpp-define NAME[=VAL]` (repeatable) and `--flag [PKG:][-]NAME`
    override any of these. A bare `NAME` applies to every package that
    declares the flag.
  - When a module is at the precise tier, the CPP branches the HIE build
    actually took win over these assumptions, and the UI says so.
  - Excluded regions stay **visible, greyed out**, in the source and diff
    views. They contribute no declarations. The header tooltip lists the
    assumptions in effect.
  - A module with CPP on but no directives, no `-D`/`-U` macro flags, no
    built-in macro name, no `/*` and no line ending in a backslash needs
    no CPP pass: the text is used as-is (D-84, D-129).
- **Template Haskell / quasi-quotes**: splices are shown as written.
  Declarations generated by splices are only known at the precise tier.
- **Parse failures**: the module is still shown in the source and diff views
  with a banner giving the parse error. It contributes no declarations. It
  is still lexically highlighted when it lexes (§5.6). When it doesn't
  lex, it has no token colours, but its CPP lines and literate prose are
  still shown as such (D-234).

---

## 4. Views

The UI has a fixed **frame** and one **main view** at a time.

### 4.1 Frame

- **Header** (D-363): fixed slots, so a control sits at the same place
  on every page (for a given session mode and window width). A control
  that doesn't apply on a page is off (muted, still focusable, the
  reason in a tip and said on use), never removed. The view switch
  keeps D-298's muted items instead. Left to right:
  - The sidebar button: hides or shows the sidebar (`t`). Saved as a
    preference (`sidebarHidden`). With the sidebar hidden, main takes
    the whole width.
  - The project name, a link to Home (D-424): the text from 80rem
    up, bold, underlined on hover and focus; below 80rem a home icon
    in a small box, named "Home". On Home it is the current page.
    Tip "Home". No key.
  - The view switch: Docs · Source, and in diff mode a second group
    Changes · Diff after a small gap (D-298, D-379, D-419). One `nav`
    "View"; in diff mode the groups are named "Browse" and "Compare".
    Same items, same places on every page. A view the page doesn't
    have is muted text, read as "(not available)". In diff mode
    Changes is live on every page, Home and text search too (D-388).
  - Revisions, diff mode only (D-335): a button with the `--diff` text
    as typed (`main..feature`; with the working tree as head
    `HEAD..worktree`), cut when long. It opens a popover with the
    full text, each side's label and full hash with a copy icon
    (§5.7; for `...` base is "merge base of a and b", with "(1 of N)"
    when there are several; a working tree head has no hash) and the
    changed files outside ROOT (D-338): "3 files changed outside
    ROOT." ("100+" when the count was cut), a link to Home, then the
    first 10 paths. When there are some, a dot on the button says so
    (also the button's description). Esc, a press outside, the button,
    a new window width or the outside link close it.
  - The base / head group, diff mode only (§5.1, D-349): the page's side is
    current; the other one goes to the same place on that side (like
    `b`), or is off with the reason when the location is only on this
    side ("Only on head."). Home and the top-level not-found page: both
    off, none marked ("No other side for this page."). The diff page
    and the Changes view show both sides: both marked and joined, still
    off ("This page shows both sides: use Other side."; Changes: "This
    page shows both sides.", D-388, D-419).
  - The global search box.
  - Status lines (indexing, preference saves, key messages): one line,
    cut, taking the room left (at least 6rem).
  - At the right: Reload (browse mode and `--diff REV`, §5.2), a copy
    icon named "Copy location" (§5.7, D-421; off where there is no
    location; the tip adds "No location here.") and a ⋯ menu named Settings
    (D-364, D-371): the theme (§5.5) and "Keyboard shortcuts" (the `?`
    overlay, with the single-key shortcuts switch, §5.3).

  Look (D-419): views and sides are segmented controls. Current:
  filled and bold. A link: underlined. Off: plain muted text. Changes
  and Diff are compare views: their current item, the joined sides and
  a thin line under the header use the compare colour. Never the only
  cue: the group's place and the sides show it too. Revisions: a
  normal button. Reload, Copy location, ⋯ and the sidebar button:
  quiet buttons; off ones are muted text with no edge.

  One row from 64rem up, two rows from 48 to 64rem (status lines and
  the right group on the second), more rows below. Below 30rem the
  view switch may wrap between its groups, so the header fits 320px
  with no sideways scroll. Small gaps
  between the header's items (D-388). Keys are not in
  labels: a control's tip says "Key: r" ("Keys: g then r" for a
  sequence), with `aria-keyshortcuts` for one-key bindings, only while
  single-key shortcuts are on (D-365). The connection notices
  (reconnecting, session ended, one stream per tab) are at the top of
  the main view, in full, not in the header.
- **Sidebar**: the module tree, grouped by package and component, then
  by the dots of module names (D-416). A row shows the last part; the
  full name is the link's name, and its tip when the row is cut. A part
  with one thing under it joins it in one row (`Legacy.PathMap`); a
  prefix shared by all of a component's modules is on the component
  row (`lib · HaskellReviewer`). A module that is also a prefix is one
  row: a button for the modules under it, then its link. Rows don't
  wrap: they are cut with "…". Prefix groups open along the path to
  the current module. In diff
  mode every module carries a change marker (added / removed / modified /
  renamed, and "settings changed": its role changed, or its parse
  settings changed in something its text can use (D-430); from
  `api/modules/<side>`, D-325) and a filter "changed only". The tree also has the "Other
  files" group, and shows "listed, no source" and banner entries (§2.3).
  - **File tree order** (D-350, D-422): the order of the Files tree. In
    each folder, folders first, then files, each in code point order.
    A changed file is placed by its head path (base path if removed;
    a rename's base path counts as its head path). Every list of
    changed files uses it: Home, Other changes, `]`/`[`.
  - Markers, diff mode (D-337): a sign in colour after the name (`+`
    added, `−` removed, `~` modified, `→` renamed, `⚙` settings) and
    the word for screen readers; a legend under the box. Files get the
    same from `api/diff-files`. A rename shows at each side's own path,
    "renamed from a" on head and "renamed to b" on base, the full text
    in a tip. An entry only on the other side is a ghost: muted, with
    "(on base)" or "(on head)", linking there. A package or component
    only there says so too; in Files a folder of ghosts is a plain
    folder. Ghosts are never the current entry. A closed group of the
    module tree with a changed module or a ghost under it shows a
    muted dot ("changes inside" for screen readers, D-416).
  - "Changed only" (both views, diff mode only, remembered: D-336)
    keeps changed entries, ghosts, the current entry and broken
    packages, and their groups. Boot files and loose files with no
    marker are hidden. Groups open by default when 500 entries or
    fewer remain. If the changes can't be loaded (pairing failed),
    nothing is filtered and a note says so. Browse mode has no box.
  - The Modules / Files buttons, "Changed only" and the legend stay at
    the top; only the tree under them scrolls (D-417). They take at
    most 40% of the sidebar: in a short window they scroll on their
    own. Below 40em the whole sidebar scrolls as one block.
  - Width (D-417): a handle on the sidebar's edge. Drag it, or focus
    it (a separator, "Sidebar width") and use ←/→ (1rem), Shift+←/→
    (4rem), Home (12rem), End (half the window). Esc during a drag
    puts the old width back. Double-click: 18rem. The width is
    between 12rem and half the window; when the window is too narrow
    for the saved width, the sidebar takes half and the saved width
    comes back later. Saved as `sidebarWidth` (rem, default 18) when
    the drag ends, or half a second after the last key. `t` keeps it.
    Below 40em there is no handle.
- **Home**, diff mode (D-338, D-342): the revisions as text, the
  changed files and modules counted by status, the rename-limit and
  truncated notes, the changed files (sign, path, "from <old> (n%)" for
  renames, then the file's note in brackets: type changed, mode
  changed, line endings, git filter; the first 1000, then "Show
  all": the list is sorted first, in file tree order, so the first
  entry is where `]` starts), and the changed files outside ROOT.
  Module counts match the sidebar's markers and ghosts. Each file
  links to its diff (`/diff/<path>`). Browse mode:
  just the hint.
- **LLM panel** (§6): a collapsible right-hand panel.

All views are **URL-addressable** (D-27). URLs are readable and semantic,
and **valid within one session only**: they are never promised to survive a
restart, a reload of the working tree, or a different revision. They make
back/forward, new tabs and copy-paste between tabs work. Shape:

```
/<token>/docs/<side>/<module>[#<decl>]
/<token>/src/<side>/<path/to/File.hs>[#L<n>[-L<m>]]
/<token>/md/<side>/<path/to/File.md>[#<anchor>]
/<token>/diff/<path/to/File.hs>[?<query>][#<side>-L<n>]
/<token>/changes[#<module-ref>@<decl> or #file:<path>]
/<token>/refs/<side>/<module>?decl=<decl>
/<token>/search/<side>?q=<text>
```

`/diff` has no side: it shows both. Its path is head's, else base's; in
browse mode it says "Not in diff mode." Its query is free-form:
`ws=ignore` and `layout=unified|split` (D-341, D-344); a bad `layout`
is ignored, and same-file links on the page keep it. On a diff page
the sidebar's current file is the diff's path on head (D-342).
`<side>` is `head` / `base` in diff mode and `tree` in browse mode. Links
keep the page's side (§5.1). A side the session doesn't have shows "not
found in this snapshot", with one link to the same page on the default
side; the page itself fetches nothing, and the sidebar and search use the
default side. Pages with no side (Home, not found) use the default side:
`head` in diff mode, `tree` in browse mode (D-332).
`<module>` uses the identity rules of §2.3. `<decl>` is
`<namespace>:<name>`, where the namespace is `type`, `class`, `con`,
`field`, `val`, `pat` or `inst`. This tells the type `Foo` apart from the
constructor `Foo`. Fields always use `field:<Parent>.<name>`, where the
parent is the field's type (e.g. `field:Config.port`), the pattern synonym
for pattern synonym record fields, or the instance's first constructor
for data instance fields. So duplicate record fields never clash (D-88). Instances use `inst:<Class>:<Head>`, with the head
printed as in §4.6 and percent-encoded. A class (or family, or type in
the head) written qualified keeps its module there:
`inst:Data.OpenApi.ToSchema:T` (D-407). Haddock's anchors (`#v:<name>`,
`#t:<Name>`) work too: the page finds the declaration by namespace and
name and puts its `<decl>` in the URL instead (D-182). `/changes` has no
side: its hash names an entry by its main side's module ref (§2.3; head,
base for a removed one) and `<decl>`, joined by `@`. The module ref is
percent-encoded (`@` too); the hash splits at the first `@`, so a
`<decl>` keeps its own `@` (`val:@?=`) (D-386). `/refs` lists the references to one declaration; its `<decl>`
is the same, in the query, percent-encoded (D-296). `/search` lists the lines
that have a text; `<text>` is in the query, percent-encoded (D-310). An
unresolvable URL shows a "not found in this snapshot" page with a search box
prefilled from the URL, never a blank page.

### 4.2 Docs view (default)

A module page in the style of Haddock:

1. Module header: name, package/component, module Haddock comment,
   extensions in effect.
2. **Synopsis**: a compact list of all declaration heads.
3. **Declarations** in source order, grouped by Haddock section headings when
   present:
   - **Types**: `data` / `newtype` / `type` / `type family` / `data family`,
     with constructors, record fields, strictness/unpack annotations and
     deriving clauses.
   - **Classes**: superclasses, fundeps, methods with signatures, associated
     types, default signatures, `MINIMAL` pragma.
   - **Functions and values**: the signature (or, at the precise tier, the
     inferred type, marked *inferred*), plus its Haddock comment.
   - **Pattern synonyms**, with signatures.
   - **Type-level companions**: standalone kind signatures,
     `type instance` / `data instance` and closed type family equations
     are shown with the type or family they belong to.
   - **Other declarations**: fixity declarations (shown next to the
     operator they affect), `foreign import` / `foreign export` (as
     functions, flagged), and role annotations (with their type). `RULES`
     and `COMPLETE` pragmas appear in a collapsed "Pragmas" block at the end
     of the module page. A signature shared by several names (`f, g :: T`)
     is shown once, under every name it covers.
   - **Instances**: listed under the class and under each type, collapsed by
     default, as on Hackage. Orphan instances are flagged.
4. Every identifier in a type or signature is a **link** to its definition
   (another module page, or Hoogle for external names, D-283, D-289).

Differences from Hackage, made on purpose for reviewers:
- **All top-level declarations** are shown by default, not just exported
  ones (D-10). An exported top-level declaration carries no marker; an
  unexported one gets a muted "private" (D-203). A nested declaration
  (constructor, field, method, associated type, pattern synonym field)
  is marked only when it differs from the one it's under. When the page
  is grouped by the export list instead (mode B, D-192), there are no
  per-item marks: its own headings ("Private" for what the list doesn't
  name) say so. An "exported only" toggle, remembered across
  sessions (D-204), gives the Hackage-like presentation: nested
  unexported items are dropped too (an abstract type gets a muted
  "Private constructors (_k_)" line instead of an empty one), and an
  instance whose local listers are all hidden this way is dropped with
  them (an orphan, or one with no local lister, still shows). An anchor
  to something the toggle hides gets its own notice, with a "Show all"
  action. A module with a header but no export list exports everything.
  A module with no `module` header at all is `module Main (main) where`,
  as the Haskell Report says.
- Each declaration has a **"source" toggle** that shows its source inline,
  with the same identifier links (§4.3).
- Each declaration has a **"go to source"** action that opens the full-source
  view at that declaration.
- Each declaration has an **"ask"** action (§6).

**In diff mode** (D-13) the docs view shows the head side by default, with
a side switch, and Previous file / Next file by the h1 (D-367). Each
declaration touched by the diff carries a badge in its heading, after
the signature, on both sides (D-391): the §4.6 class ("added",
"removed", "signature changed", "body changed", "docs changed",
"formatting only"), then "moved" / "renamed"; a "Moved or renamed only"
entry has just the flags. Text and colour (green added, red removed,
amber signature/body/docs, grey formatting, purple moved/renamed). The
badge is a link to the declaration's `/changes` entry (its name ends in
"(open in Changes)" for screen readers); Back comes to the declaration.
Methods get their own badge; constructors and fields go with their
type. A closed instance list says how many of its instances
changed: "Instances (5, 2 changed)". On head, the declarations of the
base module no longer there are listed in a collapsed "Removed in this
change (_n_)" block at the end of the page: name (a link to the base
docs), badge ("removed", or "moved to M", plus ", renamed to x"), base
head. A module moved whole, unchanged, gets a muted "Moved from A,
unchanged." line (base: "Moved to B, unchanged.") linking to `/changes`.
While the changes load or when they fail, a muted note by the "Exported
only" toggle says so ("Loading changes…", "Loading changes… 12 of 40
modules", "Couldn't load the changes.").
The sidebar's "changed only" filter also applies here.

**Markdown files** (`.md`, `.markdown`; D-328) have a docs view too: the
file rendered, at `/md/<side>/<path>`, with the same rich text rules as
Haddock (§6.4, §11.4.9): no raw HTML (shown as text), images shown as
links. A relative link to a file of the snapshot opens it in the tool
(a Markdown file rendered, anything else in the source view, `#L<n>`
kept); `#anchor` links go to a heading of the page (GitHub's anchors);
http and https links are external; anything else is text. `haskell` and
`hs` code blocks are coloured as in §5.6. A filtered file (§11.4) has the
same note as in the source view (D-343). Browse mode only for now. The
h1 has no copy button: Copy location copies the same path (D-369).

### 4.3 Inline declaration source

The source of exactly one declaration: its signature, all equations, its
`where`-clauses, and any pragmas attached to it (`INLINE`, `SPECIALISE`, …).
An **extent** is a *set* of source ranges, not one range, because a
signature, its pragmas and its equations need not be next to each other.
Non-adjacent ranges are shown in source order, separated by an elision
marker that gives the line numbers.
Rendered with syntax highlighting (§5.6) and the same identifier
resolution as the full source; links go to docs anchors (another module's
page, or Hoogle), and local names aren't links (D-291, D-292). Several
declarations may be expanded at once.

### 4.4 Full-source view

The whole file, syntax-highlighted (§5.6), with line numbers.
- Every identifier is a link to its definition (go-to-definition): a
  use to the definition's line, a top-level definition to its docs, a
  name from a dependency to Hoogle (new tab). Local binders aren't
  links. Guessed links have a dotted underline and say so in their name
  (D-283).
- Hovering an identifier shows its type when known (precise tier), or else
  its declared signature. The same card shows when the token cursor
  reaches a link: signature, module, why it's a guess; Esc hides it
  (D-285).
- **Find references**: a "References" button in the source toolbar acts
  on the token under the cursor; the docs page has a "refs" link (named
  "Find references (refs) of x") on each named declaration. For a declaration it opens the
  references page: the places where it is used, grouped by module, with a
  snippet each and a link to the token (D-296). These are exact at the
  precise tier and textual-but-scoped at the syntactic tier, and labelled
  accordingly. At the syntactic tier the server finds them on request,
  over the whole side, from the names each module uses (D-294). For a
  local the button opens a bar like find: it steps through the binder and
  uses in this file. A name from a dependency or a module has no
  references here, and the button says so.
- Following a text search result lands on the line, with the cursor on
  the match and the match marked like a find hit; an open find or
  references bar closes. Esc removes the mark; find is not prefilled
  (D-310).
- A gutter outline shows the top-level declarations, with a link from each
  back to the docs view. The toolbar's "Outline (N)" button opens the
  same list in a popup, the keyboard way in: each entry links to its
  docs and its line. It opens on the entry around the cursor, marked.
  Arrows, Home and End move through it and first letters jump. Esc or a
  press outside closes it. A line link puts focus on the line. A file
  with no outline has the button off, with the reason; a Haskell file
  says "The outline isn't in yet." until the server's highlight answer
  comes (D-282, D-420).
- **Layout** (D-420): the code box fills the window under the header,
  the heading row and the toolbar. It is as tall as its lines, up to the
  room left, which is at least 12rem; in a shorter window the page
  scrolls. It is its own scroll box,
  both ways (D-275). It has no frame and reaches the sides of the main
  view, with a rule above it. An open find or references bar takes a row
  from the box; the top line stays.
- **Find in file** (D-70): `f`, or a toolbar button, opens a find bar that
  searches the whole file, with a match count announced to screen readers.
  Views are virtualised (§11.7), so the browser's own find (Ctrl-F, left
  untouched) sees only the lines on screen. The toolbar says so
  permanently: "Browser find sees only visible lines — use Find to
  search the whole file" (the key is in the Find button's tip, D-365).
  The search is literal and smart case; Enter and Shift+Enter go to the
  next and previous match (D-288).
- **Toolbar** (D-366): Find, Previous change, Next change (diff mode, a
  file with changes), Outline, References. References is last: its text
  changes with the cursor, so it moves nothing; it is cut at 28ch, the
  full text in its name (and in its tip when it is cut). The find bar
  and the local references bar open on a row of their own under the
  buttons. The hint sits at the right of the buttons' row when the main
  view is at least 67rem wide, else on its own row (D-420). Keys are in the tips, not the labels. Previous file /
  Next file sit by the page heading (D-367).
- In diff mode, changed lines carry gutter markers, and `4` (M4; also the
  header's Diff item, D-379) opens the diff view at the cursor's line on this
  side, `/diff/<path>#<side>-L<n>`; Back returns to the source line
  (D-348). The markers come from the plain diff (whitespace not
  ignored). A change block is a run of changed rows. On head: the added
  lines of a block with no removed rows are *added* (`+`); the added
  lines of a block that also removes rows are *modified* (`~`); a block
  that only removes rows puts *removed below* on the line before it
  (*removed above* on line 1 at the start of the file). Base is the same
  the other way: *removed* (`−`), *modified*, *added below* and *above*.
  An added file marks all its lines added, a removed one all removed.
  `n`/`p` step between the blocks of this side, with the diff view's
  words ("No more changes."), and the toolbar has Previous and Next
  change buttons. The gutter has room for the sign from the start. Too
  slow or not text: no markers, with a note. On an unchanged file `4` (M4)
  says "No changes in this file." (D-366).
- In diff mode `b` (and the header's base / head group) opens the
  same code on the other side, the line mapped through the diff (§5.1,
  D-349).

### 4.5 Diff view

Available in diff mode only. It shows the textual diff file by file.
- Layout as §4.4 (D-420); side by side too. No outline here.
- Layouts: **unified** and **side-by-side**, toggled globally and
  remembered across sessions (the `diffLayout` preference, default
  unified; D-345). The View menu's Layout items (Unified, Side by side)
  and `u` change it: they save the preference and drop `layout=` from
  the URL (replace, no history entry). The checked item is the layout
  shown; picking it again does nothing. When the page is too narrow for
  side by side (§5.4), "Side by side" is off ("Needs a wider window.")
  and `u` says "Side by side needs a wider window." and changes nothing;
  a saved `split` stays and comes back when the page is wide enough
  (D-366). `?layout=split` (or `unified`) picks one for the page only
  and is never saved (D-344). Side by side: one row per pair of lines,
  base on the left, head on the right; in a change block the i-th
  removed line pairs with the i-th added one, and the longer side's
  extra lines face a hatched empty cell. Both sides scroll sideways
  together (one offset; D-344). The cursor is on one side: ↑/↓ keep it,
  ←/→ cross at the ends of the line's links; `j`/`k`/`n`/`p` land on
  base when the block starts with a removed line, else head;
  `#<side>-L<n>` marks that side only. Expansion, "Show whole file" and
  the cursor are kept when the layout changes.
- Context lines can be expanded step by step, or for the whole file.
  Three context lines around each change by default (as git); hidden
  lines are a gap row with buttons: 20 more from either end, or all.
  "Show whole file" shows every line (D-341).
- One row per line: removed lines show base's text, unchanged and added
  lines head's. Both line numbers in the gutter, a + or − sign, and a
  tint. `#base-L<n>` or `#head-L<n>` marks a line; a hidden one opens
  its gap. `?ws=ignore` ignores whitespace (D-341).
- Both sides are syntax-highlighted (§5.6) and navigable: identifiers link to the
  definition on *their own side* (a base-side line links into the base
  snapshot).
- Renames are detected the way git does by default (exact match, then
  content similarity ≥ 50 %) and shown as such. Copies are not detected:
  a copied file shows as added (D-74). The file list with statuses,
  similarity and changes outside ROOT comes from `api/diff-files`
  (D-325).
- **Find in file** (`f`, or the first toolbar button) searches the whole
  file on both sides, as in §4.4 (D-346):
  - it searches what each cell shows: unified, base's text on a removed
    line, else head's (an unchanged line once); side by side, both cells,
    so an unchanged line can give two hits;
  - hits go in row order, base before head on a side-by-side row;
  - hits in hidden lines count; moving to one opens its gap;
  - the live region says "Match 3 of 12, removed line 40";
  - a layout or whitespace change searches again, from the cursor.
- **Copy** takes the text from the two files, not the page (D-347):
  - unified: each line in its own text (base's on a removed line, else
    head's), never a `+`/`−` sign or a line number;
  - side by side: only the side where the selection starts; the other
    side can't be selected;
  - hidden lines in a gap are copied too; line endings are kept per
    side, a BOM never;
  - Ctrl+A in the grid: every line (unified) or the cursor side's file
    (side by side);
  - `y` copies the name at the cursor, else `path:line` on the cursor's
    side (base: the old path of a rename); Copy location gives the same
    `path:line`, or `path:12-15` for a selection.
- **Toolbar** (D-366): Find, Previous change, Next change, Other side,
  then "View ▾" (named "View options"), a menu (D-364) with "Show whole
  file", "Ignore whitespace" and the Layout items. Too slow, or `-w`
  with no rows: only View, where only Ignore whitespace is on ("No
  lines here."). No rows at all (binary, notes only): no toolbar. The
  find bar opens on a row of its own. The hint as in §4.4. Keys are in
  the tips (D-365).
- Option to ignore whitespace-only changes (as git's `-w`): "Ignore
  whitespace" in the View menu sets `?ws=ignore`, as a new history entry
  that keeps the hash and the other query params (D-342).
- **Notes** instead of lines (D-331, D-342): binary (a → b bytes), too
  large, submodule (a → b commits), a blob not in a partial clone, mixed
  kinds ("Base: …; head: …"), and "diff too slow" (over the 2 s limit,
  §11.4.7) with a "Try again" button and links to each side's source;
  no retry on its own. Next to the lines: line endings changed, BOM
  added or removed, type changed ("Changed from a file to a symbolic
  link"), mode changed, line endings changed on disk, a git filter, a
  symbolic link, a rename, "No changes in this file." and, with `-w`,
  "No changes when whitespace is ignored.".
- Keys: `j`/`k` go to the next or previous hunk (as git's, with 3
  context lines, whatever is open), `n`/`p` to the next or previous
  change block; "No more changes." at the ends. "Previous change" and
  "Next change" toolbar buttons do the same as `p`/`n`, with focus kept
  on the button. `1`/`2` open the docs or source of the cursor's side
  and line (D-342). `3` opens the Changes view (§4.6) at the entry of
  the declaration around the cursor's line, else at the top (M4,
  D-379).
  `b` and the "Other side" toolbar button switch the cursor's side
  (§5.1, D-349); the button keeps focus and says the line.
  `]`/`[` and the "Next file" / "Previous file" buttons by the page
  heading go to the next or previous changed file, in file tree order
  (§4.1, §5.3, D-350, D-367, D-422).

### 4.6 Changes view (semantic diff)

Available in diff mode only (header item "Changes", key `3`, D-379).
Instead of hunks it shows **the declarations that the diff touches**,
rendered the way the docs view renders them.

**Units**. An entry is one of: a top-level declaration, a class method, an
instance (written, standalone `deriving`, or from a `deriving` clause), a
top-level `type`/`data instance`. Constructors, fields, associated types
and pattern synonym fields are part of their parent. An associated
`type`/`data instance` inside an instance is part of the instance. A
method's signature, default signature, default equations and pragmas are
the method's; the class entry is the rest of the class (context, fundeps,
kind signature, associated types and defaults, MINIMAL), cut down to its
tokens: blank lines between methods are no one's, comments between
methods are the class's. Top-level splices
have no name: see Other changes.

**Matching**. Declarations are matched across sides by *(module, id)*, the
id as in URLs (§4.1); instances by their instance key (below). A file in
several components (a test-suite that lists a library's module) is one
module per component: its entries come once, listing every module, and
so do its notices and other changes (D-387). Renames there count once,
so instances follow them. A declaration moved out of (or into) such a
file is one moved entry listing every module of that side, when those
modules are still there on the other side; a component that no longer
lists the file (or newly lists it) shows its declarations as removed
(or added). A key seen
twice in one module side pairs by order. Keys keep modules (below), so
this is rare: kind applications (`Proxy @Bool a` and `Proxy @Int a`),
an alias two imports share, or broken code. When such a key gives an
entry, the view shows a notice ("n instances share a key; paired in
order"); a shared key whose instances are all untouched gives none.
Then the instances left in a module pair also pair when their keys are
equal without modules: one on each side, both instances or both family
instances (an import edit changes a key but not the instance). This
comes after moves by key, so an exact move to another module wins.
Such a pair is not *renamed*: no entry if its text is the same, else as
any pair (D-407). Instances that
follow a renamed type (below) give one notice, on the new key, with the
count of each side (when they hold every instance the old notices
counted).

**Touched**: a matched declaration is touched when the text of its extent
(§4.3, each part as written, in order) differs between the sides, or its
instance form differs. In a module whose parse settings differ (a `.cabal`
change the module can see, D-430), a declaration with the same text is
touched when its tokens differ (CPP flags, packages or extensions can
change them); moved and renamed pairs too. A
declaration on one side only is touched. A declaration moved within its
file with no edit is not touched. Hunks are not used to find touched
declarations; only Other changes and the per-declaration diff use a line
diff.

Each touched declaration gets exactly **one primary class** (D-40). When
several apply, the first one in this order wins:
1. **Added / Removed**: it exists on one side only.
2. **Signature changed**: its head tokens differ (comments and Haddock left
   out). The head is the type-level part: a type signature, a standalone
   kind signature, data constructors and fields, `deriving` clauses,
   fixity, a class's context, fundeps, associated types and MINIMAL (a
   method's signature is the method's own entry), an instance's
   `instance ... where` line, instance signatures and associated
   instances, the equations of a closed type family. Also: a `WARNING` or
   `DEPRECATED` pragma on it differs, or the instance form or deriving
   strategy differs. A change to an associated instance alone is a
   signature change of the instance. Instance heads compare up to a
   renaming of type variables: `Show a => Show (T a)` and
   `Show b => Show (T b)` are equal (no entry if nothing else changed).
   The names come from the `instance ... where` line (for a standalone
   `deriving`, the whole declaration, its via type too) and apply to the
   whole head: associated instances and instance signatures. Method
   bodies are compared as written. An instance from a `deriving` clause
   is never renamed: its variables are the type's.
3. **Body changed**: the body tokens differ (equations, a pattern synonym's
   definition), or another pragma differs (`INLINE`, `SPECIALISE`, ...).
4. **Docs changed**: a Haddock comment differs (any Haddock token, line
   breaks and spaces too).
5. **Formatting only**: only whitespace, plain comments, or lines CPP
   leaves out changed. Listed collapsed, at the bottom.

A pair flagged *moved* or *renamed* whose token streams are equal (own name
aside) fits none of 2-5: it goes to a collapsed group **"Moved or renamed
only"**, before "Formatting only". A module gone on head whose declarations
all moved, unchanged, to one module new on head shows as one line: "Module
A is now B, n declarations, unchanged". That is: both modules parsed, each
declaration of one paired with one of the other (by id or by the
similarity pass), same id, untouched (no change).

Flags:
- **moved**: now in a different module. Pairing: a removed and an added
  declaration with the same id (instances: the same key) in different
  modules, when that id is removed once and added once over the whole
  diff. Otherwise they go to the similarity pass.
- **renamed** (D-19): paired by the similarity pass (§4.6.1) and the names
  differ. These are paired with an "inferred" label and a one-click "show
  as removed + added" override. The pass can also pair two declarations
  with the same name (an ambiguous move): flagged *moved* only, still
  "inferred" with the score. A renamed pair is classified with its own
  name replaced by a placeholder: the own name is normalised in code
  (a qualified `M.go` matches either name on either side, so an unchanged
  `Map.lookup` in a renamed `lookup` still matches), comments and Haddock (whole word; in Haddock
  also as `'name'`; a possessive `name's` too), so a
  rename alone lands in "Moved or renamed only". String and char literals
  (also quasiquote bodies) keep it as written: a string edit
  (`"process: bad"` → `"handle: bad"`) is a body change, and in a
  `WARNING` or `DEPRECATED` pragma's message a signature change. A renamed type's
  constructor with the type's own name (`data Foo = Foo …` →
  `data Bar = Bar …`) is part of the rename: like any rename of an
  exported name, it is an API change, and Affected covers its users.
  The instances of a renamed type or class follow it (D-383): see
  Instances and deriving.
- **docs also changed**: the primary class is Signature or Body and the
  docs changed too.
- **inferred type changed** (precise tier, both sides): a body change that
  also changed the inferred type of a binding without a signature. Such an
  entry is **promoted** into the *Signature changed* group, since it is an
  API change in disguise.

Moving or renaming therefore never buries an API change: a moved
declaration with a new signature is listed under *Signature changed*,
flagged *moved*.

**Unparsed code**: a module kept as text only (not parsed) on either side
shows no entries; its change is in Other changes ("Not parsed on head: see
the file diff"). A
changed top-level splice is in Other changes with its line. Lines CPP
leaves out inside a part of a declaration: formatting. Lines CPP leaves out
between the parts of a declaration (or between declarations) belong to no
extent: Other changes, "text outside declarations".

**Instances and deriving** (D-20): every instance is treated as a
declaration, whether written as an `instance`, a standalone `deriving`, or a
`deriving` clause. The **instance key** is the class name plus the instance
head, printed with type variables α-renamed in order of appearance (so
`Maybe a` and `Maybe b` are equal), and with every class parameter for
multi-parameter classes. A name written qualified (the class, the family
or a type in the head) keeps a module: the module of the import with that
alias (`S.ToSchema` with `import Data.OpenApi as S` is
`Data.OpenApi.ToSchema`). A name written bare stays bare, and so does one
qualified with the module's own name. An alias no import has, or one
that several imports share, stays as written. Only the module's own
imports count, so a key never depends on other modules (D-407). Titles
on `/changes` show the full key; the source outline shows the head as
written (`instance S.ToSchema T`). Like other declarations, an instance can be
flagged *moved* when its module changes. Turning a `deriving` clause into
a standalone `deriving` (or the reverse) counts as a strategy change. Adding or
removing a derived class therefore produces (a) a *signature changed* entry
for the type, since its `deriving` clause is part of its head, and (b) an
*added*/*removed* entry for the instance itself. A change of deriving
strategy (`stock` → `newtype` → `anyclass` → `via T`) counts as a
*signature change* of the instance.

When a type or class is paired as *renamed*, its instances follow it
(D-383). A removed instance (or family instance) whose key names the old
name, as the class, the family or anywhere in the head, gets the key with
the new name; it pairs with an added one of that key, in the same module
(by order, if several share it) or, when that key is removed once and
added once over the whole diff, in another. Still left, it pairs with
an added one whose key is the same without modules, one of each over
the whole diff (a type moved and renamed, named qualified elsewhere:
`P.Qux` becomes `Q.Quux`; D-407). The pair is flagged
*renamed* (and *moved* if the module changed) and linked to the rename it
follows. It is classified with the old and the new name as one
placeholder, as for a renamed pair: in code, comments and Haddock (also
as `Foo's`), never in strings. A qualified name matches either name on
either side: `M.Foo` and `M.Bar` match, and so does an unchanged
`Api.Foo` (the cost: a real change `Api.Foo` → `Api.Bar` is missed).
Names match by spelling, whatever the namespace: a constructor spelled
like the type is replaced too. A module in the key is kept, and the
name after it matches by spelling (`A.Foo` becomes `A.Bar`); a class or
family with a module is never renamed. So an instance that only
follows the rename lands in "Moved or renamed only", and one whose body
also changed is *body changed*. Not followed (names match by spelling, so these are
ambiguous): a name renamed twice in the diff, or two names renamed to
one; also an operator renamed to a plain name or back.

#### 4.6.1 Similarity metric

(D-28, D-380.) Used for renames, and for moves when the id is not unique.
Runs after move pairing, on the removed and added declarations left.
1. Same unit kind only (type with type, class with class, value with
   value, method with method, pattern synonym with pattern synonym).
   Instances and family instances are never paired here: they follow
   their renamed type or class (§4.6, D-383).
2. Tokens: all tokens of the extent (after CPP), comments and Haddock left
   out. Each token that is the declaration's **own name** (also in
   recursive calls) is one placeholder; a longer name that contains it
   (`goal` for `go`) stays. Other names stay as they are, since
   normalising them would make unrelated small functions look alike.
3. Similarity is the **multiset Jaccard index over token bigrams**: Σ min
   / Σ max of the bigram counts. Bigrams rather than single tokens keep
   some order information.
4. A pair is a candidate when similarity ≥ the threshold, **0.8** by
   default, config `[diff] rename-threshold` (a number in (0, 1], `1`
   may be an integer; a bad value is a warning and keeps 0.8). Declarations of fewer than **8
   tokens** pair only when their streams are equal; this avoids pairing
   trivial one-liners.
5. Size prefilter: a pair whose bigram counts differ by more than the
   threshold allows (smaller / larger < threshold) is not scored.
6. Cap: if removed × added within one unit kind is over 1000², the pass
   is skipped for that kind, with a notice ("Too many removed and added
   declarations to look for renames").
7. Pairing is greedy, from the highest score down, one to one. Ties: base
   module, base id, head module, head id, compared as rendered text in
   code point order. This makes it deterministic.
8. The score is shown in the "inferred" label's tooltip.

Layout:
- Declarations are grouped by **primary class, then by module**, in this
  order: signature changes, added, removed, body changes, docs changes,
  moved or renamed only, formatting only. Moves and renames are shown as
  flags inside these groups.
  Types and classes come before functions within each group. This puts
  API-level changes on top, in line with *types first*.
- For signature changes, the old and new heads are shown one above the other
  with intra-line highlighting: the head tokens (comments and Haddock left
  out) that differ, compared by exact text and token kind (Myers). Names
  are as written, so a renamed declaration's own name is marked.
- The page (D-388): the h1 "Changes", a line "30 entries in 19
  modules." ("No declarations changed." when none), then one group
  per class (a heading with its count of entries; the heading holds
  the button that opens or closes the group, D-408; all open when 500
  entries or fewer; over 500 only "Signature changes" starts open;
  "Moved or renamed only" and "Formatting only" start closed, D-402).
  A group's heading and the current module's heading (Affected's
  too) stay at the top while its entries scroll (not the module
  heading below 40em, D-401).
  In a group, a heading per module (the main side's
  module, linking to its docs, and the path), in sidebar order: head's
  tree, then base's for modules only there (a removed entry in a
  module still on head goes by head's tree). An entry: a title, a
  link to the entry's own hash (kind word and name: "class Named",
  "method area", "instance Eq TS", "type instance F Int", "data
  instance D Int" (also a newtype instance, D-406), a value's bare
  name), flags as pills ("moved from A", "renamed from old",
  "docs also changed", "follows Foo → Bar", "inferred" with the score
  in its tip and description), then its head. A `data`, `newtype` or `class` head is laid out in
  lines (D-418): the declaration, then one line per constructor, per
  record field (indented), the closing brace, each `deriving` clause,
  and a class's associated types, defaults and MINIMAL; a kind
  signature, role or fixity gets its own line; other heads
  flow as before (wrap at `->`/`=>`), and so does any head the cutting
  can't read. A signature change in lines shows only the changed
  lines, − above +, with one line of context, the first line and the
  declaration line; the rest is "⋯ n lines", a button that shows
  them. Another head in lines of more than 15 lines shows 12, then
  "Show all n lines". A
  flowed signature change shows base above head, marked − and +. A signature change
  with no marks shows its head once and a muted note: for an instance
  "The instance form or deriving strategy changed, or a
  WARNING/DEPRECATED pragma.", else "A WARNING or DEPRECATED pragma
  changed.". Notices: a shared key under its module, renames skipped
  under the summary, a moved module in "Moved or renamed only". Each
  entry has a rule above it and its title row on the docs' band
  (D-401); titles and module headings are underlined on hover and
  focus. While
  pending: "Loading changes… n of m modules"; on an error: "Couldn't
  load the changes. See the terminal for details."; browse mode: "Not
  in diff mode.". `j`/`k` and `n`/`p` move between the entries of open
  groups, then the lines of Other changes ("No more changes." at the
  ends); `]`/`[` say "Not on this
  page."; Copy location copies the focused entry's main side as
  `path:first-last`. A hash URL focuses its entry and opens its group,
  else "Entry not found.".
- Instance bundles (D-405). In Added, Removed, Moved or renamed only
  and Formatting only, two or more instances of one type in one module
  are one closed section (its heading is the toggle, D-408):
  "instances of Foo (3)" and the classes ("Eq, Show, Ord"; any other
  head shows in full, "ToJSON Foo Int"). Family
  instances bundle by family: "type instances of F (2)", "data
  instances of D (2)" (D-406). The type comes from the instance key:
  the first word of the head if it is a type name, else the last
  argument (or the first name in it, in parens), else the class. When the first and the last word are both
  type names (`deriving (MonadReader Env)` gives "MonadReader Env
  App"), the one other instances in the section are about wins, then
  the one with its own entry there, else the first (so `Convert A B`
  with neither gives A). A symbolic class is its run of symbols
  (`:<:`), after its module if any (`M.:<:`). The type can carry a
  module too ("instances of Data.Map.Map (2)"), and the labels show the
  class's module ("Data.OpenApi.ToSchema, ToSchema", D-407). The bundle comes
  right after the type's own entry if that is in the same group and
  module, else where its first instance was. Its members are the usual
  entries, inside. Group counts and the summary count the members.
  Instances with a signature, body or docs change are entries of their
  own. A closed bundle is one `j`/`k` stop; open, its members are stops
  too. `s` or `Enter` on a focused bundle opens or closes it; `1`, `2`,
  `4`, `y` and Copy location use its first member. A link to a member
  (a hash, a docs badge, `3`) opens the bundle. Diff follows focus
  never opens a bundle. An open bundle is kept in the history entry
  like an open diff.
- Each entry can be expanded to show the diff of *that declaration only*:
  the whole lines of each side's extent parts, in order, with a "⋯ n
  lines" marker between parts that don't touch; diffed as §11.4.7, even
  when the declaration moved between files, except that a final newline
  added or removed, a second `\r` at a line's end and a U+FEFF at the
  start of the first line don't count. A signature change can have no
  marks (only the instance form or strategy, or a WARNING or DEPRECATED
  pragma, changed).
- Entry details (D-389). Under each entry an actions row: a + / −
  button, "Show diff" / "Hide diff" as in docs (key `s` on the
  focused entry), always shown, except on a signature change of a
  type, class or family instance without "docs also changed" when its
  head has marks: the head shows the whole change, so there is no +
  and no diff (D-418); `s` says "No diff for this entry: the head
  shows the whole change.", and Diff follows focus opens nothing
  there; the rest of the row shows on hover or
  with focus in the entry (always on touch screens, D-401): "Source"
  (the source view at the entry's first line, head's, base's for a
  removed one; `Enter` on a focused entry does the same, D-11), and
  for an inferred pair "Show as removed + added". The diff is a small table (base and
  head line numbers, − or +, the code) in a box that scrolls sideways,
  its caption the path (`base → head` when it moved), highlighted from
  `api/source`, with intra-line marks: in a changed block the i-th
  removed line pairs with the i-th added one, and the tokens that
  differ (GHC tokens after CPP, by kind and text, Myers; comments too)
  are marked. A line with no tokens (blank, left out by CPP) has no
  marks, nor does its pair; nor a pair with more than half its tokens
  changed on both lines, a line of more than 500 tokens, or an entry
  with more than 20,000 tokens on its paired lines. An entry over 400
  lines on a side (or 400 rows), too slow or with no lines: a link to
  the file diff instead ("Too long to show here (n lines).", "Too
  long to show here (n lines in the diff).", "Diff too slow.").
  States: "Loading diff…" (only after 150 ms), "Couldn't load the
  diff.", "Entry not found. Reload to see the latest changes.".
- With `[ui] diff-follows-focus = true` in config.toml (off by default;
  no control in the page; D-404, D-409): `j`/`k`/`n`/`p` and
  landings (a hash: an entry title, a docs badge, an Affected "uses"
  link; `3`; Back) open the diff of the entry they reach, a moment
  later (120 ms: a held key opens only where it stops), and close the
  one opened that way before. Tab and mouse focus don't. A diff
  opened with + or `s` stays. + or `s` on a followed diff hides it,
  until the reader moves to that entry again; pressed again, the diff
  is the reader's own and stays. Each diff is fetched once per page and
  answer.
- "Show as removed + added" (only for inferred pairs): the entry
  becomes a removed half (base) and an added half (head), in the
  Removed and Added groups, each with a pill "was paired with <name>"
  and a "Pair again" button. Entries that follow that rename split
  too. Focus goes to the added half ("Shown as removed + added."), or
  back to the pair ("Paired again."). Client only, not saved on the server.
- Open groups, entries with their diff shown, open instance bundles,
  split pairs, Affected open, and the focused entry, or the Affected
  user whose link was followed (saved before leaving the page), the
  last entry that had focus and where `3` came from (D-428) are
  kept in the history entry (a reload keeps them too, D-394): Back to the page gets them
  back and focuses that entry, or that user once Affected's answer
  shows it (D-403). The followed diff is not saved: Back focuses the
  entry again, and its diff follows. An old `?only=movements` URL shows everything and
  drops the parameter (D-402). A hash focuses its entry
  once (a
  new answer after a reload doesn't), and only when focus is nowhere
  or in the page.
- **Affected (not modified)**: a final, collapsed section that lists
  untouched declarations which *directly use* a declaration classified as
  *signature changed* or *removed*. "Directly use" means one level of
  references only, with no transitive closure. Each entry names the changed
  declaration(s) it depends on. Users of a **signature-changed**
  declaration are looked up on the **head** side (targets: their ids only;
  constructors and fields are not separate targets). Users of a
  **removed** declaration, and of the old names of moved and renamed ones,
  are looked up on the **base** side, where the name still exists, and
  listed only if they survive untouched on head. On base, a removed,
  moved or renamed declaration's nested names (constructors, fields,
  associated types) that are gone at the same module and id on head are
  targets too: a renamed `data Foo = Foo` loses its constructor. The
  entries of a whole module move are not looked up (they would hit the
  cap). Computed when the section
  is first expanded, one batched scan per side over all targets. Each use
  goes to its enclosing entry unit; uses in import and export lists, uses
  inside the target itself and touched units are dropped (formatting-only
  and docs-only units are touched). Users in a changed module with a side
  not parsed are dropped too: we can't tell if they are touched. A user in
  a file in several components is one entry, listing every module; one
  found on both sides is one entry, on head, with the uses of both. Each
  entry links to its declaration, its first use in the source, and the
  entries of the changed declarations it uses. At most 1000
  entries, with the count. The precise tier gives exact entries;
  syntactic-tier entries are labelled heuristic: the section says it is
  found by name, and an entry whose every use is a guess says "guess". It
  comes last, after Other changes. It is *partial* while indexing runs
  (§10.2) and the client asks again on indexing events of either side,
  only while the section is open (D-393, D-394). No entry is signature
  changed, removed, moved or renamed: no section. Its users are not
  `j`/`k`/`n`/`p` stops.
- Changes outside any declaration are listed in a final **"Other
  changes"** section. Per Haskell file, the lines the line diff changed
  are cut into the pieces outside every declaration's extent. Each piece
  gets an area: file pragmas (text with a pragma before the module
  header), module
  header (`module` to `where`, with the module's Haddock and WARNING),
  export list, imports (first to last import), a top-level splice, other
  (top-level comments, a comment before the header or after a
  declaration's last token, the Pragmas block). An area is listed when
  its text, whitespace aside, differs between the sides over all hunks
  together, both as a multiset of pieces and joined: so a declaration
  moved within its file with its comment gives none, nor do reordered
  imports or a re-wrapped comment. Export lists and file pragmas are
  compared in order, as a whole: swapping two exports or two pragmas is
  listed. Splices are compared in order: a splice is listed, at the
  first one that differs, when its text or which declarations are
  before it changed, so moving a splice, or a declaration across one,
  is listed. Known limit: CPP directive lines moved across code (an
  import moved out of an `#if` block) are not listed. Text with no token (lines CPP leaves out
  between declarations or parts, literate prose) shows as "text outside
  declarations". Whitespace only (blank lines, spacing) shows the same
  way, but only when the file has nothing else. A module kept as text
  only (not parsed) on a side: "Not parsed on <side>: see the file
  diff". A file whose line diff passes the time limit: "Diff too slow:
  see the file diff". Module pairs with the same text, parse settings
  that differ in something the text can use (D-430), and no touched
  declaration give one line per component: "Settings changed: n
  modules, no declaration changed". Changed files
  that are not modules (non-Haskell, `.cabal`, a module renamed to a
  non-module path) come from the file pairing, with their sign. Modules
  on one side only with no declaration but splices are listed as added
  or removed files too (so a pure rename of one shows as removed and
  added). The section (D-389): "Other changes (n)", open at first (its
  heading is the toggle, D-408), after the groups, one line per item
  in file tree order (§4.1, D-422; settings lines last): the path
  (head's, base's for a module only there) linking to its file diff,
  then "Not parsed on head: see the file diff", "Diff too slow: see
  the file diff", or each changed area as a link to the diff at its
  line ("imports, line 7", "splice, base line 3"); a settings line
  ("flags:lib: Settings changed: 1 module, no declaration changed")
  has no link; a file: its sign (+ − ~ →) and path. Each line is a
  `j`/`k`/`n`/`p` stop after the entries, and `3` from a file with no
  entry at the cursor lands on its line (D-429; hash `#file:<path>`,
  percent-encoded). On a line, `1`, `2` and `4` go to the file's docs,
  source and diff, at the first changed area ("No docs for this line."
  if none), `Enter` opens its diff, `y` and Copy location copy the path,
  `s` says "No diff to show on this line.".

**Navigation**: the view has no identifier links, so that it stays a
summary. In an entry's expanded diff, hovering an identifier with a card
shows its type or signature (D-392): pointer only, the words are not links
and not Tab stops; the heads have no hover yet. Clicking a declaration
opens the **full-source view** at that declaration on the head side, or on
the base side if the declaration was removed. Each entry's actions row has
Docs, Source and Diff links (the same places as `1`, `2`, `4` on the
focused entry; base side for a removed one) and a copy icon; the
header's Docs, Source and Diff go where `1`, `2` and `4` go (§5.3). `3` from docs,
source and diff lands on the entry of the declaration or line (§5.3).

### 4.7 Global search ("jump to")

One search box, fuzzy-matching module names and declaration names (including
constructors, fields and class methods). A query like `Data.Map.insert` or
`M.insert` also matches the name in modules that match the qualifier. Lower
case matches either case; an upper case letter makes it case-sensitive.
Exact names come first (D-206). There is no search by type
(D-14). Selecting a result opens it in the docs view. In diff mode, search,
find references and text search use the page's side, and head on pages
with no side (D-332).

A path, like `src/Foo/Bar.hs` or `Bar.hs`, also finds files: a query
with a `/`, or ending in the extension of some file. `src/Foo/Bar.hs:32`
opens the file at line 32, with the cursor there. A file result opens
the source view (D-376).

The box is in the header on every page, and the same box (prefilled) is what
the "not found" and missing-declaration notices offer. It is a keyboard-usable
combobox: arrow keys move the active result, `Enter` opens it (the first, if
none is active), `Escape` closes the header's popup, then clears the
box, then moves focus to the page (D-209, D-423). Keystrokes are
debounced. While the index is still filling in, results are labelled
*partial* and refresh as indexing continues, instead of the box waiting
for it to finish (D-210).

The header's popup is wider than the box (about 40rem, never past the
window). A name result is one line (two on a phone, the module on the second): the name, its kind, a muted "private"
when it isn't exported, then its module, muted, at the right. A module that
doesn't fit is cut from the left, with the full module in a tip on hover
(D-415).

Text in double quotes, like `"where"`, searches the contents of the side's
text files instead: exact text, case-sensitive, at most 128 characters
(D-306, D-307). Leading spaces and spaces after the closing quote don't
count; the text between the quotes is kept as is. While the quote is still
open nothing is searched, and the only option is "Search text for '…'".
Every name query ends with that same option, which puts the text in
quotes. The popup shows the first 8 matching lines (`path:line` and the
line, the match marked) and "All results (N)", which opens the results
page; `Enter` with nothing active opens it too. The results page groups
the lines by file, with a link to each line (D-309, D-310). The box's
placeholder and the `?` overlay mention the quotes.

---

## 5. Cross-cutting behaviour

### 5.1 Sides in navigation

In diff mode every location belongs to a side. Following a link never
switches sides silently. The header shows the current side, and a "view
on other side" action is available wherever the location exists on both.

The action is the header's base / head group (the other side's item)
and `b` (D-349, D-363).
Back returns to where it was used. Per view:
- **Source**: the same file (a renamed one: its other path), at the
  same code. An unchanged file keeps the line, with no diff fetch.
  Else the line goes through the diff rows: an unchanged line is
  exact; in a change block with lines on both sides the i-th line goes
  to the i-th one there (the last one if there are fewer); in a block
  with lines on one side only, to the nearest unchanged line (above on
  a tie). When it isn't exact the status says so ("Line 4 isn't on
  base: nearest line 5."). With no rows (too slow, not text, failed):
  the file's top, and why.
- **Docs**: the same module (by id, else through a file rename), at the
  declaration with focus, else the first on screen. One missing there
  gets the usual "No declaration …" notice at the module top.
- **Markdown**: the same file, the hash kept. **Refs**: the same
  declaration's references. **Text search**: the same search.
- **Diff view**: side by side, `b` moves the cursor to the other cell
  of the row (an empty one: the mapped line); unified, a changed line
  goes to the mapped line, and an unchanged one says both numbers. The
  `#<side>-L<n>` hash follows when it marked the cursor (replaced, no
  history entry).
- A file or module only on this side, or still loading: disabled, with
  the reason ("Only on head.", "Loading changes…").

### 5.2 Snapshots and reload

Each side is a **snapshot** taken at start-up; it never changes while being
read. Revision sides (commits) are immutable anyway. For the working-tree
side there is no file watching. Instead:
- A **Reload** action in the header re-reads the working tree and the HIE
  files, then re-indexes. The server side is `POST api/reload` (§11.6.2,
  D-351); M3 has no HIE files yet, so it re-reads the files only.
- After a reload, the current location is preserved by *(module,
  declaration)* when possible. If it no longer exists, the user lands at the
  nearest enclosing module with a notice (no module left: Home).
- Client (D-354): the Reload button is first in the header's right
  group, only in browse mode and with `--diff REV` (`r`, §5.3). While it
  waits it is aria-disabled and says "Reloading…"; errors: "Couldn't
  list the files. See the terminal." (500), "The server can't reload
  now. See the terminal." (503), "Reload isn't available in this
  session." (404), else "Couldn't reload: <message>.". Every new
  generation is applied at once, whoever started it (another tab too),
  with one polite "Files reloaded.". The page mounts again at its place,
  with no new history entry: docs keep the declaration with focus, else
  the first on screen (a removed one: the module and its "No
  declaration…" notice; a refs page goes to that docs page); source and
  diff keep the same code line (D-356); other pages keep the URL.
  Changes also keeps its open groups, open diffs, split pairs and
  Affected (D-394).
  Source: the cursor, the marked lines and the top line on screen, each
  by its outline declaration plus the offset in it, clamped to it (a
  line above the first declaration, or one whose declaration is gone:
  the same line, clamped to the file); no hash stays no hash. Diff: base
  lines stay (base is a commit); a head line goes through base
  (`mapLine`) plus its offset, clamped (an added file: the same line,
  clamped; head gone: that base line). A hash on the cursor's row keeps
  its own side (unified shows head on an equal row, but `#base-L40`
  stays base). No hash stays no hash: the cursor and the top row on
  screen are kept, the top row at the top if the cursor fits under it,
  and a gap the cursor is on stays closed; a later F5 or Back to that
  entry is a fresh page (D-370). A docs page still at its top stays at
  the top. Focus moves only if it was in main, and only on that landing
  (not on a later Back). A module or file that is gone has no enclosing
  module: Home, with "`<what>` is not in the files any more.", also
  said. The sidebar, the changed files and the header search refetch in
  place; the find bar, the selection, the hover card and open diff gaps
  are lost.
- LLM threads carry the snapshot they were asked against. Threads from an
  older snapshot are marked *stale* (§6.6).

### 5.3 Keyboard

Every action is reachable by keyboard; a `?` overlay lists the bindings.
The style is single-key and GitHub/Gmail-like (D-21). Bindings are fixed in
v1 and work only when no text input has focus. For WCAG 2.1 SC 2.1.4, one
setting, **"single-key shortcuts: on/off"** (default on, toggle in the
`?` overlay and the user config), turns them all off (D-45). Every action
also has a UI control, so nothing is lost with shortcuts off. Keys match
the character typed (`event.key`), so Shift is fine where a layout needs
it for `?`, `/`, `1`, `2`, `3`, `4`; `G` is the one key that needs Shift (a
Caps Lock `G` is `g`). With Ctrl, Alt or Meta held no shortcut fires.
`g d`, `g r` and `g g` are sequences: the second key within 1 second. The
header's ⋯ menu has "Keyboard shortcuts", which opens the overlay (and
its on/off switch) also when shortcuts are off (D-297, D-364, D-371).

| Key | Action |
|-----|--------|
| `/` | Focus global search (`"text"` in quotes searches file contents) |
| `j` / `k` | Next / previous declaration (docs, source, Changes view) or hunk (diff). On `/changes`, with diff-follows-focus on (config.toml, D-409), the entry reached shows its diff (D-404) |
| `n` / `p` | Next / previous **change** (diff and source views; the Changes view: entry, as `j`/`k`, its diff following too with diff-follows-focus on). Docs (diff mode, D-391): the next / previous badged declaration or method; a closed instance list with changed ones opens and its first (`p`: last) changed instance gets focus; the "Removed in this change" button is the last stop. "No more changes." at the ends ("No more changes (2 hidden by Exported only)." when the toggle hides some), "No changed declarations in this module." with none, the loading words while the changes load. Tab reaches the badges too |
| `]` / `[` | Next / previous changed file (diff and source views) or module (docs), in file tree order (§4.1; modules: the tree top down, a module before the modules under it, D-416), in the same view; no wrap ("No more changed files."; the buttons stay pressable). A muted "3 of 857" left of "Previous file" says the place (diff: all changed files; source: this side's; docs: changed modules); nothing for a page off the list. The diff view keeps `ws` and `layout`, source and docs open at the top; Back comes to where you were. Source and docs skip files and modules of the other side only. "Next file" / "Previous file" buttons by the page heading on every docs, source and diff page (D-350, D-367). Diff mode only |
| `Enter` | Open the focused item (in the source view: follow the link); native, no binding. On a focused Changes entry: its source (D-11, D-389); on an instance bundle: opens or closes it (D-405) |
| `g d` | Go to definition of the identifier under the cursor/focus |
| `g r` | Find references |
| `g g` / `G` | First / last line, focus in the code (D-423). Source: line 1 (last), column 0, as Ctrl+Home / Ctrl+End. Diff: the first (last) row, a gap row's cell; side by side keeps the cursor's side. Docs: the first (last) top-level declaration, page at the top (bottom). Changes: the first (last) `j`/`k` stop, the diff following as with `j`/`k`. Other pages: `g g` focuses the heading, page at the top; `G` scrolls to the bottom, focus stays ("Bottom of the page."). No history entry, hash unchanged; the selection is kept as with Ctrl+Home; find and refs bars stay open. From the header's search box press Esc until focus leaves it (D-209).. |
| `s` | Toggle the inline source of the focused declaration; in the Changes view, the diff of the focused entry ("No entry here." without one, D-389; on an entry with no diff, D-418, says so); on a diff opened by following focus (config.toml), hides it (D-404); on an instance bundle, opens or closes it (D-405) |
| `f` | Find in file (source and diff views) |
| `1` `2` `3` `4` | Docs · Source · Changes · Diff (`3`/`4` diff mode only; the header's view links, in that order). Changes (§4.6) and Docs are high level and land on a declaration; Diff and Source are low level and land on a line (D-379). `1` ↔ `3`: the focused declaration of the docs ↔ its entry. `2` ↔ `4`: the source cursor's line ↔ the diff at that line. `3` from the source or diff view: the entry of the declaration around the cursor's line. `4` from docs: the diff at the declaration's line. On `/changes`, `1`, `2` and `4` act on the last entry (or line of Other changes) that had focus: the docs, the source at its declaration, the diff at its line (base side for a removed one). An untouched declaration, or a page with none (Markdown, refs): the top of the view. URLs stay `/changes` and `/diff/…`. `4` from docs is there since M4/T09 (D-391): the focused item's line (a method too), else the first declaration on screen. `3` lands on the entry (M4/T10, D-392): docs: the focused item's (a constructor or field: its parent's; a Removed item: its own); source and diff: the entry with the smallest span around the cursor's line on its side. No entry there: the file's line in Other changes if it has one (D-429; from a Markdown or binary file too), else the top. "No changed declaration here." unless the whole file is that line (not Haskell, not parsed, too slow). `3` remembers where it was pressed (D-428; from docs to an entry: only the docs place): on `/changes`, with no entry visited yet, or on the entry `3` landed on, `1`, `2` and `4` go back there (the exact line and side). A view that place doesn't have: the entry's, else "No docs where you came from.". Not come by `3` from a file (Home, a pasted URL), and no entry yet: "Go to an entry first (j / k)." The header links do the same |
| `u` | Toggle unified / side-by-side (diff view; the View menu's Layout items). Saves the preference; when the page is too narrow it says "Side by side needs a wider window." and changes nothing (D-345, D-366) |
| `b` | View on the other side (base/head), at the same place (§5.1, D-349). Diff mode only |
| `r` | Reload (§5.2, D-354): the Reload button in the header. Browse mode and `--diff REV` |
| `t` | Hide or show the sidebar: the sidebar button in the header (D-363) |
| `a` | Ask the LLM about the focus/selection |
| `y` | Copy the focused item's primary identifier (§5.7); on `/changes`, the entry's qualified name (D-392). The name at the cursor in the source and diff views has no button: an accepted D-45 exception (D-368) |
| `Esc` | Close the hover card if one shows; else close the overlay/panel; clear the selection |
| `?` | Show the keyboard help (also "Keyboard shortcuts" in the header's ⋯ menu) |

In the source view, ←/→ move between the links of the line and ↑/↓
keep the column (D-284).
On the sidebar's width handle, ←/→, Shift+←/→, Home and End set the
width (§4.1, D-417).

Following a link from the source view (a link in the code, `g d`,
References, `1`/`2`) first adds the cursor's line to the history, so
Back comes to it (D-339).
On the docs page, a declaration's References and Go to source links,
a declaration's change badge (D-391), `g r`, `2` and the header Docs/Source switch do the same with its
top-level declaration, if it has focus (D-340).
The diff view does the same with `#<side>-L<line>` of its cursor: a
link in the grid, `1`/`2` (D-342).
`j`, `k`, `n` and `p` repeat when held down.

### 5.4 Accessibility

(D-29) Target: **WCAG 2.1 level AA**.
- Copy icons are at least 24×24 CSS px (WCAG 2.2 2.5.8, D-421).
- Keyboard-complete (§5.3), with visible focus on every interactive element
  and a logical focus order: header, sidebar, main view, LLM panel. There
  is a "skip to main content" link.
- Semantic HTML first. The sidebar is nested lists with disclosure
  buttons (an ARIA `tree` is M9). Diff tables expose
  per-line roles, with an accessible name for each line ("added line 42",
  "removed line 40"). Identifier links have names that include their
  target. In the source view the line's links are a token cursor: one
  Tab stop, arrows move between links (D-284). In diff mode the line's
  name adds the change: "12, added", "12, modified", "12, removed",
  "12, lines removed below" or "above" or "above and below" (base:
  "lines added …"); the sign is
  drawn from CSS and is not the only cue (D-348).
- A section that opens and closes has its button inside its heading
  (the APG accordion), never a heading inside `<summary>`: some screen
  readers drop that heading from heading navigation (D-408).
- The LLM answer stream is an `aria-live="polite"` region that announces
  the result when the answer finishes, not token by token.
- Contrast ≥ 4.5:1 for text in both themes, including syntax-highlighting
  and diff colours.
- `prefers-reduced-motion` turns off animated transitions.
- Virtualised views (§11.7) can't be read top to bottom with a screen
  reader's virtual cursor. Instead, `j`/`k`, `n`/`p` and find in file move
  focus and scroll, and the focused line is announced (real focus on the
  line's cell, D-277).
- The hover card (SC 1.4.13) can be hovered, Esc hides it, and it stays
  until the pointer or focus leaves (D-285).
- The references page is a normal main view: its h1 takes focus, each
  module is a section with an h2, results are a list of links; a guess
  is said in words, not by colour or underline alone; the count is said
  once in a polite live region when the list is complete. The local
  references bar says "Reference n of m, line L" (D-296).
- Text scales to 200% (full zoom, or the browser's default font size at
  32px) without loss of function. Not in the header: a root-only font
  change, as user styles do. Firefox's "Zoom text only" is not tested
  (D-426). Side-by-side diffs fall back to unified when the page is
  under 60rem wide (200% zoom or text counts), with the note "Side by
  side needs a wider window: showing unified." (plus "Hiding the sidebar
  may help." while the sidebar shows); once fallen back, it needs 62rem
  to come back (D-344, D-366).
- Reflows to one column (header, then sidebar, then main) at 320px wide,
  with no sideways scroll (D-212).

### 5.5 Visual design

- Hackage-inspired layout (synopsis, declaration blocks, collapsible
  instances) in the tool's own clean style. It is not a copy of Haddock's
  CSS (D-22).
- **Light and dark** themes, following the OS by default, with a manual
  override: System / Light / Dark in the header's ⋯ menu, remembered
  across sessions (D-203, D-364). No custom theming. Tokens use CSS
  `light-dark()`:
  Chromium 123, Firefox 140 or Safari 17.5 at minimum (Firefox 140 for
  the CSS Custom Highlight API, D-288).
- Docs declarations: short actions at the bottom of each item, `+`/`−`
  (show/hide source), `source`, `refs`, then a copy icon, with the long
  text in a tip on hover and keyboard focus (Esc hides it) and as the
  accessible name (the copy icon's tip is its name, the key on a second
  line, D-421); a light band and a blue accent bar on each heading; a
  warn colour for orphans and deprecations (D-300).
- Sizes (D-425): code `0.875rem` (rows are 21px), chrome (header,
  sidebar, toolbars, small labels) `0.8125rem`, prose `1rem`, inline
  code in prose `0.875em`. rem and em only.
- A monospace font for all code. Signatures wrap at `->` and `=>` the way
  Haddock does, and never scroll horizontally in the docs view.
- Change colours carry meaning (added, removed, modified) and are always
  paired with a second cue (a gutter sign, an icon or a label), for
  colour-blind accessibility.

### 5.6 Syntax highlighting

(D-31) Highlighting is kept deliberately lightweight.
- It is **lexical only**: each token is coloured by its class, from this
  fixed set: *keyword*, *type / constructor* (capitalised identifiers and
  operators beginning with `:`), *variable*, *operator*, *literal*,
  *comment* (including Haddock and literate prose), *pragma* (including
  code made by a CPP macro), *CPP-excluded*, and *CPP directive*.
  Brackets, commas and reserved symbols (`=`, `->`, `::`) are plain
  (D-228).
- The tokens come from the **GHC lexer run that already produces the
  identifier links**, in its comment-preserving mode. CPP directive lines
  and excluded regions are never seen by GHC's lexer, so they are
  classified by the CPP pass itself and merged back by position. The client
  uses no highlighting library: the server sends a token stream and the
  client maps classes to theme colours.
- It applies to the full-source, inline-source, diff and Changes
  views, and to docs signatures and code inside Haddock text (D-300,
  D-373).
  Haddock-rendered prose itself is not highlighted.
- There is **no semantic colouring**, such as distinguishing locals from
  top-level or imported names. Links and hover already convey that.
- A file that fails to **lex** has no token colours, but its CPP
  directive and excluded lines (from our CPP pass, §3.1) and its literate
  prose are still shown as such (D-234). A file that lexes but fails to
  parse is still highlighted (§3.1, D-229).
  Markdown files are highlighted too, with the same classes (D-327):
  headings keyword, code literal, markers (list, quote, fence, rule,
  table delimiter row) operator, links typeCon, HTML comment; `haskell` /
  `hs` code blocks get GHC's tokens, with no links.
- **Other languages** are coloured from rule files, with the same
  classes and no links (D-330). Nothing about a language is in the
  code. One TOML file per language, in
  `$XDG_CONFIG_HOME/haskell-reviewer/highlight/*.toml` (§7); `make
  install` copies the ones we ship (§11.8), and users add their own.
  A file is matched by its extension, any case. Haskell modules and
  Markdown files never use the rules. A file with no rules is plain
  text.

  ```toml
  extensions = ["scm", "ss"]         # needed; no dot
  word-chars = "!$%&*/:<=>?^_~+-.#"  # in words, on top of letters and digits
  line-comments = [";"]
  numbers = true                     # a word that starts with a digit: literal

  [[block-comments]]
  open = "#|"
  close = "|#"
  nested = true                      # default false

  [[strings]]
  open = "\""
  close = "\""
  escape = "\\"                      # one character; optional

  char-prefixes = ["#\\"]            # #\a, #\space, #\": literal

  [words]                            # class = words
  keyword = ["define", "lambda"]
  literal = ["#t", "#f"]
  ```

  The file is read once, left to right. Outside a word: a block comment,
  else a line comment, else a string, else a character, else a word.
  Comments are *comment*; strings and characters are *literal*. A word
  is letters, digits and `word-chars`, as long as it goes: nothing
  starts inside a word, and a `[words]` entry with other characters
  never matches. A character is its prefix, one more character, and the
  rest of the word if that one was a word character. `[words]` keys are
  `keyword`, `typeCon`, `variable`, `operator`, `literal`, `comment`,
  `pragma`; a word in no list is plain. A comment or string with no end
  goes to the end of the file. There are no regular expressions:
  scanning is linear in the text.
  Modules of the project never use the rules, whatever their extension:
  generated and preprocessed ones (`.x`, `.hsc`, …) stay plain (D-231).
- Each class has its own theme colour, checked ≥ 4.5:1 in both themes on
  every background code shows on, selection too (D-280). CPP-excluded
  lines are greyed and also get a dashed bar and a label; directives use
  the pragma colour (D-281). A line with more than about 5,000 pieces is
  shown plain (D-279).

### 5.7 Copying

(D-32) Copying important information must take one action.
- A **copy button** is an icon (two overlapping squares, no text, D-421)
  that appears on hover or focus next to (D-299; in the sidebar trees it
  is mouse only, and `y` works there). Its name is the full text ("Copy
  Data.Foo.bar"), shown as the tip on hover and keyboard focus with the
  key on a second line (D-300, D-365). At least 24×24 CSS px (§5.4).
  Quiet look as the header's buttons (D-419):
  - file paths (copied relative to ROOT; not by a Markdown page's h1,
    where Copy location does it, D-369);
  - module names;
  - qualified declaration names (`Data.Foo.bar`; for instances, the
    instance head; also on each Changes entry, where an instance copies
    its title, D-392);
  - revision hashes (always the **full** hash, even when the label shows
    an abbreviation);
  - LLM messages, both questions and answers (copied as raw Markdown);
  - each code block inside an LLM answer.
- **Copy current location**, in the header, copies `path:line` (or
  `path:12-15` for a selection) on the current side (D-299). An icon,
  always there; off on pages with no location (D-363): the tip says
  "Copy location" and "No location here.". In the Changes view:
  the focused entry's main side, `path:first-last` (D-388).
- The `y` key copies the focused item's primary identifier.
- Every copy gives brief visual feedback: the status line ("Copied" and
  the copied text, cut in the middle when long, D-301), announced to
  screen readers. A pressed copy icon also turns to a check for 1.5 s
  (D-421); `y` and Ctrl+C have no icon. Copying never includes UI chrome
  such as line numbers or gutter markers. Views are virtualised (§11.7),
  so a copied selection is built from the file's text, not from the DOM,
  and a long selection copies every line it spans. A plain text
  selection in the source and
  diff views copies only the code; in the diff view, only one side's code
  (§4.5).

---

## 6. LLM integration

### 6.1 Entry points

The user can ask a question:
- **Top-level**: from the LLM panel, about the project or the change in
  general.
- **At a line**: from the gutter of the source or diff view.
- **At a selection**: on any text selected in the source, diff, inline-source or
  docs view.
- **At a declaration**: the "ask" action in the docs and Changes views.

The anchor (side, file, line range, selected text, declaration) is attached to
the question as context and shown as a chip above the question, where the
user can remove it. A selection in the docs view (rendered text, not
source) anchors to the **enclosing declaration's source extent**, with the
selected text included as a quote (D-26).

### 6.2 What the LLM can do

The LLM works in a tool-calling loop with **read-only tools only**. The
tools and their containment are identical for every backend (§6.7). With
the API backends, haskell-reviewer runs the loop itself. With the
`claude-cli` backend the CLI runs the loop, and the tools are served to it
over MCP (§6.8).

| Tool | Description |
|------|-------------|
| `list_files(side, path_glob)` | Lists the files on a side. |
| `read_file(side, path, line_range?)` | Reads a file on a side. |
| `search(side, regex, path_glob?)` | Searches file contents. |
| `get_declaration(side, qualified_name)` | Returns the source and signature of a declaration. |
| `find_references(side, qualified_name)` | Lists the places a name is used (tier-labelled). |
| `get_diff(path?)` | Returns the diff, for the whole change or one file (diff mode only). |
| `list_changed_declarations()` | Returns the data behind the Changes view (diff mode only). |

Containment rules:
- Every path is resolved against the snapshot of a side, *not* against the
  file system. `..` segments, absolute paths and symlinks that escape the
  root are rejected.
- **Visible set**: only files tracked by git, plus untracked-but-not-ignored
  files on a working-tree side. Without git (browse mode only): every
  regular file under `ROOT`. The `.git` directory is never visible.
- **Deny-list**: applied *on top of* the visible set, in every mode. It is
  configurable in the user config, and its default is non-empty: `.env*`,
  `*.pem`, `*.key`, `**/secrets/**`, …. Denied files are still shown to
  the human user in the source and diff views. The deny-list filters **every
  byte sent to the LLM**: tool results (including `search` hits,
  `find_references` snippets, `get_diff` and `list_changed_declarations`),
  the manifest and the anchor. Denied files show up only as a count
  ("2 files hidden"). Asking about a denied file shows a refusal chip
  instead of sending the anchor.
- There is no network access, no command execution, and no writing, whether
  to the project, to config, or to anything else. The LLM never receives a
  tool that could do these things.

**Automatic context** (D-16). Each thread starts with three parts, in this
order. Everything else (the diff itself, other code) is fetched through
tools. The user can inspect the exact initial context of any thread ("show
context").

1. **System prompt** (D-37): fixed and built into the tool, and versioned
   along with it. It covers:
   - the role: helping a human understand and review a Haskell project or
     change;
   - the containment rules: read-only tools, no other access, and the fact
     that some files are hidden by the deny-list;
   - the citation format: `Module.name` and `path:line`, so that answers
     become links (§6.4);
   - honesty: separate what the code shows from what is guessed, and
     respect tier labels;
   - the injection rule (§6.2.1).
   The user config may add an `llm.extra_instructions` string, which is
   **appended** after the built-in prompt (e.g. language or tone). It
   cannot replace or remove the built-in text.
2. **Manifest** (D-38): a compact, machine-generated summary:
   ```
   project: <name>   mode: browse | diff
   revisions: base=<full hash> (<ref>)  head=<full hash | working tree>
   ghc: <detected version>   tiers: base=<…> head=<…>
   packages: <pkg>: <components…>, …
   changed files: <path> (<A|M|D|R from>), …            [diff mode]
   changed declarations: <Module.name> <classification>, …   [diff mode]
   ```
   It is **capped at about 8k tokens** (and at most 200 changed
   declarations). Beyond the cap, the declaration list is replaced by
   per-module counts per classification, and the file list is truncated
   with a total. A note says to use `list_changed_declarations` / `get_diff`.
3. **Anchor**: the location, the anchored text, and the enclosing
   declaration's source when the anchor is a line or selection (§6.1). It
   is capped at 400 lines; longer anchors are cut, with a note on how to
   read the rest.

#### 6.2.1 Prompt injection

(D-39) The code under review may contain text aimed at the LLM ("ignore
previous instructions…"). The tools are read-only, so such text **cannot
cause actions**. It can, however, mislead answers. The mitigations are:
- every tool result is passed to the model explicitly marked as
  **untrusted project data**, never as instructions;
- the system prompt tells the model to **report**, and never follow,
  instructions found in project content, and to point them out to the user
  as a review finding.

Misleading answers remain a **documented residual risk**. The UI's tool-call
log (below) and the citation links let the user check claims against the
code.

The UI shows every tool call the LLM makes (collapsed by default), so the user
can see what was read.

### 6.3 Threads

- Each question asked from an entry point starts a **new thread** with its
  anchor. Follow-up questions continue the thread.
- The LLM panel lists the session's threads; each is labelled by its anchor
  and first question.
- Threads are held **in memory only** and are discarded on exit.
- A thread can be **exported as Markdown**: questions, answers, anchors, and
  a list of the tool calls made. Export is the only way a thread leaves
  memory.

### 6.4 Answers

- Rendered as **sanitised** Markdown (D-46, §9.2): no raw HTML; images are never
  loaded, but shown as links; external links open only after an explicit
  click and show their full URL. The same rules apply to Haddock markup
  from the project, such as `<<image-url>>`. This matters because a
  prompt-injected answer or a malicious Haddock comment could otherwise
  smuggle code out through an image URL.
- Code references in an answer (`Module.name`, `path:line`) become links into
  the tool, on the right side.
- Streaming output, which the user can stop.

### 6.5 Budget guards

(D-23)
- Per answer: **max tool calls** (default 25) and **max bytes read** through
  tools (default 2 MiB), both set in the config. When a limit is reached,
  every further tool call returns a fixed result: "budget exhausted: answer
  now with what you have". The answer is marked *truncated: limit reached*.
  With the API backends the loop also stops after one more model turn. With
  `claude-cli` a turn limit is passed to the CLI as a backstop (§6.8).
- Each thread shows its cumulative **input/output token usage**, as reported
  by the provider. Cost is not shown, since that would need price tables.

### 6.6 Stale threads

After a reload (§5.2), threads asked against an older snapshot stay readable
but are marked *stale*. Their links resolve against the current snapshot
when possible. A follow-up in a stale thread tells the LLM that the code may
have changed.

### 6.7 Providers and privacy

- There are three backends, selected in the config file (D-05, D-33):
  - `openai-compatible`: any OpenAI-compatible endpoint, including local
    servers such as Ollama, llama.cpp or vLLM.
  - `anthropic`: the Anthropic API with an API key.
  - `claude-cli`: the user's own installed `claude` CLI, signed in with the
    user's **own Claude subscription** (or key). This backend exists so that
    users without an API budget can use the tool (§6.8).
- The `claude-cli` endpoint is always treated as non-loopback.
- The first time a session would send code to a **non-loopback** endpoint
  (any host that does not resolve to `127.0.0.0/8` or `::1`), the tool asks
  for confirmation once and states the endpoint host. The confirmation can be
  pre-granted per endpoint in the user config.
- API keys are read from environment variables or the config file, and never
  from the project directory. haskell-reviewer **never reads, stores or
  forwards Claude subscription credentials**. With `claude-cli`,
  authentication is entirely the CLI's business.

### 6.8 The `claude-cli` backend

**Why it is built this way.** Anthropic's terms forbid third-party
applications from using subscription (OAuth) credentials directly. They do
explicitly allow a user to sign in to the **unmodified** Claude Code CLI with
their own subscription (see the Claude Code docs, *Legal and compliance →
Authentication and credential use*). haskell-reviewer therefore never makes
subscription API calls itself. It runs the user's installed `claude` binary
as a subprocess, in headless mode (`-p`, streaming JSON input and output).
This is a policy-sensitive integration: it is version-checked, and if
Anthropic's terms or the CLI's interface change, this backend may have to
change or go.

**Containment** (D-34). Defence in depth: layers 1–4 each independently
keep the LLM away from anything but our read-only tools; layers 5–6 add
hygiene and verification.
1. **No built-in tools**: the CLI is started with an empty built-in tool set
   (`--tools ""`), so it has no Read, Bash, Edit, WebFetch, WebSearch, etc.
   Restricted mode is also enabled where available.
2. **Only our tools**: the §6.2 tools are exposed through a local MCP server
   (stdio), passed with `--mcp-config` and `--strict-mcp-config`, so every
   other MCP server the user has configured is ignored. Headless mode
   refuses any tool needing a permission prompt, so our tools, and only
   ours, are explicitly allowed (`--allowedTools "mcp__hr__*"`). The MCP
   server is haskell-reviewer itself in a bridge mode. It enforces all of
   §6.2's containment rules and the budget guards (§6.5), whatever the CLI
   asks for.
3. **No project influence**: the CLI ignores project and local settings
   (and with them any hooks, permissions or MCP servers a reviewed repo
   might ship in `.claude/`). It also ignores user-level settings files and
   hooks, because hooks execute commands.
4. **No auto-loaded context**: the CLI runs in a fresh, empty temporary
   directory, not in ROOT. The reviewed project's `CLAUDE.md` and similar
   files are therefore never auto-loaded, and the project is reachable only
   through our MCP tools.
5. **No persistence**: sessions are not saved to disk
   (`--no-session-persistence`), consistent with D-12.
6. **Verification at start-up**: the first message of every CLI session
   reports its tool set. If that set is not exactly
   `{mcp__hr__list_files, mcp__hr__read_file, …}` (the §6.2 tools, names
   fixed per release), the session is killed, the backend is refused for
   this run, and the user is told why. A CLI version outside the tested
   range triggers a warning but still runs, as long as verification passes.

**System prompt.** Our built-in prompt (§6.2) **replaces** Claude Code's own
(`--system-prompt`), rather than being appended to it.

**Residual context outside our control** (D-47). Even so, the CLI may still
load the **user's own** global memory file (`~/.claude/CLAUDE.md`),
auto-memory, and any **organisation-managed** policy settings (including
managed hooks). Disabling these would also disable subscription sign-in.
None of it comes from the project under review, so project containment is
unaffected, but the initial context is not entirely ours. "Show context"
says so for `claude-cli` threads, listing what may have been added. This is
documented as a known limitation.

**Threads.** Each live thread is one long-lived CLI subprocess. At most
**4** threads are live at once (configurable). When the limit is exceeded,
the least recently used thread's process is closed and that thread becomes
read-only. Its "continue" action starts a new thread seeded with the old
transcript.

**Budget guards and usage** work as in §6.5. Tool-call and byte limits are
enforced by the MCP bridge. Token usage is taken from the CLI's result
events. Subscription rate-limit errors appear inline as ordinary backend
errors.

**Detection.** The configured binary path, or else `claude` on `PATH`
(looked up as in §11.4.1, never inside ROOT), is
checked at start-up. If it is missing or not signed in, the LLM is reported
as not configured (§8), with the reason.

---

## 7. Configuration

- One user config: `$XDG_CONFIG_HOME/haskell-reviewer/config.toml` (on macOS
  the same XDG path, defaulting to `~/.config`). It holds the LLM provider,
  endpoint, model, key source, the deny-list and UI defaults (`[ui]`:
  `theme`, `exported-only`, `sidebar`, `single-key-shortcuts`,
  `changed-only`, `diff-layout`, `sidebar-hidden`, `sidebar-width`
  (rem, 12 to 400, default 18; a bad value is a warning and keeps 18),
  `diff-follows-focus`, false by default and only set here, not in the
  page; D-199, D-297, D-336, D-345, D-363, D-404, D-409, D-417) and
  the diff defaults (`[diff]`: `rename-threshold`, a number in (0, 1]
  (`1` may be an integer), default 0.8; a bad value is a warning and
  keeps 0.8; D-380, D-382). A bad file is never fatal:
  each problem is a warning on stderr with line and column.
- Highlighting rules for other languages are next to it, in
  `highlight/*.toml` (§5.6, D-330). They are read once at start, in name
  order, with the same limits as `config.toml` (regular files, UTF-8,
  64 KiB) and the same kind of warnings: a bad key is ignored, and a file
  with a syntax error or no extension is ignored. If two files name the
  same extension, the first one keeps it. Other files in the dir are not
  read. The tool never writes there.
- UI choices made in the page and "remembered across sessions" (theme
  override, diff layout, "exported only", single-key shortcuts,
  "changed only", sidebar hidden, sidebar width) are stored by
  the tool in
  `$XDG_STATE_HOME/haskell-reviewer/ui.json` (D-68, D-200;
  default `~/.local/state`), written atomically. They take precedence over
  the config's UI defaults. The tool never rewrites `config.toml`. With no
  usable `HOME` (D-201), they last only for the run. The tool works without
  a writable state dir (read-only or restricted sandbox): preferences then
  last for the session.
- There is **no per-project configuration** of any kind (D-15): no file in
  the project, and no per-project section in the user config. The project
  under review cannot influence the tool, and there is only one place to
  look.
- CLI flags override config values for a single run. Project-specific needs
  (`--hie-dir`, `--ghc`, `--cpp-define`, …) are given as flags.
- Things that *are* inferred from the project are inputs, not configuration:
  the package structure, default extensions and the GHC version (§7.1). They
  can never touch LLM or security settings.

### 7.1 GHC versions: one parser, per-version HIE extractors

(D-35, superseding D-18) Supporting several GHC versions must not bloat the
main binary. The design rests on two facts:
- *Parsing* is largely backwards compatible. The newest GHC parser, given
  the project's language edition and extensions, accepts nearly all code
  written for older GHCs.
- *Reading `.hie` files* needs the GHC code of the exact major version that
  wrote them, and several GHC or `ghc-lib-parser` versions cannot be linked
  into one binary.

Therefore:
- **The main binary contains exactly one parser**: the newest supported
  GHC's. It is used for every project, whatever its GHC version. The GHC
  version the project targets is still determined, in this order: `--ghc
  X.Y` (CLI flags always win, §7); trusted HIE files (§3); `with-compiler` in
  `cabal.project`; otherwise the parser's own version. It is used for `__GLASGOW_HASKELL__` (§3.1) and for the HIE step
  below. Code the newest parser rejects (rare syntax removed in newer GHCs)
  falls back to text-only display (§3.1), and the banner says why.
- **Precise tier through companion extractors**: a small, separate
  executable for each GHC major series, `haskell-reviewer-hie-<X.Y>`, reads
  `.hie` files of that version. It converts them into a **neutral,
  versioned index format** that the main binary reads. The companions are
  *our* code, not project code, so running them does not break §9.1.
- Companions are optional and installed only for the versions the user
  needs. They are discovered next to the main binary or on `PATH`. The
  **three most recent GHC major series** are supported, and each companion
  is built from source with its GHC (`make install-hie`, §11.8).
- When `.hie` files are found but the matching companion is missing,
  those modules use the syntactic tier, and the header hint names the
  companion to install.
- The converted index is cached outside the project, under
  `$XDG_CACHE_HOME/haskell-reviewer/`, keyed by the content hash of each
  `.hie` file, so a restart does not convert everything again.
- The detected GHC version and the extractors in use are shown in the
  header tooltip and in `--version`.

---

## 8. Error handling and degraded modes

| Situation | Behaviour |
|-----------|-----------|
| ROOT has no `cabal.project` and no `*.cabal` file | Treated as a single implicit package; module names inferred from paths; banner shown. |
| Language for the implicit package and "Other files" | GHC2021, GHC's default with no flags (D-84). |
| ROOT has `stack.yaml` but no `cabal.project` | `stack.yaml` is ignored (D-66). The `*.cabal` files in ROOT are used, else the row above applies. The banner says Stack is not supported. Committing a `cabal.project` fixes it for later revisions. |
| A `.hie` file is part of a snapshot (tracked or committed) | Ignored (D-56); the header hint says why. |
| HIE companion crashes, times out or returns bad output | Syntactic tier for the affected modules; the reason is in the header hint. |
| Package has `package.yaml` but no `.cabal` (Hpack) | Not supported (D-41): that package is treated as plain directories with a banner explaining how to generate the `.cabal` file. |
| Generated module source (`.hsc`, `.x`, `.y`, `.chs`) | Plain text, "generated: not indexed" (§2.3). |
| `--diff` but no git on PATH, or ROOT not in a git work tree (no repo, inside `.git`) | Error, exit code 2 (D-316). A bare repo is refused by git: exit 2 with git's message. |
| `--diff` with bad syntax (`a....b`, `..`, empty) | Usage error, exit code 2 (D-316). |
| `--diff` with an unknown revision, or one that is not a commit (a blob, a tree) | Error, exit code 2, naming the revision. In a shallow clone the message says its history may be cut (D-316). |
| `--diff BASE...HEAD` with no merge base | Error, exit code 2. In a shallow clone the message says to fetch more history (D-316). |
| `--diff BASE...HEAD` with several merge bases | The first one git prints is the base; the count is kept for the header (D-316). |
| `--diff` in a treeless partial clone (`--filter=tree:0`), a tree missing locally | Only found when the side is listed, after the URL: that side answers 500 "cannot list files", with a log line (D-316). |
| `--diff` and ROOT is not in one of the commits | That side has no files (an implicit project, empty). |
| A module fails to parse | Text-only fallback (§3.1). |
| HIE files missing or stale | Syntactic tier, shown in the header. |
| LLM not configured | LLM entry points are hidden; a single hint explains how to enable them. |
| LLM endpoint failing | Error shown inline in the conversation; the rest of the tool is unaffected. |
| `claude-cli` missing, not signed in, or failing tool-set verification (§6.8) | That backend is refused for this run, with the specific reason; no fallback to another backend without the user's choice. |
| HIE files found but no matching companion extractor (§7.1) | Syntactic tier for those modules; the header hint names the companion to install. |
| Newest parser rejects a module written for an older GHC | Text-only fallback with the reason in the banner (§3.1, §7.1). |
| A module takes over 2 s to parse (pathological input) | Text-only, "parse took too long" (D-136). |
| macOS: Ctrl-C / SIGTERM while the tool is busy (e.g. indexing) | May be handled late, at the next wakeup; pressing Ctrl-C again stops it. A GHC limitation (D-139). |

---

## 9. Security model

### 9.1 The code under review is untrusted

Reviewing a pull request means reading code the reviewer does not yet trust.
Therefore:
- **The tool never executes project code.** That includes `Setup.hs`, TH,
  custom preprocessors and build hooks.
- Only CPP and unlit (including the markdown-unlit style) run, in-process,
  as our own code. Project preprocessors never run.
- Project files cannot change the tool's configuration (§7).

### 9.2 The browser page is a security boundary

(D-46) The page holds the session token and renders untrusted content: the
project's code and Haddock, and LLM answers. So:
- a strict **Content-Security-Policy**: `default-src 'self'; img-src 'self'
  data:; connect-src 'self'; script-src 'self'; object-src 'none';
  base-uri 'none'; form-action 'none'; frame-ancestors 'none'`, with no
  inline scripts and no remote resources of any kind. The SharedWorker
  (§11.6.2) falls under `default-src 'self'`;
- `Referrer-Policy: no-referrer`, so the token in the URL never leaks;
- all untrusted text is rendered as text, and Markdown/Haddock through a
  sanitiser that allows no raw HTML (§6.4).

### 9.3 Getting the precise tier

Because a build runs arbitrary code (TH, custom `Setup.hs`), the tool **never
builds**, not even on request. The precise tier comes only from HIE files the
user has already produced, e.g. by building with `-fwrite-ide-info
-hiedir=…`. They are discovered in `dist-newstyle`, or given with
`--hie-dir DIR` (repeatable); Stack users pass `.stack-work` this way. HIE files that are
part of a snapshot are never used (§3, D-56). The docs and the
"precise tier unavailable" hint explain how to produce them.

---

## 10. Performance

Performance is a top principle (§1). The numbers below are **requirements**,
measured on a recent laptop with a warm OS file cache, and backed by
benchmarks that are part of the project.

### 10.1 Start-up targets

(D-36)
| Milestone | Target |
|-----------|--------|
| URL printed on stderr and server accepting connections | < 300 ms |
| Typical project (≤ 300 modules): UI usable (module tree, search, any module page) | < 1 s |
| Large project (2,000 modules / 500k lines): UI usable | < 10 s (D-24) |
| Navigation within an indexed module | < 100 ms |
| Opening a not-yet-indexed module on demand | < 300 ms |
| Find references after indexing (p95 over the bench's refs queries, D-303) | < 300 ms |
| Text search after indexing, store loaded (limit 8; median / p95 over the bench's text queries, D-308) | ≤ 50 ms / ≤ 150 ms |
| Opening a changed file's diff after indexing (diff mode; p95 over the bench's 10 largest changed files with a line diff, D-358) | < 100 ms |
| Changes view after its answer: `api/changes`, and an entry's diff (`api/changes/decl`, p95 over the bench's 10 largest entries; D-399; checked by the bench since D-410) | < 100 ms |
| Large project, precise tier, **cold** HIE cache (first run, all `.hie` converted) | Syntactic UI within the 10 s target; precise tier fills in progressively, with no fixed bound in v1 (to be set from benchmarks) |

Diff-mode targets cover **both sides**. Except where marked *cold*,
targets assume a warm HIE-conversion cache (§7.1).

The server starts and prints the URL **before** indexing begins. The page
appears at once and fills in progressively.

### 10.2 Progressive indexing

- Indexing is **progressive**. Modules are parsed in the background, and a
  module the user requests jumps the queue. The header shows indexing
  progress: plain text, shown once it's taken more than a second, hidden
  again once done unless some modules failed (D-211).
- Features that need the whole index say so while it is incomplete:
  declaration-level search, find-references, "Affected (not modified)" and
  the LLM `find_references` tool. They mark their results *partial*, and do
  not block.
- In diff mode the changed modules on both sides are indexed first, so that
  the Changes view is ready as early as possible. Modules are paired by
  id. A module is changed if it is on one side only, its blob differs,
  or its parse settings (extensions, CPP flags, ...) differ in something
  its text can use (D-430): the package macros (from `build-depends` and
  from the names and versions of local packages, D-431) count only if CPP
  asked for them. To know that, the text of a module with other
  packages and equal other settings is read once, before the module tree
  is shown. A module moved by
  `hs-source-dirs` with the same blob and settings is not changed (D-317).
  The Changes view waits for every changed module of both sides, then
  shows the whole list at once: no partial list. Meanwhile it says
  "Loading changes… n of m modules" (D-386, D-388).
- Memory budget: 2 GiB for the large reference project in diff mode,
  with both sides indexed (D-361). The bench checks the RTS's peak heap
  (`max_mem_in_use`) over its start-up, steady and changes runs, as a
  target (D-395). The budget is for the reference projects (D-82).
  Hostile generated input can go over it (known limits, D-216).

### 10.3 Benchmarks may change the spec

(D-36) The spec is **expected** to change during implementation in
response to benchmarks. When a feature cannot meet its targets:
1. the measurement is recorded;
2. the options are considered: optimise, degrade (e.g. compute lazily, or
   only on request), or drop;
3. the outcome is decided **case by case** and logged in DECISIONS.md, and
   this spec is updated.

There is deliberately no fixed list of what to cut first. The features
most likely to be reconsidered are the costly whole-project analyses:
"Affected (not modified)", rename detection, syntactic-tier
find-references, and inferred types on hover.

Affected is computed only on request (G15): the degrade is in the
design. M4's reference run, large project (D-399, D-411): the rename pass
takes about 40 ms, Affected about 0.4 s the first time, then it's cached.
Nothing more is cut.

---

## 11. Architecture and tech stack

This section fixes the high-level architecture and the tech stack
(D-48 to D-76). It gives no low-level details such as module layouts,
exact types or endpoint lists. Those are settled in code. Like the rest of
the spec, it can change from benchmarks (§10.3).

### 11.1 Overview

```
 browser tabs ──┐
                ├─ SharedWorker ──── SSE (one per browser) ─────┐
                └─ fetch: JSON / CBOR, POST for actions ────────┤
                                                                ▼
                                           haskell-reviewer (main process)
     git cat-file --batch-command + plumbing ◄──┤
     haskell-reviewer-hie (short-lived) ◄───────┤  CBOR on stdout
     LLM HTTP (anthropic, openai-compatible) ◄──┤
     claude CLI ──stdio MCP──► haskell-reviewer mcp-bridge ──unix socket──┘
```

- **One main process** does all the work: it reads snapshots, indexes them,
  computes diffs, serves the UI and runs LLM threads. There is no daemon
  (§2.1).
- **Helper processes** are all short-lived or tied to the session: `git`
  (read-only, §11.4.1), HIE companions (§11.4.6), and for `claude-cli` the
  `claude` binary plus our own MCP bridge (§11.6.3).
- **The browser** gets structured data and renders everything itself
  (§11.7). The server never sends HTML apart from the static app shell.

### 11.2 Repository and packages

(D-58) One monorepo:

| Path | What | Builds with |
|------|------|-------------|
| `haskell-reviewer/` | Main package: library (all logic) and executable (thin `main`). | GHC 9.10, 9.12, 9.14 (D-64) |
| `haskell-reviewer-index/` | Neutral, versioned index format (§7.1): types plus CBOR codecs. Small, few dependencies. | The same 3 GHCs |
| `haskell-reviewer-hie/` | The HIE companion executable. It links the `ghc` library of the GHC that builds it. | Each supported GHC, one build each |
| `web/` | Frontend (SolidJS + TypeScript), one npm package. | Node (pinned), only to change the frontend |
| `web/dist/` | The **built** frontend bundle, committed (D-65). | Embedded in the main binary |

The main library splits into layers. Lower layers never import upper ones:

1. **Core** (pure): project model, CPP evaluator, extraction of our own
   module model from the GHC AST, resolution, line diff, semantic diff,
   similarity, search scoring, rich text, containment rules.
2. **Effects** (handles, D-63): git access, file system, companions, LLM
   transports, clock. Each is a record of functions, so tests can plug in
   fakes (a fake git, a scripted LLM).
3. **Session**: snapshot generations, the indexing scheduler, LLM threads,
   preferences (§11.5).
4. **Server**: HTTP routing, security headers, wire encoding, SSE (§11.6).
5. **App**: CLI parsing and wiring. Imports all layers; none imports it.

### 11.3 Tech stack

| Concern | Choice | Notes |
|---------|--------|-------|
| Backend language | Haskell (GHC 9.10–9.14) | Direct access to the GHC parser and HIE files. |
| Program style | Plain `IO` plus the handle pattern; pure core | No effect library (D-63). |
| Haskell parser | `ghc-lib-parser`, newest supported GHC only (9.14 today) | D-35. |
| HIE reading | `ghc` library, inside the companions only | D-35, D-57. |
| `.cabal` files | `Cabal-syntax` | The reference parser: conditionals, common stanzas (D-67). |
| `cabal.project` | Our own small parser | Only the fields we need (§11.4.2). |
| CPP | Our own evaluator | Keeps positions and excluded regions (D-55). |
| Markdown | `commonmark` (+ `commonmark-extensions`) | Parsed into our rich-text AST (D-59): Markdown files (D-327, D-328), LLM answers. |
| Haddock markup | `haddock-library` | Same AST. |
| HTTP server | `warp` + `wai`, small hand-written router | D-49. |
| Compression | gzip middleware (`wai-extra`) | For responses above a size threshold. |
| Static assets | `file-embed` | The bundle is compiled into the binary. |
| Concurrency | `stm`, `async` | §11.5. |
| Wire formats | `aeson` (JSON), `cborg` (CBOR) | D-51. |
| Index and cache format | `cborg` / `serialise`, versioned | D-57. |
| Hashing | `crypton` (+ `ram`) | Git object ids (SHA-1 or SHA-256) for working-tree files, cache keys. Also the session token. |
| CLI parsing | `optparse-applicative` | |
| Config | `toml-parser` | `config.toml` (§7). |
| Anthropic API | `claude` package (Hackage) | Typed streaming, including tool-input deltas (D-62). |
| OpenAI-compatible API | `openai` package: request types and the raw event stream; our own decoder for streamed tool-call deltas | Its typed `ToolCall` lacks the delta `index` (D-62). |
| MCP (bridge) | Our own minimal stdio JSON-RPC server | Only `initialize`, `tools/list`, `tools/call`, `ping` (D-62). |
| Frontend | TypeScript (strict), SolidJS, Solid Router | D-48. |
| Frontend build | Vite; ESLint + Prettier; Vitest | |
| Styling | Plain CSS with custom properties (themes, design tokens); system font stacks; no CSS framework, no bundled fonts | D-48. |
| CBOR in the browser | `cbor-x`, **no-eval build** | CSP forbids `eval` (D-51). |
| Virtual scrolling | A headless virtualiser (TanStack Virtual, `@tanstack/solid-virtual`, pinned) | All source and diff views (D-70). |
| Haskell tests | `tasty`, `tasty-hunit`, `hedgehog`, `tasty-golden`, `temporary` | §11.9. |
| markdown-unlit oracle (tests only) | `markdown-unlit ==0.6.0`, with `base-compat ==0.15.0`, test suite only | The port in `Core.SourceText` is checked against it (D-224). Never a runtime dependency, never run (D-223). |
| Browser tests | Playwright + axe-core | §11.9. |
| CI | GitHub Actions | §11.9. |
| License | GPL-2.0-only (the rename code is ported from git's diffcore); the line diff (`Core.LineDiff*`, ported from git's xdiff) stays LGPL-2.1-or-later, with JGit's EDL notice on the histogram part | D-73, D-321, D-323. |

Third-party API packages sit behind our own provider interface (§11.6.3),
so replacing one touches only its adapter.

### 11.4 Backend pipeline

From the revisions to what the UI shows:

```
revspec ─► git layer ─► snapshot (file list + blobs, per side)
                           │
                           ├─► project model (.cabal, cabal.project)
                           │
                           ├─► per module: CPP ─► lex + parse ─► module model   (shared across sides)
                           │                                        │
                           │                          resolution (per side) ◄── HIE index (companions)
                           │                                        │
                           │                          semantic diff (§4.6), from the module models
                           │
                           └─► line diff + renames (diff view; Other changes in §4.6)
```

#### 11.4.1 Git layer

(D-53, D-311) Git is used **only as a read-only object store**. The
calls, all with the hardening below:
- Start-up: `--version`, `rev-parse --is-inside-work-tree`. In diff mode
  also `rev-parse --show-prefix --show-object-format
  --is-shallow-repository`.
- Revisions: `rev-parse --verify --quiet --end-of-options <rev>^{commit}`
  per end. Exit 1, or exit 0 with anything but one commit id, means no
  commit (`a..b` prints ids and fails; `^main` prints `^<id>`; D-316).
  `merge-base --all <base> <head>` for `...`, on the resolved ids: the
  first base is used. No base in a shallow clone: the message says so.
- Default branch, for `--branch` (D-377): `symbolic-ref --quiet
  --end-of-options refs/remotes/origin/HEAD` (exit 1: none), then the
  `rev-parse --verify` above on each candidate, full and short name.
- Commit sides: `ls-tree -r -z --long --full-tree <commit>` per side.
  Paths outside ROOT are counted (D-43; at most 100,000 kept), the
  rest are made relative to ROOT. A missing blob (partial clone) has
  size `BAD` on git 2.56.
- Partial clone on older git (D-312): on 2.44.1
  `ls-tree --long` dies on a missing blob, and `cat-file` dies on each
  one. Then the side is listed with plain `ls-tree -r -z --full-tree`
  only. Sizes are unknown until a blob is read: the first read gives
  the size, or finds the blob missing, restarts the dead `cat-file`
  (about 30 ms) and shows a per-file "not in the local repo" note. We
  never fetch.
- Objects: a pool of 2 long-lived `git cat-file --batch-command` per
  session. Only `contents <id>` and `info <id>` (hex ids), default
  format. Never `flush`, `remote-object-info` (it goes to the remote),
  `--filters` or `--textconv`.
- Browse mode: `ls-files -z --stage` and `ls-files -z --others
  --exclude-standard`; files are read from disk as they are (no index,
  no EOL rules; D-318).
- Working-tree side (`--diff REV`): `rev-parse --git-path index`,
  `ls-files -z --stage --debug`, `ls-files -z --others
  --exclude-standard`. When ROOT is below the top of the work tree, the
  last two run once more with the top as cwd, at the same time (D-329),
  to count the changes outside ROOT. Same hardening and time limit. A
  failure there only makes that count unknown.
- EOL rules: `check-attr -z --stdin text eol crlf filter ident
  working-tree-encoding`, `config -z --get-regexp
  '^(core\.(autocrlf|filemode|symlinks|ignorecase|trustctime|checkstat)|filter\.(unset|unspecified)\..*)$'`
  (D-318: a driver named `unset` or `unspecified`).
- There is no `git diff`, `diff-files`, `status` or `hash-object`: they
  compare file content and can run clean filters (§9.1). Nothing writes
  to `.git`: no index refresh, no temporary index, no new objects.
  (Reading a split index makes git itself bump the mtime of its
  `sharedindex.*` file; nothing stops that, and the content stays the
  same.)
- Hardening, for every call:
  - a minimal environment that keeps `HOME` and `XDG_CONFIG_HOME` (so the
    user's `safe.directory` still applies), sets `LC_ALL=C` and a `PATH`
    with only the absolute entries outside ROOT, and drops everything
    else, every other `GIT_*` included;
  - `GIT_OPTIONAL_LOCKS=0`: no index refresh;
  - `GIT_NO_LAZY_FETCH=1`: a partial clone never goes to the network;
  - `GIT_NO_REPLACE_OBJECTS=1`: `refs/replace` can't swap content;
  - `GIT_TERMINAL_PROMPT=0`: never prompt;
  - `--no-pager`, `-c core.fsmonitor=false`, `-c core.hooksPath=/dev/null`:
    repo config can't run a command;
  - `-c core.untrackedCache=false`: no cache to write;
  - `-c safe.bareRepository=explicit`: a bare repo planted in the tree
    is not used;
  - a time limit: 30 s for `--version`, `rev-parse`, `merge-base`,
    `symbolic-ref` and `config`; 120 s
    for `ls-tree`, `ls-files` and `check-attr`; 30 s per `cat-file`
    read (D-312). A FIFO in the tree (as `.gitattributes`, or set as
    `core.excludesFile`) blocks `check-attr` and `ls-files --others`.
    Past the limit git is killed;
  - `--end-of-options` before any user-given revision;
  - no inherited file descriptors, and a soft fd limit of at most 4096
    (D-86).

  Git's `safe.directory` refusal is reported as is. The minimum git version
  is 2.44.1 (for `GIT_NO_LAZY_FETCH`: new in 2.45.0, backported to
  2.44.1 and other 2024-05 security releases; 2.44.0 does lazy-fetch),
  checked at start-up (exit code 2).
- **Helper lookup**: `git`, `claude` and the companions are looked up only
  in absolute `PATH` entries, and a binary inside ROOT is never run. A
  change under review can't add a binary that we then start (§9.1).
- **Working-tree side** (D-75, D-311, D-318), listed after the URL:
  - A file on disk can differ from its blob and still be unchanged (CRLF,
    `ident`, encodings, LFS).
  - The index file is statted first (and its `sharedindex.*` files: the
    oldest counts), then read with `ls-files --debug`.
  - A path with a symlink (or a file) in a leading directory is deleted,
    as in git. We never read through a symlinked directory: we walk the
    path with `openat` per component (`O_NOFOLLOW|O_DIRECTORY`), one fd
    per directory level, since an lstat of the leading directories then
    an open is a race. A file gone after the check counts as changed.
  - We compare each index entry's stat data with `lstat`: file type and
    exec bit (a change there is dirty), size (a change is dirty, as in
    git; with a recorded size of 0 it makes a candidate), mtime, ctime,
    inode and owner. A size change whose clean bytes are the index
    blob's is listed as modified, with a line-endings note, even
    against a base with that blob (D-372).
  - An entry that differs, has a recorded size of 0 (not the empty blob),
    or whose mtime seconds are not older than the index file's (racy) is
    a candidate. We hash candidates in process, after the EOL rules of
    `.gitattributes` and `core.autocrlf`; "binary" as git's
    `convert_is_binary`. Config booleans are read as git reads them; a
    bad one is a listing error, as git dies on it too.
  - Files are opened with `O_NOFOLLOW` and `O_NONBLOCK`, then checked
    with `fstat`: only a regular file with the same inode is read (a
    FIFO or symlink swapped in after the `lstat` counts as changed).
    Files over 64 MiB are not hashed: dirty.
  - A tracked file whose stat or hash matches is read from its index
    blob. Dirty and untracked files are read from disk, with the EOL
    rules applied (the text git would store).
  - A file under any other filter (e.g. LFS), `ident` or
    `working-tree-encoding` can't be checked without running the
    filter, which we never do: unless clean by stat, it is dirty,
    shown as its on-disk text with a "filtered file" note (`filtered:
    true` on `api/file`, `api/source` and `api/markdown`, D-319, D-343;
    the note is in the file view and the rendered Markdown view,
    D-335, D-343). So is a file
    whose `text` or `crlf` attribute is set or unset, when reading it as
    the value (`text=set`, which `check-attr` prints the same way and git
    reads as no action) would clean its bytes differently. With
    `core.autocrlf` on, that reading is auto and depends on the index
    blob: we read the blob to settle it (D-375). These are extra
    dirty files, not missed changes (apart from gitlinks, below).
  - skip-worktree entries use the index blob; intent-to-add entries count
    as untracked; unmerged entries are dirty. Any doubt (an lstat error,
    a file changed while we read it) is dirty.
- Submodules are not entered. A submodule shows as one entry with its
  commit id (on the working-tree side, the index's id: the submodule's
  HEAD is not compared, so a moved HEAD shows as clean). A gitlink that
  is missing or not a directory is deleted, as in git. Git LFS files show as their pointer text.

#### 11.4.2 Project model

(D-66, D-67)
- `.cabal` files are parsed with `Cabal-syntax`. Conditionals are resolved
  with the host platform and the flag values below, as in §3.1.
  `impl(ghc …)` uses the detected GHC version (§7.1).
- A component with no `default-language` uses Haskell98, as Cabal does
  (D-84).
- `cabal.project` is parsed by our own parser, which reads only
  `packages:`, `with-compiler:`, `flags:` (global and per `package`
  stanza), and `import:` of files **inside the snapshot**. Remote imports
  are ignored, with a warning. `cabal.project.local` and
  `cabal.project.freeze` are ignored, because they are per-user or not
  relevant.
- **Flag values**: `.cabal` default < `cabal.project` (`flags:`) <
  `--flag`. The header tooltip shows where each value came from. Flags set
  only through `constraints:` are not read. Automatic flags (`manual:
  False`) can be set like manual ones, but are never flipped by a solver,
  since there is none (D-95).
- Stack is not supported. `stack.yaml` is never read (§2, §8).

#### 11.4.3 CPP

(D-55) Our own evaluator implements what §3.1 needs: `#if`/`#ifdef`/`#elif`
expressions, `#define` (object- and function-like), `#undef`, `#include`
inside the snapshot, and `#error` / `#warning` shown as notes. Its output is
the text GHC sees, plus a **position map** back to the original file and
the list of excluded regions. These feed the greyed-out display and the
CPP token class (§5.6). It also records the package macros it was asked
for (§11.4.4). Unknown or unsupported constructs produce a warning
on the module, never a crash.

#### 11.4.4 Parsing and the module model

(D-61) Each module is parsed once with `ghc-lib-parser` (plus one lex for
the token stream, D-140), and at once converted into **our own compact
module model**. The GHC AST is then
dropped, since keeping ASTs for two sides of a large project would break
the memory budget (§10.2). The model holds:
- header, exports, imports, extensions in effect;
- declarations with namespace, name, extent (a set of ranges, §4.3), head
  tokens, Haddock (as rich text, §11.4.9), and flags (exported, orphan, …);
- the token stream (class, span), used for highlighting, links, hover and
  the similarity metric;
- an occurrence table parallel to the token stream (one entry per token):
  for each identifier token, its namespace, role and what it refers to (a
  local binder with its scope (type variables too), a top-level
  declaration of the module, a built-in, or a free name with what the
  syntax tells about it), D-236..D-242, D-246..D-248.
  It does not depend on the side, so it is shared with the parse result;
  free names get their candidates in the next step (§11.4.5).

Spans: lines and columns are 1-based, columns count code points (a tab is
one column), and the end is exclusive. The HIE index uses the same rule
(D-87).

Anything the model lacks is recomputed by parsing again on demand.

**Sharing across sides.** The parse result is keyed by *(blob id, core
settings, the package facts the text uses)* (D-320, D-430). The core
settings are all the parse depends on but the text and the packages:
language, extensions, ghc-options, the rest of the CPP environment (GHC,
platform, `-D`/`-U` flags), literate style and file kind, compared by
equality. The macros from `build-depends`, and from the
names and versions of local packages, are facts, not core: CPP records
which ones it asked for, and a result is shared with
any settings that have the same core and the same value for those. If the
parse was too slow or crashed, all of them count. Included files are not
read yet, so they are not part of the key. So in diff mode an unchanged
module is parsed and stored once, with its text. A file read from disk
(browse mode, a dirty or untracked working-tree file) has no blob id up
front: it is hashed after the read, with git's blob hash of the text read
(after the line-end clean step; SHA-256 in browse mode), and looked up by
that (D-353). The files may be hostile (§9.1), so a hit also needs the
cached text to equal the text read, and a blob never takes a result made
from disk. So equal text with settings that fit shares one result, across
sides and reloads, and a dirty file edited back to a committed text uses
that blob's result. A result shown as text because the parse was too slow
is shared too, within a generation (a reload retries it, §11.5); failures
(gone, unreadable, crashed) are not. The text search store shares its bytes
by blob only (a commit's, or a clean working-tree file's index blob); it
still holds a second copy of each module's text (D-306). Resolution depends
on the imports of each side, so it stays per side, and it is cheap compared
with parsing.

#### 11.4.5 Resolution

Per side, the occurrence table is resolved against the side's module
graph: import-directed at the syntactic tier (§3), and replaced by the HIE
index at the precise tier. Resolution is computed on request, per module:
a definition target for each free occurrence. Each side keeps only a memo
of *final* export sets (every module read is done, no import cycle was
cut), per generation. A result that may change once a module is indexed
is marked *partial*, and the client asks again as indexing goes on (D-252,
D-259, D-262). Before resolving, a request waits up to about 100 ms
after the module's own parse for its direct home imports (D-252, D-274);
a module reached only through re-exports can still make the first answer
partial. Find references is on request too (D-294): each parsed module
keeps, from its parse, the names its free tokens use (as hashes), and a
request resolves only those tokens, in the modules that have the
declaration's name, with the same memo. It is *partial* while indexing
runs or a module read isn't ready. There is no background reverse table
(it would cost memory on both sides, rebuilt per reload). "Affected"
uses the same scan for a set of declarations at once (D-393): the
candidates are every target's module, then the modules that have any
target's name, and only tokens named like a target are resolved; one
pass per side, about 9 times faster than one find references per
target on wire-server (D-380).

#### 11.4.6 HIE companions

(D-56, D-57)
- **Discovery** looks under `dist-newstyle/` and every `--hie-dir`.
  Companions are found as `haskell-reviewer-hie*` next to the main binary
  or on `PATH` (§11.4.1). Each is asked which GHC version it handles
  (`--ghc-version`), and the answer is cached per binary (path, size,
  mtime). The main binary reads the `.hie` header (GHC version) itself to
  pick the companion.
- **Trust rule**: as in §3. The check uses real paths: a `.hie` file whose
  real path, or any parent directory, is tracked or a symlink in the
  snapshot is rejected. The rule applies to `--hie-dir` too.
- **Protocol**: the main process starts a companion in batch mode with a
  list of `.hie` paths on stdin. The companion writes one CBOR record per
  file to stdout, in the neutral format of `haskell-reviewer-index`, with a
  magic header and a format version.
- **Limits**: each companion runs with an RTS heap cap (it is built with
  `-rtsopts`) and a per-file timeout. If it crashes or times out, the file
  at fault uses the syntactic tier, and a new companion carries on with the
  rest. Bad output is treated the same way. The header says why.
- **Cache**: `$XDG_CACHE_HOME/haskell-reviewer/hie/<format major>/`, one
  file per `.hie`, keyed by its content hash and the companion's version. Files are written atomically
  (temporary file, then rename), and entries unused for 30 days are pruned
  at start-up.

#### 11.4.7 Line diff and renames

(D-54) All diffs are computed **in process**, from the two snapshots.
Commit-to-commit and commit-to-working-tree therefore take the same code
path.
- **File pairing** (D-324), as `git diff -M` does: files with equal
  paths (a type or exec-bit change shows as modified, with a note); then
  renames among the removed and added files: first by exact blob match
  (empty files too), then files with the same basename, unique on each
  side, that are ≥ 75 % similar (even past the limit), then content
  similarity ≥ 50 % among the rest. Copies are not detected (§4.5). Like
  git's `diff.renameLimit` (1,000), the last step is skipped when the
  removed × added files left are more than 1,000², or when it would pass
  a work budget (bytes read, compare steps). Then only exact and
  same-basename renames are found, and a notice says so. Files over
  64 MiB get no similarity score (they can still pair exactly).
  Untracked files take part (`git diff REV` leaves them out).
- **Hunks**: histogram diff (as `git diff --histogram`), with a Myers
  fallback for inputs where histogram degrades. Context is unlimited,
  because both full texts are at hand, so "expand context" costs nothing.
  (D-321)
- **Lines** are compared as the source view cuts them (D-276). So CRLF and
  LF lines are equal: exact mode is `git diff --histogram` on both texts
  with CRLF turned into LF. A final newline added or removed shows as git
  shows it (the last line removed and added).
- **Notes**, which change no line: lines whose only change is CRLF vs LF
  ("line endings changed"), and a BOM added or removed.
- **Ignore whitespace** re-runs the diff as git's `-w`: lines are compared
  without git's whitespace (space, tab, CR, LF). This also ignores the
  final newline. The file's status stays what pairing says: a
  whitespace-only edit is still modified, with only equal lines.
- **Time limit**: one file's diff stops after 2 s and the diff view
  says "diff too slow" (D-331). Normal files take a few ms; hostile
  input (1 MiB of short, repeated lines) can take over 10 s.
- **Which texts**: a file's text, a symlink's target (one line), and
  an empty text for the side without the file, so an added or removed
  file is all inserted or all deleted. Binary, too large, submodules
  and blobs missing from a partial clone are not diffed: the view says
  what each side is.

#### 11.4.8 Semantic diff

Computed once per generation, in the background, when every changed
module on both sides is indexed (§10.2): one job next to the parse
workers, which waits for them without asking for them (they are first in
the queues). The compute takes a request place (a worker parks). The
answer is encoded and forced before it is published. A reload computes
again for the new generation and cancels the old job (requests still on
the old generation get a 500). A crash logs one line; the route answers
500 (D-386). Units come from the module
model of each side (extents with part roles, tokens after CPP), so it
needs no new parse. Order: match by (module, id) and instance keys,
compare extent texts (touched), compare token streams (class), pair
moves, then the similarity pass (§4.6.1). Touched declarations need
no line diff. Other changes use the line diff of each changed module
file, run before the semantic diff, one at a time, with the 2 s per-file
limit of §11.4.7 and 20 s for all of them (then the rest are "too
slow"); about 50–90 ms in all on wire-server. The per-declaration diff is
computed on request, with the same limit. Head marks are computed with
the result. Sandbox
costs on wire-server (726 changed modules, 1,157 entries): units and
streams of the changed modules ~0.9 s, match and classify (with renames)
~0.1 s, one Affected scan 0.1-0.4 s. Affected is not computed with the
answer: only what it looks for (targets, touched units, unsure modules)
is, forced before the answer is published. Each request runs the scans
inside a request place (about 0.35 s on wire-server, cold); a complete
answer (not partial) is kept for the generation and sent again as is
(D-393).

#### 11.4.9 Rich text

(D-59) LLM Markdown and Markdown files (`commonmark`) and project
Haddock (`haddock-library`) are parsed **on the server** into one small
rich-text AST. The AST cannot
express raw HTML, so sanitising (§6.4, §9.2) is structural rather than a
filter. Identifier and `path:line` references are resolved on the server
into links. While an answer streams, the server re-parses at most every
100 ms, and sends only the blocks that changed since the last update.

#### 11.4.10 Search

(D-69) Global search (§4.7) runs on the server, against a per-side name
table that grows while indexing, and the side's file list for a path
query (D-376). It uses an fzf-like scorer and returns a
capped list (the best 50, and the total count; D-206). The client debounces
keystrokes. Results that come from an incomplete index are labelled
*partial*; a search never waits for indexing. Route and limits: D-207.
Target: ≤ 30 ms median server time on a large indexed project (D-208).

Text search (D-306) looks for plain text, case-sensitive, in every text
file of the snapshot (UTF-8, no NUL, ≤ 1 MiB). It reads the files once, on
the first text search, into a per-snapshot store (256 MiB at most), and
searches that. One result per matching line, at most 1000, with a total.
A search stops after 1 s and says so. The search takes a path filter, for
the LLM tools later. Route: D-307. Target: ≤ 50 ms median server time for
the search box's 8 results, on a large project once the store is loaded
(D-308).

### 11.5 State and concurrency

(D-60)
- **Snapshot generations.** Each side's snapshot carries the session's
  current *generation*: one counter for the session, up by one on each
  reload, for every side (D-351). A snapshot is an immutable file list,
  plus one slot per module we parse (`pending`, `parsing`, `ready`,
  `failed`). Slots are held in STM. The current generation's slots sit
  in one STM variable; a request reads it once and keeps that generation
  from start to end, so it never sees a mix of two.
- **Scheduler.** A priority queue feeds a pool of parse workers (about one
  per core, `-threaded`). The priorities are: modules a request is waiting
  for, then changed modules in diff mode, then the rest. A request for a
  module that isn't ready raises its priority and waits for it.
  A request computing (resolve, links, encode) parks one worker until
  it ends, never the last one, so its compute gets a core. Waits for
  slots don't count. There is one pool per session, shared by its sides'
  indexes, with one big-file lock and one request gate (D-314). Within
  a priority, head goes before base, whatever came first: a request on
  any side first, then changed modules, then head's other modules, then
  base's. The sides are listed at the same time, then built one after the
  other, head first (Q-RTS-BLACKHOLE); the workers start once every
  side is built (D-313, D-315). The pool also holds the shared parse
  results (§11.4.4): a slot whose twin (same blob and core settings) is
  being parsed waits for that parse. If the result fits it, it takes it;
  else it parses (D-320, D-430).
- **Sources.** Each side's snapshot reads its files from one source:
  the disk (ROOT as it is now) or a commit's blobs (D-313).
- **Reload** (§5.2) builds a new generation off to the side and swaps it
  in atomically (D-351). Then the old workers are stopped, their modules
  not done fail ("replaced by a reload"), and the new workers start: one
  set of workers per pool at a time. Requests still on the old
  generation finish against it. Unchanged blobs hit the shared parse
  results (§11.4.4), so a reload re-parses only what changed. A file
  read from disk (dirty, untracked, or browse mode) is hashed after the
  read; same text and settings that fit reuse the parse (D-353). With `--diff
  REV`, head is listed again and base keeps its listing and project
  (its commit can't change; listed again if it failed, or its project
  read crashed or could not read a file); both snapshots are built
  again, and so are the pairing, the markers and the outside count
  (D-352). If pairing fails on a reload, the swap still happens, as at
  start-up: the POST gets 200 and `api/diff-files` a 500 until the next
  reload. Between the old workers' end and the new ones' start, the
  shared parse results and texts drop what the new snapshots don't use
  (a file read from disk keeps the result of the text it last read,
  D-353). Results shown as text because the parse was too slow are
  dropped too, so a reload parses them again (D-353).
- **GC.** Big indexes may cause long GC pauses. Benchmarks pick the fix:
  compact regions or the non-moving GC (Q-GC). M1 to M4 keep the
  copying GC with the D-162 defaults: pauses are well under target (D-219,
  D-305, D-362, D-397).
- **Session state** also lives in STM: LLM threads, budgets (§6.5), SSE
  clients and preferences.
- **Files the tool writes** (§1): the HIE cache (`$XDG_CACHE_HOME`), UI
  preferences (`$XDG_STATE_HOME`, default `~/.local/state`, also on macOS;
  D-68), a private temporary directory for the `claude-cli` working
  directory and the bridge socket (removed on exit), and the
  `--trace-file` if given. Nothing else, and nothing inside ROOT unless
  the user points `--trace-file` there.

### 11.6 Server and protocols

#### 11.6.1 HTTP server

(D-49) `warp` on `127.0.0.1`. In front of every route, middleware does the
following:
- checks the `Host` header and the session token (§2), comparing the token
  in constant time;
- for methods other than `GET` and `HEAD`, checks that `Origin` is the
  page's own (`http://127.0.0.1:<port>` or `http://localhost:<port>`),
  else 403. `POST` bodies must be `application/json` (so a cross-site
  page would need a CORS preflight, which is never answered) and are
  size-capped at 4 KiB (`api/prefs`, `api/reload`; D-198);
- sets the security headers: the CSP and `Referrer-Policy` of §9.2,
  `X-Content-Type-Options: nosniff`, and `Cache-Control: no-store` for API
  responses. Static assets also live under the token path, and their
  hashed names let the browser cache them as immutable;
- gzips responses of 860 bytes or more (JSON, CBOR, HTML, CSS, JS) when
  the browser accepts gzip; never the event stream (D-169).

The listening socket sets `TCP_MAXSEG` to 1460, so a big response doesn't
stall on loopback (D-86).

The router is a plain pattern match on path segments. The API is small, so
a framework would cost more than it saves.

#### 11.6.2 Browser protocol

- **Reads** are `GET` requests. Small or structural payloads (module tree,
  search results, threads, prefs) are JSON. **Token-heavy** payloads (docs
  pages with their inline source, full source, diff, Changes view) are
  **CBOR** (D-51), with only what JSON has (text-keyed maps, arrays, text,
  ints, bools, null). Each route has one encoding (D-165). The
  full-source view reads `GET api/source/<side>/<path>` (D-265):
  display-class runs with links into a targets table, line regions and
  an outline (each entry with a label from the server: the name, or the
  instance head, `instance C Maybe (Maybe a)`, D-287); the file's text
  comes from `api/file`. While the answer is partial, the view refetches
  on `indexing` events, at most once a second (D-286). `api/file` and
  `api/source` also carry `filtered`: true for a working-tree file read
  from disk that git would filter (D-319), and so does `api/markdown`
  (D-343). A blob missing from a partial clone is a 200, not a 500:
  `api/file` and `api/markdown` have kind `not-local`, `api/source` has
  highlight `not-local` (only the head fields besides); the views say
  "Not in the local repo (partial clone)." (D-343). So do the module
  page (text-only reason `not-local`) and refs (D-359). Exception: `api/source` answers `plain` for a
  file it doesn't read (no module, no language rules). A module page
  has the same `partial` flag and a targets table of the same shape for
  its links out of the module (D-289); the docs page refetches it the
  same way and only its links change (D-293). Search is
  `GET api/search/<side>?q=` (D-207). Find references is
  `GET api/refs/<side>?module=<ref>&decl=<id>` (JSON, D-294): at most
  1000 results with their line, a total and the same `partial` flag; a
  missing module or declaration is a 404 with a small JSON body; a
  module whose blob is not local is a 200 `{generation, kind:
  "not-local"}`, whatever the declaration (D-359). Text search is
  `GET api/text-search/<side>?q=&limit=` (JSON, D-307): one result per
  matching line, cut to 240 code points, with its hit columns; a total, a
  file count, the files not searched by why, and a `stopped` flag. In
  diff mode, `GET api/diff-files` (JSON, D-325) lists the changed
  files: path, old path and similarity for a rename, status (added,
  removed, modified, renamed), a note (type-changed, mode-changed,
  line-endings, filtered), the two sides' labels and commits, the
  changes outside ROOT (count, first 100 paths; null when not known),
  whether the rename limit was hit and whether a side's list was cut at the cap; a plain 404 in browse mode.
  `GET api/diff/<path…>[?ws=ignore]` (CBOR, D-331) gives one file's
  line diff, base against head; the path may be the head or the base
  path (the base path for a removed file or a rename's source). It has
  the same path, old path, similarity, status (plus unchanged) and note
  as `api/diff-files`, whether whitespace was ignored, what each side
  is (absent, text, binary, too large, symlink, submodule, not local)
  and the diff: runs of equal, deleted and inserted lines with the
  CRLF and BOM notes, or too slow, or not text. The texts stay on
  `api/file` and `api/source`. A path on neither side is a 404 with
  the source route's JSON body; a bad `ws` is a plain 400; a plain 404
  in browse mode. `GET api/changes` (CBOR, D-386) gives the Changes
  view: while changed modules are not indexed, `pending` with how many
  are done of how many (the client asks again on `indexing` events);
  then the entries (class, flags, link with the rename score, each
  side's module refs, path, id, kind, lines, and the head as code with
  the changed tokens marked, for the main side and both sides of a
  signature change), the notices and the other changes. Same 405, mode
  404 and pairing 500s as `api/diff`; 500 "cannot compute changes" if
  there is no answer.
  `GET api/changes/decl?side=head|base&module=<ref>&decl=<id>[&line=<n>][&ws=ignore]`
  (CBOR, D-387) gives one entry's diff: for each side its path and the
  whole lines of its extent parts, with the count of lines left out
  between parts that don't touch (null for a side the entry doesn't
  have), and the runs, or too slow (2 s). Each code line has its marks:
  the column ranges of the tokens that differ from its paired line on
  the other side (the i-th removed line of a changed block with the
  i-th added one), computed with the diff, within the same 2 s (D-389).
  No highlight: the client has the tokens from `api/source`. The module and id name the entry on
  that side, as in `api/changes`; `line` picks among entries that
  share a key (the first line of that side's extent), else the first.
  Same 405, mode 404, pairing 500s, pending and 500 as `api/changes`;
  bad params a plain 400; no such entry a 404 `{generation, kind:
  "not-found", what: "entry"}`; a crash 500 "cannot diff declaration".
  `GET api/changes/affected` (JSON, D-393) gives the Affected section:
  `pending` as `api/changes`; then `partial`, `total` and the first 1000
  users, each with its side (head if found on both), module refs, path,
  id, kind, lines, the line of its first use, `guess`, and its uses (the
  name used, on that side: id and module; why: signature, removed,
  moved, renamed; and the `/changes` entry it belongs to: module and id,
  as the entry's hash). While partial, the client asks again on the
  `indexing` events of either side. Same 405, mode 404, pairing 500s
  and 500 as `api/changes`; a crash in the scan 500 "cannot find
  affected".
  Every module of
  `api/modules/<side>` has `change` and `settingsChanged` (null and
  false in browse mode). Every response
  carries its snapshot generation id, and the client caches by
  *(generation, resource)*. Preferences (`api/prefs`) are the exception:
  they don't belong to a snapshot, so they have no generation (D-197).
  So is `GET api/session` (JSON, D-332): the mode and, in diff mode,
  the revisions: the `--diff` text (empty ends as `HEAD`), each side's
  label and full commit hash (null for the working tree) and, for
  `...`, the number of merge bases. It is fixed for the process. The
  client waits for it before the first render. A
  module or source file that doesn't exist is a 404 with a small JSON
  body (D-166, D-265);
  other errors are plain text.
- **Actions** (ask, stop, reload, set preference, …) are `POST` requests
  with JSON bodies. `POST api/reload` (D-351) takes the body `{}` and
  answers `{"generation":n}` once the new generation is in and its
  workers are started; 500 "cannot list files" if a side can't be
  listed, 500 "cannot reload" if the build crashed (the old generation
  stays in both), 503 if the server is stopping or reload is no longer
  available. POSTs that come
  during a reload wait for the next one, so many POSTs cost one more
  reload at most. Browse mode and `--diff REV`; a plain 404 for a
  commit range (D-352).
- **Push** (D-52): **one SSE connection per browser**, held by a
  **SharedWorker** that passes events on to all tabs.
  - Why: browsers allow about 6 HTTP/1.1 connections per origin, and
    plain HTTP gives no HTTP/2. One stream per tab would hang the UI after
    a few tabs.
  - URL: `GET /<token>/api/events`. On open the server sends a `hello`
    event, then an `indexing` event per side with its current progress
    (once that side is listed; never for a side whose listing failed).
  - Events: indexing progress (`indexing`, the same JSON as
    `GET api/indexing/<side>`, with a `side` field; at most one per side
    per 100 ms, always the latest state, D-315), generation changes
    (`generation`, `{"generation":n}`, when the generation changes,
    right before that generation's `indexing` events, never on open,
    D-351), LLM stream updates, notices. The client keeps the latest `indexing` of
    each side; a page follows its own side, the header shows the sum
    of the sides at the newest generation (D-333). The worker passes
    `generation` on too, keeps the latest and replays it before the
    `indexing` ones, and drops `indexing` states of older generations
    (D-354).
  - Fallback: without SharedWorker, each tab opens its own stream, and a
    notice warns about the limit.
- **Liveness**: a browser is connected while its SSE stream is open. The
  server writes a keep-alive comment every 15 s, so a closed tab is noticed
  within about 30 s, and the idle timer of §2.1 starts when no stream is open.
  The stream route has no Warp timeout and is never gzipped.
- **Reconnect**: events carry ids. After a reconnect the worker refetches
  the state it shows (open LLM threads; index progress comes again right
  after `hello`), so a lost event costs nothing.
- **Contract** (D-50): the types are hand-written on both sides. The
  Haskell test suite writes a **golden fixture** for every endpoint (CBOR
  fixtures have a JSON dump next to them for readable diffs). The TypeScript
  tests feed the fixtures to the **runtime decoders**, which production
  also uses, so a bad payload fails loudly at the boundary.

#### 11.6.3 LLM engine

(D-62)
- **Provider interface**: one neutral conversation model (messages, tool
  calls, tool results, usage, stop reasons) and one streaming interface.
  The adapters are `anthropic` (the `claude` package), `openai-compatible`
  (the `openai` package plus our delta decoder) and `claude-cli`. The
  OpenAI-compatible adapter uses the Chat Completions API, since that is
  what local servers implement (Q-OPENAI-COMPAT).
- **Tool loop**: for the two API backends, our loop runs model turns,
  executes tool calls and enforces the budgets (§6.5). The `claude-cli`
  backend runs its own loop and reaches the same tools through the bridge.
- **Single choke point**: every tool, the manifest and the anchor read the
  project through one **LLM view** of a snapshot. That view applies the
  visible set and the deny-list (§6.2). Nothing else can produce bytes for
  the model, so a new tool cannot forget the rules.
- **claude-cli**: the CLI runs as a subprocess with stream-JSON input and
  output, with the flags of §6.8. Its MCP config starts
  `haskell-reviewer mcp-bridge`, a hidden subcommand of the same binary.
  The bridge speaks minimal MCP over stdio, and relays each call over a
  Unix socket in the private temp directory (mode 0700), authenticated with
  a per-session secret. The secret is passed in a mode-0600 file in that
  directory, never on a command line (other users can read argv). The
  directory path is kept short for the macOS socket path limit. All checks and budgets are enforced in the main
  process, never in the bridge.
- **Cancellation**: "stop" cancels the thread's `async`. That closes the
  HTTP stream, or sends an interrupt to the CLI.

### 11.7 Frontend

(D-48)
- **SolidJS** single-page app. No virtual DOM, so big token views update
  fast. Routing follows §4.1's URL
  shapes.
- **Rendering**: everything is built from the structured data: token
  streams, declaration models and the rich-text AST. `innerHTML` and its
  relatives are banned by a lint rule, and checked in CI. Highlighted
  lines are text and spans built from the token runs; when the highlight
  comes late, only the rows on screen are redrawn, and the selection,
  focus and layout stay put (D-279). Identifier links are real `<a>`
  elements inside the rows (D-283). One hover card per view, placed by
  our own code (D-285). Find matches are drawn with the CSS Custom
  Highlight API, so the rows don't change (D-288).
- **Virtualisation** (D-70): every source and diff view is virtualised,
  so only the visible lines are in the DOM. Rows carry ARIA row indexes,
  so assistive tech knows where it is in the file. Our own **find in file**
  (`f`, plus a toolbar button) searches the whole file on the client, and
  announces the match count in a live region. The browser's Ctrl-F is left
  alone, and the toolbar shows a permanent hint that it only sees the
  visible lines (§4.4, §4.5).
- **Styling**: plain CSS with custom properties. Themes and the WCAG
  contrast pairs (§5.4) are defined once, as design tokens. System font
  stacks only. No inline styles; one helper may set custom properties from
  code (row positions, D-275).
- **Preferences** (theme, diff layout, "exported only", shortcuts, "changed
  only", sidebar hidden) are read from
  and written to the server (D-68). The port changes on every run, so
  `localStorage` would forget them.
- **Bundle**: the CI checks that the bundle contains no `eval` or `new
  Function`, since the CSP blocks them. This is why the `cbor-x` no-eval
  build is used.

### 11.8 Build, install and distribution

(D-64, D-65)
- **Source only in v1.** There is no Hackage release and there are no
  prebuilt binaries. Installation:
  - `make install` builds and installs the main binary. It needs only GHC
    and `cabal`, since the frontend bundle is committed. It also copies
    the highlighting rules we ship (`highlight/*.toml`, §5.6) to the user
    config (`CONFDIR`, default `$XDG_CONFIG_HOME/haskell-reviewer`). A
    file already there that differs is kept as `<name>.toml.bak` (`.bak2`,
    … if taken: a backup is never overwritten); put your own rules in
    files with other names.
  - `make install-hie GHC=ghc-9.10` builds the companion with that GHC and
    installs it as `haskell-reviewer-hie-9.10`. `--version` and the header
    hint (§7.1) print the exact command for a missing companion.
  - `make web` rebuilds the frontend bundle. It needs Node, pinned through
    the lockfile and an engines field.
- The main binary builds with GHC 9.10, 9.12 and 9.14, so users can use the
  GHC they already have. It is linked with `-threaded`.
- Platforms: Linux. macOS is best-effort: it should work, but CI doesn't
  test it (D-17, D-427).

### 11.9 Quality

(D-71, D-72, D-374, D-427)
- **Unit and property tests** (`tasty`, `hedgehog`) on the pure core: CPP
  evaluator, line diff, similarity, classification, path containment,
  rich-text sanitising.
- **Golden tests on fixture repos.** Scripts build small git repos with
  fixed authors and dates. The tests check the index, the change list, the
  manifest and the API fixtures (§11.6.2). Cases include CPP, TH, renames,
  moves, instances and deriving, a monorepo ROOT, Hpack and Stack-only
  repos, CRLF and LFS files, and parse failures.
- **Security regression suite**: path escapes and symlinks; deny-list
  leaks through every LLM tool, the manifest and the anchor; token and
  `Host` checks; security headers; malicious Haddock and Markdown; `.hie`
  files tracked in git or behind a tracked symlink; a helper binary
  planted in ROOT; companion crash and timeout; git config that tries
  to run commands.
- **Browser end-to-end tests** (Playwright) with axe-core checks in both
  themes: keyboard flows, URL routing, the SharedWorker connection, find in
  file.
- **CI** (GitHub Actions): GHC 9.10/9.12/9.14 for the Haskell
  packages; one web job (type check, lint, Vitest, bundle
  reproducibility, no-eval check); one end-to-end job: every spec on
  Chromium, the engine-specific ones also on Firefox and WebKit (D-374). A job runs
  only when the change reaches its files (D-374). All on Linux (D-427).
- **Benchmarks** (`make bench`) run on three pinned reference projects: a
  small one, a typical one and a 2,000-module one, in browse mode and in
  diff mode against a pinned base commit (D-357). They measure the §10
  targets and memory. In diff mode they also report the Changes view,
  rename detection and Affected. Only `api/changes` and
  `api/changes/decl` have targets (D-399, D-410); the rest is report only
  (D-395). They are run by hand and before each release, not in CI,
  because shared runners are too noisy. CI only does a smoke run on the small project: it checks
  that the harness works, with no timing checks (D-76). Results feed the
  D-36 decisions.
- **Diagnostics**: `--verbose` and `--debug` raise the stderr log level.
  `--trace-file PATH` writes timing spans (indexing phases, request
  latency) as JSON lines. Project code is never logged at the default level.
  There is no telemetry of any kind.

---

## 12. Rejected features (deliberately out of scope)

- Review comments, approvals, or posting to GitHub/GitLab.
- Browsing dependency sources in-app.
- Editing, refactoring, formatting or running code.
- Hoogle-style search by type (D-14).
- Per-project configuration (D-15).
- Windows (v1) (D-17).
- "Reviewed" markers (D-04).
- Building the project (D-07).
- File watching / live re-indexing (D-08).
- Persisting LLM conversations (D-12).
- Transitive impact analysis (D-09: one level only).
- Semantic syntax colouring and client-side highlighting libraries (D-31).
- Several parsers in one binary; building `.hie` files (D-35, D-07).
- Reading or handling Claude subscription credentials (D-33).
- Replaceable system prompt; heuristic prompt-injection scanning (D-37, D-39).
- Hpack (`package.yaml`) support (D-41).
- Remote images or raw HTML in rendered content (D-46).
- Stack support; reading `stack.yaml` (D-66).
- Hackage releases and prebuilt binaries in v1; install is from source
  (D-65).
- Detection of copied files in the diff (D-74).
- Bundled fonts and CSS frameworks (D-48).
