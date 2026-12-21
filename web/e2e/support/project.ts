// The fixture projects: small git repos in a temp dir, built fresh by
// each worker. Fixed author and dates, no user git config.
import { execFileSync } from "node:child_process";
import { mkdir, mkdtemp, rm, symlink, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";

// Exactly 5 lines.
export const mainHs = [
  "module Main where",
  "",
  "main :: IO ()",
  "main =",
  '  putStrLn "hello"',
  "",
].join("\n");

// Markdown: a link to a file line, one to a heading, a Haskell block.
export const readme = [
  "# Fixture",
  "",
  "A test project. See [Main](src/Main.hs#L1) and [usage](#usage).",
  "",
  "## Usage",
  "",
  "```haskell",
  "main = pure ()",
  "```",
  "",
].join("\n");
export const deepHs = "module Data.Deep.Nested.Mod where\n\nx :: Int\nx = 1\n";

// Markup that must show up as text, never run.
export const evilHs =
  '<script>window.__pwned=1</script>\n<img src=x onerror="window.__pwned=2">\n';
// A name with markup. Not "<b>bold</b>.txt": "/" can't be in a name.
export const markupName = "<b>bold.txt";

// Odd names, each with one known line.
export const oddFiles: Record<string, string> = {
  "odd/with space.txt": "a space\n",
  "odd/hash#and%percent.txt": "hash and percent\n",
  "odd/q?.txt": "question mark\n",
  "odd/ünï.txt": "not ascii\n",
};

export const bigSize = 1024 * 1024 + 1;

// Line n of bigText: lengths vary, a tab, and an astral character
// (two UTF-16 units) on every 7th line.
export function bigLine(n: number): string {
  const astral = n % 7 === 0 ? " \u{1d465}y" : "";
  return `${n}\tl${"ab".repeat(n % 9)}${astral}`;
}
// 20,000 lines for the virtual view.
export const bigText =
  Array.from({ length: 20000 }, (_, i) => bigLine(i + 1)).join("\n") + "\n";
// CRLF, a lone CR and a long line (sideways scroll).
export const crlfText =
  "one\r\ntwo\rhalf\r\n" + "x".repeat(400) + "\r\nend\r\n";

// A text's lines as the source view shows them: split on "\n", no
// empty line after a final "\n".
export function lines(text: string): string[] {
  return text.replace(/\n$/, "").split("\n");
}

// What the file view says, exactly.
export const notices = {
  binary: "This file is not UTF-8 text, so it isn't shown (4 bytes).",
  tooLarge:
    "This file is too large to show (1,048,577 bytes; the limit is 1 MiB).",
  nested: "Nested git repository. Its files aren't shown.",
};

// The top-level folders, in tree order.
export const topFolders = ["data", "odd", "src", "vendor", "xss"];

const gitEnv: NodeJS.ProcessEnv = {
  ...process.env,
  GIT_CONFIG_GLOBAL: "/dev/null",
  GIT_CONFIG_NOSYSTEM: "1",
  GIT_AUTHOR_NAME: "Fixture",
  GIT_AUTHOR_EMAIL: "fixture@example.com",
  GIT_AUTHOR_DATE: "2000-01-01T00:00:00Z",
  GIT_COMMITTER_NAME: "Fixture",
  GIT_COMMITTER_EMAIL: "fixture@example.com",
  GIT_COMMITTER_DATE: "2000-01-01T00:00:00Z",
};

function git(cwd: string, ...args: string[]): void {
  execFileSync("git", ["-c", "init.defaultBranch=main", ...args], {
    cwd,
    env: gitEnv,
    stdio: ["ignore", "ignore", "pipe"],
  });
}

async function put(root: string, path: string, data: string | Buffer) {
  const full = join(root, path);
  await mkdir(dirname(full), { recursive: true });
  await writeFile(full, data);
}

export interface Project {
  root: string;
  remove: () => Promise<void>;
}

export async function makeProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-"));
  git(root, "init", "-q");
  await put(root, "README.md", readme);
  await put(root, "src/Main.hs", mainHs);
  await put(root, "src/Data/Deep/Nested/Mod.hs", deepHs);
  await put(root, "xss/Evil.hs", evilHs);
  await put(root, `xss/${markupName}`, "markup in the name\n");
  for (const [path, text] of Object.entries(oddFiles)) {
    await put(root, path, text);
  }
  await put(root, "data/blob.bin", Buffer.from([0x00, 0x01, 0x02, 0xff]));
  await put(root, "data/big.txt", "a".repeat(bigSize));
  await put(root, "data/lines-20k.txt", bigText);
  await put(root, "data/crlf.txt", crlfText);
  await symlink("src/Main.hs", join(root, "link-to-main"));
  await symlink("nowhere", join(root, "dangling"));
  await put(root, ".gitignore", "*.log\n");
  await put(root, "secret.log", "secret\n");
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "fixture");
  await put(root, "untracked.txt", "not in git yet\n");
  await mkdir(join(root, "vendor/nested"), { recursive: true });
  git(join(root, "vendor/nested"), "init", "-q");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// A cabal project: one package with every kind of module, a broken
// package, an Hpack-only dir and a loose file.
export const cabalFiles: Record<string, string> = {
  "cabal.project": "packages: pkg/ bad/ hp/ nope/\n",
  "pkg/pkg.cabal": [
    "cabal-version: 2.0",
    "name: pkg",
    "version: 0.1.0",
    "build-type: Simple",
    "",
    "library",
    "  hs-source-dirs: src",
    "  exposed-modules: Foo Lexer",
    "  signatures: Sig",
    "  other-modules: Paths_pkg",
    "  autogen-modules: Paths_pkg",
    "  build-depends: base",
    "",
    "executable app",
    "  main-is: Main.hs",
    "  hs-source-dirs: app",
    "  build-depends: base",
    "",
    "test-suite spec",
    "  type: exitcode-stdio-1.0",
    "  main-is: Spec.hs",
    "  hs-source-dirs: test",
    "  ghc-options: -F -pgmF hspec-discover",
    "  build-depends: base",
    "",
    "benchmark slow",
    "  type: exitcode-stdio-1.0",
    "  main-is: Bench.hs",
    "  hs-source-dirs: bench",
    "  buildable: False",
    "  build-depends: base",
    "",
  ].join("\n"),
  "pkg/src/Foo.hs": "module Foo where\n",
  "pkg/src/Lexer.x": "{\nmodule Lexer where\n}\n",
  "pkg/src/Sig.hsig": "signature Sig where\n",
  "pkg/app/Main.hs": "main = pure ()\n",
  "pkg/test/Spec.hs": "{-# OPTIONS_GHC -F -pgmF hspec-discover #-}\n",
  "pkg/bench/Bench.hs": "main = pure ()\n",
  // Unparsable.
  "bad/bad.cabal": "name: bad\nlibrary\n  exposed-modules: {\n",
  "hp/package.yaml": "name: hp\n",
  "scripts/Tool.hs": "module Tool where\n",
};

export async function makeCabalProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-"));
  git(root, "init", "-q");
  for (const [path, text] of Object.entries(cabalFiles)) {
    await put(root, path, text);
  }
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "fixture");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// A project for the docs view: an implicit package with one module of
// many kinds, one that links to it, and one that doesn't parse.
export const shapesHs = [
  "{-# LANGUAGE PatternSynonyms #-}",
  "{-# LANGUAGE TypeFamilies #-}",
  "-- | Shapes for the docs view tests. See <https://example.com/shapes the site>.",
  "--",
  "-- Markup is text: \\<b\\>bold\\</b\\>.",
  "--",
  "-- > <script>window.__pwned=1</script>",
  "module Shapes",
  "  ( -- * Types",
  "    Shape (..),",
  "    Box (..),",
  "    Container (..),",
  "    -- * Functions",
  "    area,",
  "    perimeter,",
  "    (<+>),",
  "    pattern Unit,",
  "    Family,",
  "    longSig,",
  "    old,",
  "  )",
  "where",
  "",
  "import Data.Kind (Type)",
  "",
  "-- | A shape, see 'area'.",
  "data Shape = Circle Double | Rect {width :: !Double {- ^ The width. -}, height :: Double}",
  "  deriving (Eq, Show)",
  "",
  "newtype Box a = Box a deriving newtype (Eq)",
  "",
  "-- | Things with elements.",
  "class Container f where",
  "  type Elem f :: Type",
  "  empty :: f",
  "  insert :: Elem f -> f -> f",
  "  -- | A long method, to test wrapping.",
  "  wide :: Elem f -> aaaaaaaaaaaaaaaaaaaa -> bbbbbbbbbbbbbbbbbbbb -> cccccccccccccccccccc -> dddddddddddddddddddd -> f",
  "  {-# MINIMAL empty, insert #-}",
  "",
  "instance Container [a] where",
  "  type Elem [a] = a",
  "  empty = []",
  "  insert = (:)",
  "",
  "instance Num Bool where",
  "  fromInteger = (/= 0)",
  "",
  "-- | Both share one signature.",
  "area, perimeter :: Shape -> Double",
  "area _ = 0",
  "perimeter _ = 0",
  "",
  "infixl 6 <+>",
  "",
  "(<+>) :: Shape -> Shape -> Shape",
  "a <+> _ = a",
  "",
  "pattern Unit :: Shape",
  "pattern Unit = Circle 1",
  "",
  "type family Family a",
  "",
  "type instance Family Shape = Double",
  "",
  "-- | A very long signature, to test wrapping.",
  "longSig :: (Eq aaaaaaaaaaaaaaaaaaaa, Show bbbbbbbbbbbbbbbbbbbb) => aaaaaaaaaaaaaaaaaaaa -> bbbbbbbbbbbbbbbbbbbb -> (aaaaaaaaaaaaaaaaaaaa -> bbbbbbbbbbbbbbbbbbbb) -> Either aaaaaaaaaaaaaaaaaaaa bbbbbbbbbbbbbbbbbbbb -> Maybe [(aaaaaaaaaaaaaaaaaaaa, bbbbbbbbbbbbbbbbbbbb)]",
  "longSig = undefined",
  "",
  "old :: Int",
  "old = 1",
  '{-# DEPRECATED old "Use area" #-}',
  "",
  '{-# RULES "area/id" forall s. area s = area s #-}',
  "",
  "{-# COMPLETE Unit #-}",
  "",
  '-- Not exported: for the "exported only" and marker tests (D-203, D-204).',
  "helper :: Int",
  "helper = 1",
  "",
].join("\n");

// The line of a declaration in shapesHs.
export function shapesLine(start: string): number {
  return shapesHs.split("\n").findIndex((l) => l.startsWith(start)) + 1;
}

export const otherHs = [
  '-- | See "Shapes#v:area" and "Shapes#t:Shape".',
  "module Other where",
  "",
  "x :: Int",
  "x = 1",
  "",
].join("\n");

export const brokenHs = "module Broken where\n\nx = = 1\n";

export async function makeDocsProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-"));
  git(root, "init", "-q");
  await put(root, "Shapes.hs", shapesHs);
  await put(root, "Other.hs", otherHs);
  await put(root, "Broken.hs", brokenHs);
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "fixture");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// A project for the search popup (UI/T01): a module with a very long
// name (cut at 320px in any font) exporting `resolve`, with a private
// `resolveLocal`; and a record with a field `resolve`.
export const longModule =
  "Alpha.Beta.Gamma.Delta.Epsilon.Zeta.Eta.Theta.Iota.Kappa.Lambda";

export async function makeSearchProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-"));
  git(root, "init", "-q");
  await put(
    root,
    longModule.replaceAll(".", "/") + ".hs",
    [
      `module ${longModule} (resolve) where`,
      "",
      "resolve :: Int -> Int",
      "resolve = resolveLocal",
      "",
      "resolveLocal :: Int -> Int",
      "resolveLocal x = x",
      "",
    ].join("\n"),
  );
  await put(
    root,
    "RefsInput.hs",
    [
      "module RefsInput (RefsInput (..)) where",
      "",
      "data RefsInput = RefsInput { resolve :: Int }",
      "",
    ].join("\n"),
  );
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "fixture");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// A project for highlighting (T07b): every class, CPP, a tab, an
// astral character, a block comment over lines, and a literate file.
export const hlHs = [
  "{-# LANGUAGE CPP #-}",
  "-- | Every class.",
  "module Hl (sorted, Box (..), (<+>), astral) where",
  "",
  "import Data.List (sort)",
  "",
  "#if 0",
  "hidden = 1",
  "#endif",
  "",
  "data Box = Box Int",
  "",
  "sorted :: [Int] -> [Int]",
  "sorted xs = sort xs",
  "",
  "(<+>) :: Int -> Int -> Int",
  "a <+> b = a + b {- a block",
  "  comment -}",
  "",
  "astral :: String",
  'astral = "\u{1d465}" ++\t"y"',
  "",
  "class C a b",
  "instance C Maybe (Maybe a)",
  "",
].join("\n");

// The line of the first line starting so in hlHs.
export function hlLine(start: string): number {
  return hlHs.split("\n").findIndex((l) => l.startsWith(start)) + 1;
}

export const litLhs = [
  "Some prose.",
  "",
  "> module Lit where",
  "> x :: Int",
  "> x = 1",
  "",
].join("\n");

export async function makeHlProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-"));
  git(root, "init", "-q");
  await put(root, "Hl.hs", hlHs);
  await put(root, "Lit.lhs", litLhs);
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "fixture");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// A project for the outline popup (D-420): Outline.hs has 90
// top-level functions, three lines each from line 3 (signature,
// equation, blank). Names cycle through a word list, then the number:
// alpha1, bravo2, ... Also a text file and a Markdown file (no
// outline).
const outlineWords = [
  "alpha",
  "bravo",
  "charlie",
  "delta",
  "echo",
  "foxtrot",
  "golf",
  "hotel",
  "india",
  "juliet",
  "kilo",
  "lima",
  "mike",
  "november",
  "oscar",
  "papa",
  "quebec",
  "romeo",
  "sierra",
  "tango",
  "uniform",
  "victor",
  "whiskey",
  "xray",
  "yankee",
  "zulu",
];

// The name of entry i (1-based) and its line.
export const outlineName = (i: number): string =>
  `${outlineWords[(i - 1) % outlineWords.length]!}${i}`;
export const outlineLine = (i: number): number => 3 + 3 * (i - 1);

export const outlineHs = [
  "module Outline where",
  "",
  ...Array.from({ length: 90 }, (_, k) => {
    const n = outlineName(k + 1);
    return [`${n} :: Int`, `${n} = ${k + 1}`, ""];
  }).flat(),
].join("\n");

export async function makeOutlineProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-"));
  git(root, "init", "-q");
  await put(root, "Outline.hs", outlineHs);
  await put(root, "notes.txt", "Just text.\n");
  await put(root, "README.md", "# Notes\n\nNo code here.\n");
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "fixture");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// A project for source links (T08b): a cross-module use, a definition
// with a signature and two equations, a local binder, an exact and a
// heuristic external, a field of two types (a guess), and 200 lines of
// uses (a long file: links off screen).
export const linksTypesHs = [
  "module Links.Types (Shape (..), area) where",
  "",
  "data Shape = Circle Double | Square Double",
  "",
  "area :: Shape -> Double",
  "area (Circle r) = 3 * r * r",
  "area (Square s) = s * s",
  "",
].join("\n");

export const linksMainHs = [
  "{-# LANGUAGE DuplicateRecordFields #-}",
  "module Links.Main where",
  "",
  "import Data.Char",
  "import Data.List (sort)",
  "import Links.Types",
  "",
  "data P = P {f :: Int} deriving Show",
  "data Q = Q {f :: Int}",
  "",
  "g r = f r",
  "",
  "total :: [Shape] -> Double",
  "total xs = go xs",
  "  where",
  "    go ys = sum (map area ys)",
  "",
  "up :: String -> String",
  "up = map toUpper",
  "",
  "sorted :: [Int] -> [Int]",
  "sorted = sort",
  "",
  ...Array.from(
    { length: 200 },
    (_, i) => `v${i + 1} = area (Circle ${i + 1})`,
  ),
  "",
].join("\n");

// The line of the first line starting so in text.
export function lineOf(text: string, start: string): number {
  return text.split("\n").findIndex((l) => l.startsWith(start)) + 1;
}

export async function makeLinksProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-"));
  git(root, "init", "-q");
  await put(root, "Links/Types.hs", linksTypesHs);
  await put(root, "Links/Main.hs", linksMainHs);
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "fixture");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// A long path and a long line with no spaces (reflow of the text
// search page, D-310).
export async function makeLongPathProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-"));
  git(root, "init", "-q");
  const dir = Array.from(
    { length: 6 },
    (_, i) => `averyveryverylongdirectoryname${i}`,
  );
  await put(
    root,
    `${dir.join("/")}/AVeryVeryLongFileNameForReflow.txt`,
    `${"x".repeat(200)}\n`,
  );
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "fixture");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// A repo from fixtures/repos/<name>.sh, shared with the Haskell tests.
async function repoProject(name: string): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), `hr-e2e-${name}-`));
  const script = join(
    import.meta.dirname,
    `../../../fixtures/repos/${name}.sh`,
  );
  execFileSync("/bin/sh", [script, root], {
    stdio: ["ignore", "ignore", "pipe"],
  });
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// sides.sh: two commits. Base (HEAD~1): A (imports B, doc "One.") and
// B. Head: A changed (imports C, doc "Two.", a = c + 1), B gone, C
// added.
export function makeSidesProject(): Promise<Project> {
  return repoProject("sides");
}

// edits.sh: one commit, then edits in the working tree; data.bin has
// filter=lfs and is edited (filtered).
export function makeEditsProject(): Promise<Project> {
  return repoProject("edits");
}

// renames.sh: every rename rule under pkg/ (use pkg as ROOT), and
// changes in other/, outside ROOT.
export function makeRenamesProject(): Promise<Project> {
  return repoProject("renames");
}

// diffview.sh: the diff view (D-341). src/Calc.hs changes on lines 3,
// 5, 7 and 91 with a 77-line gap between; big.txt has 20,000 lines,
// all changed; and one file of each kind for the notes.
export function makeDiffViewProject(): Promise<Project> {
  return repoProject("diffview");
}

// marks.sh: the source view's change marks (D-348). src/Marks.hs has a
// delete at each end, an insert and a mixed block; ren/Old.hs is
// renamed to ren/New.hs with an edit; added, removed, unchanged and
// EOL-only files.
export function makeMarksProject(): Promise<Project> {
  return repoProject("marks");
}

// semantic.sh: the Changes view (D-386), a module per class, flag and
// edge. Diff HEAD~1..HEAD.
export function makeSemanticProject(): Promise<Project> {
  return repoProject("semantic");
}

// heads.sh: heads in lines (D-418). Heads has Big (20 fields, one
// changed, no docs), Doc (the same, docs changed), Shape, E (GADT),
// class Logger, and Wide (added, 30 fields). Diff HEAD~1..HEAD.
export function makeHeadsProject(): Promise<Project> {
  return repoProject("heads");
}

// qualified.sh: instance keys keep the module (D-407). A has
// instance C1.C T and instance C2.C T; C2's body changes.
export function makeQualifiedProject(): Promise<Project> {
  return repoProject("qualified");
}

// For reload (D-354): R has three declarations, Other one. Two
// commits (Other changes in the second), so `--diff HEAD~1..HEAD` is a
// commit range. Tests edit the files: one project per test.
// above: lines before the first declaration. doc: target's doc.
// removed: false drops the last declaration.
export const reloadRHs = ({
  above = "",
  doc = "Target doc.",
  removed = true,
}: { above?: string; doc?: string; removed?: boolean } = {}) =>
  [
    "module R where",
    "",
    above + "-- | First doc.",
    "first :: Int",
    "first = 1",
    "",
    `-- | ${doc}`,
    "target :: Int",
    "target = 2",
    "",
    ...(removed
      ? ["-- | Removed soon.", "removed :: Int", "removed = 3", ""]
      : []),
  ].join("\n");

// Commit everything in a test's own project (the reload tests).
export function commitAll(root: string, message: string): void {
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", message);
}

export async function makeReloadProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-reload-"));
  git(root, "init", "-q");
  await put(root, "R.hs", reloadRHs());
  await put(root, "Other.hs", "module Other where\n\nx :: Int\nx = 1\n");
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "one");
  await put(root, "Other.hs", "module Other where\n\nx :: Int\nx = 2\n");
  git(root, "commit", "-q", "-a", "-m", "two");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// For the header test (D-363): a cabal package with A (changed), B,
// README.md (changed) and data.bin (binary, changed). Two commits,
// then A.hs edited in the working tree. So `--diff HEAD~1..HEAD` is a
// commit range and `--diff HEAD` has the working tree as head. A
// branch with a long name points at HEAD (a long --diff text).
export const headerLongBranch =
  "feature/a-rather-long-branch-name-for-the-header";

const headerAHs = (n: number) =>
  `module A where\n\nimport B\n\n-- | The answer.\na :: Int\na = b + ${n}\n`;

export async function makeHeaderProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-header-"));
  git(root, "init", "-q");
  await put(
    root,
    "hdr.cabal",
    [
      "cabal-version: 2.0",
      "name: hdr",
      "version: 0",
      "build-type: Simple",
      "library",
      "  exposed-modules: A B",
      "  build-depends: base",
      "  default-language: Haskell2010",
      "",
    ].join("\n"),
  );
  await put(root, "A.hs", headerAHs(1));
  await put(root, "B.hs", "module B where\n\nb :: Int\nb = 1\n");
  await put(root, "README.md", "# Header\n\nOne.\n");
  await put(root, "data.bin", Buffer.from([0x00, 0x01, 0x02]));
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "one");
  await put(root, "A.hs", headerAHs(2));
  await put(root, "README.md", "# Header\n\nTwo.\n");
  await put(root, "data.bin", Buffer.from([0x00, 0x01, 0x03]));
  git(root, "commit", "-q", "-a", "-m", "two");
  git(root, "branch", headerLongBranch);
  await put(root, "A.hs", headerAHs(3));
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// For the file steps by the heading (D-367): two commits, each kind of
// page. Changed: A.hs, B.hs (modules), C.hs (a syntax error: a text
// only docs page), big.txt (too large), data.bin (binary), empty.txt
// (added, empty), link (added symlink to B.hs). README.md is the same.
export async function makeStepsProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-steps-"));
  git(root, "init", "-q");
  await put(
    root,
    "steps.cabal",
    [
      "cabal-version: 2.0",
      "name: steps",
      "version: 0",
      "build-type: Simple",
      "library",
      "  exposed-modules: A B C",
      "  build-depends: base",
      "  default-language: Haskell2010",
      "",
    ].join("\n"),
  );
  await put(root, "A.hs", "module A where\n\na :: Int\na = 1\n");
  await put(root, "C.hs", "module C where\n\nc :: Int\nc = 1\n");
  await put(root, "big.txt", "small\n");
  await put(root, "B.hs", "module B where\n\nb :: Int\nb = 1\n");
  await put(root, "README.md", "# Steps\n");
  await put(root, "data.bin", Buffer.from([0x00, 0x01, 0x02]));
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "one");
  await put(root, "A.hs", "module A where\n\na :: Int\na = 2\n");
  await put(root, "B.hs", "module B where\n\nb :: Int\nb = 2\n");
  await put(root, "data.bin", Buffer.from([0x00, 0x01, 0x03]));
  await put(root, "C.hs", "module C where\n\nc = = 1\n");
  await put(root, "big.txt", "a".repeat(bigSize));
  await put(root, "empty.txt", "");
  await symlink("B.hs", join(root, "link"));
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "two");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}

// Dotted module names for the module tree by name (D-416), two
// commits. Changed: Top.Core, Top.Core.Lex, Top.Core', the long one
// under Top.Core.Parser; Top.Gone is removed (a ghost on head).
export const dotsLong =
  "Top.Core.Parser.AVeryLongModuleNameThatCannotFitInTheSidebarAtAll";
export const dotsChain =
  "Top.Util.Deep.Chain.Of.Folders.With.One.Child.EachAndALongLeafName";

export async function makeDotsProject(): Promise<Project> {
  const root = await mkdtemp(join(tmpdir(), "hr-e2e-dots-"));
  git(root, "init", "-q");
  const cabal = (mods: string[]) =>
    [
      "cabal-version: 2.0",
      "name: dots",
      "version: 0",
      "build-type: Simple",
      "library",
      "  hs-source-dirs: src",
      `  exposed-modules: ${mods.join(" ")}`,
      "  build-depends: base",
      "  default-language: Haskell2010",
      "",
    ].join("\n");
  const hs = (name: string, v: number) =>
    `module ${name} where\n\nv :: Int\nv = ${v}\n`;
  const file = (name: string) => `src/${name.replaceAll(".", "/")}.hs`;
  const kept = [
    "Top.App",
    "Top.Core",
    "Top.Core.Lex",
    "Top.Core'",
    dotsLong,
    "Top.Legacy.PathMap",
    dotsChain,
  ];
  await put(root, "dots.cabal", cabal([...kept, "Top.Gone"]));
  for (const m of [...kept, "Top.Gone"]) await put(root, file(m), hs(m, 1));
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "one");
  await put(root, "dots.cabal", cabal(kept));
  git(root, "rm", "-q", file("Top.Gone"));
  for (const m of ["Top.Core", "Top.Core.Lex", "Top.Core'", dotsLong]) {
    await put(root, file(m), hs(m, 2));
  }
  git(root, "add", "-A");
  git(root, "commit", "-q", "-m", "two");
  return {
    root,
    remove: () => rm(root, { recursive: true, force: true }),
  };
}
