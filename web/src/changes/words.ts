// Words of the Changes view (SPEC §4.6, D-388).
import type { Area, ChangeEntry, EntryChange, UnitKind } from "../api/changes";
import { isOperator } from "../docs/signature";

export const changesTexts = {
  title: "Changes",
  loading: "Loading changes…",
  failed: "Couldn't load the changes. See the terminal for details.",
  empty: "No declarations changed.",
  bothSides: "This page shows both sides.",
  notHere: "Not on this page.",
  noMore: "No more changes.",
  notFound: "Entry not found.",
  docsAlso: "docs also changed",
  inferred: "inferred",
  before: "Before: ",
  after: "After: ",
  // Entry actions (D-389).
  showDiff: "Show diff",
  hideDiff: "Hide diff",
  source: "Source",
  split: "Show as removed + added",
  pairAgain: "Pair again",
  shownSplit: "Shown as removed + added.",
  pairedAgain: "Paired again.",
  noEntry: "No entry here.",
  // 1, 2, 4 with no entry yet, and not come from a file (D-428).
  pickEntry: "Go to an entry first (j / k).",
  // s on an entry with no diff (D-418).
  noDiff: "No diff for this entry: the head shows the whole change.",
  // s on a line of Other changes (D-429).
  noLineDiff: "No diff to show on this line.",
  // The words before an elision's count, for screen readers.
  show: "Show ",
  // 3 from another view (Q6).
  noChangeHere: "No changed declaration here.",
  docs: "Docs",
  diff: "Diff",
  // An entry's diff.
  loadingDiff: "Loading diff…",
  diffFailed: "Couldn't load the diff.",
  diffGone: "Entry not found. Reload to see the latest changes.",
  diffSlow: "Diff too slow.",
  fileDiff: "See the file diff",
  removed: "removed",
  added: "added",
  baseLine: "Base line",
  headLine: "Head line",
  change: "Change",
  code: "Code",
  // Other changes.
  others: "Other changes",
  tooSlow: "Diff too slow: see the file diff",
};

// 1, 2, 4: the page 3 came from has no such view (D-428).
export function noneThere(to: string): string {
  return `No ${to} where you came from.`;
}

// 1, 2, 4 on a line of Other changes with no such view (D-429).
export function noneOnLine(to: string): string {
  return `No ${to} for this line.`;
}

// "Loading changes… 12 of 40 modules" (SPEC §10.2).
export function pendingText(ready: number, total: number): string {
  return `${changesTexts.loading} ${ready} of ${total} modules`;
}

function plural(n: number, one: string, many: string): string {
  return `${n} ${n === 1 ? one : many}`;
}

// An elided run of a head (D-418): "5 lines".
export function linesText(n: number): string {
  return plural(n, "line", "lines");
}

// Its tip.
export function linesTip(n: number): string {
  return `Show the ${linesText(n)} left out`;
}

// A long head cut short: "Show all 31 lines".
export function showAllText(n: number): string {
  return `Show all ${linesText(n)}`;
}

// "30 entries in 19 modules."
export function summaryText(entries: number, modules: number): string {
  return `${plural(entries, "entry", "entries")} in ${plural(modules, "module", "modules")}.`;
}

// A half's pill: the declaration it was paired with.
export function pairedWith(name: string): string {
  return `was paired with ${name}`;
}

// "Diff of method area", the code box's name.
export function diffOf(title: string): string {
  return `Diff of ${title}`;
}

// Over 400 lines: no diff here.
export function longText(lines: number): string {
  return `Too long to show here (${lines} lines).`;
}

// Over 400 rows in the table: no diff here.
export function longRowsText(rows: number): string {
  return `Too long to show here (${rows} lines in the diff).`;
}

// A file renamed: what a screen reader hears by its sign.
export function renamedFromText(path: string): string {
  return `renamed from ${path}`;
}

// A marker for lines left out between parts.
export function elidedText(base: number, head: number): string {
  const n = (k: number) => plural(k, "line", "lines");
  return base === head
    ? `⋯ ${n(base)}`
    : `⋯ ${n(base)} on base, ${n(head)} on head`;
}

export const areaWords: Record<Area, string> = {
  "file-pragmas": "file pragmas",
  header: "module header",
  "export-list": "export list",
  imports: "imports",
  splice: "splice",
  other: "other text",
  "no-token": "text outside declarations",
};

// "imports, line 7"; on base: "imports, base line 7".
export function areaText(
  area: Area,
  side: "base" | "head",
  line: number,
): string {
  return `${areaWords[area]}, ${side === "base" ? "base line" : "line"} ${line}`;
}

// "Not parsed on head: see the file diff".
export function notParsedText(on: "base" | "head" | "both"): string {
  const where = on === "both" ? "base and head" : on;
  return `Not parsed on ${where}: see the file diff`;
}

// "flags:lib: settings changed, 1 module, no declaration changed".
export function settingsText(
  pkg: string | null,
  component: string | null,
  count: number,
): string {
  const what = `Settings changed: ${plural(count, "module", "modules")}, no declaration changed`;
  return pkg === null
    ? what
    : `${pkg}${component === null ? "" : `:${component}`}: ${what}`;
}

export const groupTitles: Record<EntryChange, string> = {
  signature: "Signature changes",
  added: "Added",
  removed: "Removed",
  body: "Body changes",
  docs: "Docs changes",
  "moved-or-renamed": "Moved or renamed only",
  formatting: "Formatting only",
};

// Before the name in an entry's title. Values have none.
export const kindWords: Record<UnitKind, string | undefined> = {
  type: "type",
  class: "class",
  method: "method",
  faminst: "type instance",
  datainst: "data instance",
  instance: "instance",
  patsyn: "pattern",
  value: undefined,
};

const kindPlurals: Record<UnitKind, string> = {
  type: "types",
  class: "classes",
  method: "methods",
  faminst: "type instances",
  datainst: "data instances",
  instance: "instances",
  patsyn: "pattern synonyms",
  value: "values",
};

export function inferredTip(score: number): string {
  return `Paired by similarity: ${score}%`;
}

export function movedFrom(module: string): string {
  return `moved from ${module}`;
}

export function renamedFrom(name: string): string {
  return `renamed from ${name}`;
}

export function follows(renames: readonly [string, string][]): string {
  return `follows ${renames.map(([a, b]) => `${a} → ${b}`).join(", ")}`;
}

// A signature change with no marks (D-385, D-388): say what else it
// can be.
export function noMarksNote(kind: UnitKind): string {
  return kind === "instance"
    ? "The instance form or deriving strategy changed, or a WARNING/DEPRECATED pragma."
    : "A WARNING or DEPRECATED pragma changed.";
}

export function sharedKeysText(
  name: string,
  base: number,
  head: number,
): string {
  return `${name}: ${base} on base and ${head} on head share a key; paired in order.`;
}

export function renamesSkippedText(
  kind: UnitKind,
  base: number,
  head: number,
): string {
  return `Too many removed and added ${kindPlurals[kind]} to look for renames (${base} removed, ${head} added).`;
}

export function moduleMovedText(from: string, to: string, n: number): string {
  return `Module ${from} is now ${to}, ${plural(n, "declaration", "declarations")}, unchanged.`;
}

// Docs badges (D-391): the class word, then flags.
export const badgeTexts = {
  added: "added",
  removed: "removed",
  signature: "signature changed",
  body: "body changed",
  docs: "docs changed",
  formatting: "formatting only",
  moved: "moved",
  renamed: "renamed",
  tip: "Open in Changes",
  // After the badge's words, for screen readers.
  where: " (open in Changes)",
  removedTitle: "Removed in this change",
  none: "No changed declarations in this module.",
  failed: "Couldn't load the changes.",
};

// "signature changed, moved". Moved or renamed only: the flags alone.
export function badgeLabel(e: ChangeEntry): string {
  const out: string[] = [];
  if (e.change !== "moved-or-renamed") out.push(badgeTexts[e.change]);
  if (e.moved) out.push(badgeTexts.moved);
  if (e.renamed) out.push(badgeTexts.renamed);
  return out.join(", ");
}

// A removed one that went to another module.
export function movedTo(module: string): string {
  return `moved to ${module}`;
}

export function renamedTo(name: string): string {
  return `renamed to ${name}`;
}

// n / p at the end, some badged ones hidden.
export function noMoreHidden(n: number): string {
  return `No more changes (${n} hidden by Exported only).`;
}

// "Instances (5, 2 changed)".
export function instancesText(n: number, changed: number): string {
  return changed === 0
    ? `Instances (${n})`
    : `Instances (${n}, ${changed} changed)`;
}

// A module moved whole (D-391).
export function movedFromText(module: string): string {
  return `Moved from ${module}, unchanged.`;
}

export function movedToText(module: string): string {
  return `Moved to ${module}, unchanged.`;
}

// The Copy button's name: "Copy Sig.sigF".
export function copyOf(text: string): string {
  return `Copy ${text}`;
}

// Affected (not modified): the users of changed declarations (D-393).
export const affectedTexts = {
  title: "Affected (not modified)",
  heuristic: "heuristic",
  heuristicTip: "Found by name, without a build: may miss or add some users.",
  loading: "Finding users…",
  failed: "Couldn't find the users.",
  none: "No unchanged declaration uses a changed one.",
  partial: "partial",
  stillIndexing: "Still indexing: more may show up.",
  guess: "guess",
  uses: "uses",
  signature: "signature changed",
  removed: "removed",
};

// "12 declarations use a changed one."; over the cap, "Showing 1,000
// of 1,067.".
export function affectedCountText(shown: number, total: number): string {
  if (shown < total) {
    const n = (k: number) => k.toLocaleString("en-US");
    return `Showing ${n(shown)} of ${n(total)}.`;
  }
  return total === 1
    ? "1 declaration uses a changed one."
    : `${total.toLocaleString("en-US")} declarations use a changed one.`;
}

// The kinds that bundle: instances, type family instances, data family
// instances (a newtype instance too, D-406).
export type InstKind = "instance" | "faminst" | "datainst";

// An instance bundle's title (D-405): "instances of Foo (3)", "type
// instances of F (2)", "data instances of D (2)", "instances of (:<:) (2)".
export function bundleTitle(
  kind: InstKind,
  subject: string,
  n: number,
): string {
  const name = isOperator(subject) ? `(${subject})` : subject;
  return `${kindPlurals[kind]} of ${name} (${n})`;
}
