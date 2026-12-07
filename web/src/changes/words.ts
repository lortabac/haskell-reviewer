// Words of the Changes view (SPEC §4.6, D-388).
import type { EntryChange, UnitKind } from "../api/changes";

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
};

// "Loading changes… 12 of 40 modules" (SPEC §10.2).
export function pendingText(ready: number, total: number): string {
  return `${changesTexts.loading} ${ready} of ${total} modules`;
}

function plural(n: number, one: string, many: string): string {
  return `${n} ${n === 1 ? one : many}`;
}

// "30 entries in 19 modules."
export function summaryText(entries: number, modules: number): string {
  return `${plural(entries, "entry", "entries")} in ${plural(modules, "module", "modules")}.`;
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
  instance: "instance",
  patsyn: "pattern",
  value: undefined,
};

const kindPlurals: Record<UnitKind, string> = {
  type: "types",
  class: "classes",
  method: "methods",
  faminst: "type instances",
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
