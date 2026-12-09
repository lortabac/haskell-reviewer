// The Changes view's list, from the api/changes answer (SPEC §4.6,
// D-388). Pure.
import {
  type ChangeEntry,
  type ChangesNotice,
  type DeclRef,
  type EntryChange,
  unitKinds,
} from "../api/changes";
import type { CodeToken } from "../api/code";
import { docsHref } from "../api/module";
import { location, qualified } from "../copy/names";
import type { DiffLine } from "../diff/urls";
import { lineHref } from "../files/paths";
import { isOperator } from "../docs/signature";
import type { ModuleOrder } from "../modules/order";
import {
  follows,
  inferredTip,
  kindWords,
  movedFrom,
  changesTexts,
  pairedWith,
  renamedFrom,
} from "./words";

export const groupOrder: readonly EntryChange[] = [
  "signature",
  "added",
  "removed",
  "body",
  "docs",
  "moved-or-renamed",
  "formatting",
];

// Always closed at first (SPEC §4.6).
export const closedGroups: ReadonlySet<EntryChange> = new Set([
  "moved-or-renamed",
  "formatting",
]);

// Groups open at first up to this many entries in all (G18, as D-336).
export const openAllUpTo = 500;

export function openByCount(entries: number): boolean {
  return entries <= openAllUpTo;
}

export type MainSide = "base" | "head";

// Head, base for a removed one.
export function mainSide(e: ChangeEntry): MainSide {
  return e.head === null ? "base" : "head";
}

export function mainRef(e: ChangeEntry): DeclRef | undefined {
  return e.head ?? e.base ?? undefined;
}

type ModuleMoved = Extract<ChangesNotice, { kind: "module-moved" }>;
type SharedKeys = Extract<ChangesNotice, { kind: "shared-keys" }>;

// A half of an inferred pair shown as removed + added (D-389).
export interface Half {
  // The entry it was, for Pair again's focus.
  pairKey: string;
  // The inferred pairs to pair again (by key): its own, or the renames
  // it follows.
  pairs: string[];
  // The other side's declaration.
  other: DeclRef;
}

// An entry as the page shows it: from the answer, or a half.
export type ShownEntry = ChangeEntry & { half?: Half };

export interface ModuleSection {
  // The first module ref of the entries' main side.
  ref: string;
  side: MainSide;
  path: string;
  entries: ShownEntry[];
  notices: SharedKeys[];
}

export interface Group {
  change: EntryChange;
  modules: ModuleSection[];
  // Moved or renamed only: whole modules moved.
  moved: ModuleMoved[];
}

export interface Grouped {
  groups: Group[];
  // Notices with no place in a module.
  notices: ChangesNotice[];
  entries: number;
  // Distinct module refs (a module with removed and other entries
  // counts once).
  modules: number;
}

// Sidebar order (G11): head's tree, then base's for modules only there,
// then the rest by ref. A removed entry in a module still on head goes
// by head's tree too.
export function moduleRank(
  head: ModuleOrder | undefined,
  base: ModuleOrder | undefined,
): (ref: string) => number {
  const n = head?.all.length ?? 0;
  return (ref) => {
    const h = head?.at.get(ref);
    if (h !== undefined) return h;
    const b = base?.at.get(ref);
    return b === undefined ? Number.MAX_SAFE_INTEGER : n + b;
  };
}

function byText(a: string, b: string): number {
  return a < b ? -1 : a > b ? 1 : 0;
}

// Groups by class, then module. Entries keep the answer's order inside
// a module (kind, then line); a module with halves is sorted that way.
export function groupEntries(
  entries: readonly ShownEntry[],
  notices: readonly ChangesNotice[],
  rank: (ref: string) => number,
): Grouped {
  const byChange = new Map<EntryChange, Map<string, ModuleSection>>();
  const all = new Set<string>();
  let count = 0;
  for (const e of entries) {
    const r = mainRef(e);
    if (r === undefined) continue;
    const side = mainSide(e);
    const ref = r.modules[0] ?? "";
    const key = `${side} ${ref}`;
    all.add(ref);
    count++;
    let mods = byChange.get(e.change);
    if (mods === undefined) {
      mods = new Map<string, ModuleSection>();
      byChange.set(e.change, mods);
    }
    let m = mods.get(key);
    if (m === undefined) {
      m = { ref, side, path: r.path, entries: [], notices: [] };
      mods.set(key, m);
    }
    m.entries.push(e);
  }
  const groups: Group[] = [];
  for (const change of groupOrder) {
    const mods = [...(byChange.get(change)?.values() ?? [])];
    for (const m of mods) {
      if (m.entries.some((e) => e.half !== undefined)) {
        m.entries.sort(byKindLine);
      }
    }
    mods.sort(
      (a, b) =>
        rank(a.ref) - rank(b.ref) ||
        byText(a.ref, b.ref) ||
        byText(a.side, b.side),
    );
    groups.push({ change, modules: mods, moved: [] });
  }
  const loose: ChangesNotice[] = [];
  for (const n of notices) {
    if (n.kind === "module-moved") {
      groups.find((g) => g.change === "moved-or-renamed")?.moved.push(n);
    } else if (n.kind === "shared-keys") {
      const m = sharedKeysHome(groups, n);
      if (m === undefined) loose.push(n);
      else m.notices.push(n);
    } else loose.push(n);
  }
  return {
    groups: groups.filter((g) => g.modules.length > 0 || g.moved.length > 0),
    notices: loose,
    entries: count,
    modules: all.size,
  };
}

const kindRank = (e: ChangeEntry): number =>
  unitKinds.indexOf(mainRef(e)?.kind ?? "value");

// As the answer orders entries in a module: kind, line, id.
function byKindLine(a: ChangeEntry, b: ChangeEntry): number {
  const ra = mainRef(a);
  const rb = mainRef(b);
  return (
    kindRank(a) - kindRank(b) ||
    (ra?.lines[0] ?? 0) - (rb?.lines[0] ?? 0) ||
    byText(ra?.id ?? "", rb?.id ?? "")
  );
}

// Moved or renamed, following a rename too (D-389).
export function isMovement(e: ChangeEntry): boolean {
  return e.moved || e.renamed || e.link?.kind === "follows";
}

// An entry's key on the page: its main side, module, id and first
// line. A split pair's added half has the pair's key.
export function entryKey(e: ChangeEntry): string {
  const r = mainRef(e);
  return JSON.stringify([
    mainSide(e),
    r?.modules[0] ?? "",
    r?.id ?? "",
    r?.lines[0] ?? 0,
  ]);
}

// Only inferred pairs can be shown as removed + added (D-389).
export function canSplit(e: ChangeEntry): boolean {
  return e.link?.kind === "inferred" && e.base !== null && e.head !== null;
}

function sameDecl(r: DeclRef, module: string, id: string): boolean {
  return r.id === id && r.modules.includes(module);
}

// The entries with the split pairs (by key) shown as removed + added:
// an inferred pair, and the entries that follow its rename.
export function splitEntries(
  entries: readonly ChangeEntry[],
  split: ReadonlySet<string>,
): ShownEntry[] {
  if (split.size === 0) return [...entries];
  const pairs = entries.filter((e) => canSplit(e) && split.has(entryKey(e)));
  const out: ShownEntry[] = [];
  for (const e of entries) {
    let undo: string[] = [];
    if (pairs.includes(e)) undo = [entryKey(e)];
    else if (e.link?.kind === "follows") {
      const renames = e.link.renames;
      undo = pairs
        .filter((p) =>
          renames.some(
            (r) =>
              p.base !== null &&
              p.head !== null &&
              sameDecl(p.base, r.base.module, r.base.id) &&
              sameDecl(p.head, r.head.module, r.head.id),
          ),
        )
        .map(entryKey);
    }
    if (undo.length === 0 || e.base === null || e.head === null) {
      out.push(e);
      continue;
    }
    const plain = { docsAlso: false, moved: false, renamed: false, link: null };
    const pairKey = entryKey(e);
    out.push({
      ...plain,
      change: "removed",
      base: e.base,
      head: null,
      half: { pairKey, pairs: undo, other: e.head },
    });
    out.push({
      ...plain,
      change: "added",
      base: null,
      head: e.head,
      half: { pairKey, pairs: undo, other: e.base },
    });
  }
  return out;
}

// Movements only (D-389): moved or renamed entries, halves too; notices
// about moves and renames, and shared keys of an entry still there.
export function movementsOnly(
  entries: readonly ShownEntry[],
  notices: readonly ChangesNotice[],
): { entries: ShownEntry[]; notices: ChangesNotice[] } {
  const kept = entries.filter((e) => isMovement(e) || e.half !== undefined);
  const has = (n: SharedKeys) => {
    const mod = n.modules[0];
    return kept.some((e) =>
      [e.base, e.head].some(
        (r) =>
          r !== null &&
          r.id === n.id &&
          mod !== undefined &&
          r.modules.includes(mod),
      ),
    );
  };
  return {
    entries: kept,
    notices: notices.filter((n) => n.kind !== "shared-keys" || has(n)),
  };
}

// The first module section with an entry of that key.
function sharedKeysHome(
  groups: readonly Group[],
  n: SharedKeys,
): ModuleSection | undefined {
  const mod = n.modules[0];
  const has = (r: DeclRef | null) =>
    r !== null && r.id === n.id && mod !== undefined && r.modules.includes(mod);
  for (const g of groups) {
    for (const m of g.modules) {
      if (m.entries.some((e) => has(e.head) || has(e.base))) return m;
    }
  }
  return undefined;
}

// The name in an id: "val:area" -> "area", "val:<+>" -> "(<+>)",
// "inst:Eq:TS" -> "Eq TS".
export function idName(id: string): string {
  const m = /^([a-z]+):(.*)$/s.exec(id);
  if (m === null) return id;
  const [, ns = "", rest = ""] = m;
  if (ns === "inst") {
    const c = rest.indexOf(":");
    return c === -1 ? rest : `${rest.slice(0, c)} ${rest.slice(c + 1)}`;
  }
  return rest !== "" && isOperator(rest) ? `(${rest})` : rest;
}

// "class Named", "method area", "instance Eq TS", "sigF".
export function entryTitle(r: Pick<DeclRef, "kind" | "id">): string {
  const word = kindWords[r.kind];
  const name = idName(r.id);
  return word === undefined ? name : `${word} ${name}`;
}

export type Flag =
  | { kind: "text"; text: string }
  | { kind: "inferred"; text: string; tip: string };

// The flags after an entry's title. moduleName: a module ref's name.
export function entryFlags(
  e: ShownEntry,
  moduleName: (ref: string, side: MainSide) => string,
): Flag[] {
  const out: Flag[] = [];
  const text = (t: string) => out.push({ kind: "text", text: t });
  const from = e.base?.modules[0];
  if (e.moved && from !== undefined) text(movedFrom(moduleName(from, "base")));
  if (e.renamed && e.base !== null) text(renamedFrom(idName(e.base.id)));
  if (e.link?.kind === "follows") {
    text(
      follows(
        e.link.renames.map((r): [string, string] => [
          idName(r.base.id),
          idName(r.head.id),
        ]),
      ),
    );
  }
  if (e.docsAlso) text(changesTexts.docsAlso);
  if (e.half !== undefined) text(pairedWith(idName(e.half.other.id)));
  if (e.link?.kind === "inferred") {
    out.push({
      kind: "inferred",
      text: changesTexts.inferred,
      tip: inferredTip(e.link.score),
    });
  }
  return out;
}

// A signature change whose heads have no marks (D-385).
export function hasNoMarks(e: ChangeEntry): boolean {
  return (
    e.change === "signature" &&
    (e.base?.marks.length ?? 0) === 0 &&
    (e.head?.marks.length ?? 0) === 0
  );
}

// The marked tokens of a head, by object.
export function markSet(r: DeclRef): Set<CodeToken> {
  const code = r.code ?? [];
  const out = new Set<CodeToken>();
  for (const i of r.marks) {
    const t = code[i];
    if (t !== undefined) out.add(t);
  }
  return out;
}

// Copy location (D-388): path:first-last of the main side.
export function entryLocation(e: ChangeEntry): string | undefined {
  const r = mainRef(e);
  return r === undefined ? undefined : location(r.path, r.lines[0], r.lines[1]);
}

// An entry's own hash (its permalink): main side's module ref and id.
export function entryOwnHash(e: ChangeEntry): string | undefined {
  const r = mainRef(e);
  return r === undefined ? undefined : entryHash(r.modules[0] ?? "", r.id);
}

// /changes#<ref>@<decl> (SPEC §4.1): both parts percent-encoded, so
// the first "@" splits them.
export function entryHash(ref: string, id: string): string {
  return `#${encodeURIComponent(ref)}@${encodeURIComponent(id)}`;
}

// The ref and id of a hash, or undefined.
export function parseEntryHash(
  hash: string,
): { ref: string; id: string } | undefined {
  const h = hash.startsWith("#") ? hash.slice(1) : hash;
  const at = h.indexOf("@");
  if (at <= 0 || at === h.length - 1) return undefined;
  try {
    return {
      ref: decodeURIComponent(h.slice(0, at)),
      id: decodeURIComponent(h.slice(at + 1)),
    };
  } catch {
    return undefined;
  }
}

// Where an entry's Docs, Source and Diff go (SPEC §4.6): its main
// side, at its first line. diff is undefined if the file has no diff.
export interface EntryLinks {
  docs: string;
  source: string;
  diff: string | undefined;
}

export function entryLinks(
  e: ChangeEntry,
  diffLink: (side: MainSide, path: string, at?: DiffLine) => string | undefined,
): EntryLinks | undefined {
  const r = mainRef(e);
  if (r === undefined) return undefined;
  const side = mainSide(e);
  const line = r.lines[0];
  return {
    docs: docsHref(side, r.modules[0] ?? "", r.id),
    source: lineHref(side, r.path, line),
    diff: diffLink(side, r.path, { side, line }),
  };
}

// What y copies (SPEC §5.7): Module.name; an instance has no name, so
// its title.
export function entryCopyText(
  e: ChangeEntry,
  moduleName: (ref: string, side: MainSide) => string,
): string | undefined {
  const r = mainRef(e);
  if (r === undefined) return undefined;
  if (r.kind === "instance" || r.kind === "faminst") return entryTitle(r);
  const name = /^[a-z]+:(.*)$/s.exec(r.id)?.[1] ?? r.id;
  return qualified(moduleName(r.modules[0] ?? "", mainSide(e)), name);
}
