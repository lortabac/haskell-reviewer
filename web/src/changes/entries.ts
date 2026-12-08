// The Changes view's list, from the api/changes answer (SPEC §4.6,
// D-388). Pure.
import type {
  ChangeEntry,
  ChangesNotice,
  DeclRef,
  EntryChange,
} from "../api/changes";
import type { CodeToken } from "../api/code";
import { location } from "../copy/names";
import { isOperator } from "../docs/signature";
import type { ModuleOrder } from "../modules/order";
import {
  follows,
  inferredTip,
  kindWords,
  movedFrom,
  changesTexts,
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

export interface ModuleSection {
  // The first module ref of the entries' main side.
  ref: string;
  side: MainSide;
  path: string;
  entries: ChangeEntry[];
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
// a module (kind, then line).
export function groupEntries(
  entries: readonly ChangeEntry[],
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
export function entryTitle(r: DeclRef): string {
  const word = kindWords[r.kind];
  const name = idName(r.id);
  return word === undefined ? name : `${word} ${name}`;
}

export type Flag =
  | { kind: "text"; text: string }
  | { kind: "inferred"; text: string; tip: string };

// The flags after an entry's title. moduleName: a module ref's name.
export function entryFlags(
  e: ChangeEntry,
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
