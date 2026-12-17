// The Changes view's list, from the api/changes answer (SPEC §4.6,
// D-388). Pure.
import {
  type ChangeEntry,
  type ChangesNotice,
  type DeclRef,
  type EntryChange,
  type UnitKind,
} from "../api/changes";
import type { CodeToken } from "../api/code";
import { docsHref } from "../api/module";
import { location, qualified } from "../copy/names";
import type { DiffLine } from "../diff/urls";
import { lineHref } from "../files/paths";
import { splitInst, unqualified } from "../docs/instId";
import { isOperator } from "../docs/signature";
import type { ModuleOrder } from "../modules/order";
import {
  follows,
  inferredTip,
  type InstKind,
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
const closedGroups: ReadonlySet<EntryChange> = new Set([
  "moved-or-renamed",
  "formatting",
]);

// Groups open at first up to this many entries in all (G18, as D-336).
export const openAllUpTo = 500;

// A group open at first: up to openAllUpTo entries in all, all but the
// closed ones; over it, only Signature (D-402).
export function initiallyOpen(change: EntryChange, total: number): boolean {
  if (closedGroups.has(change)) return false;
  return total <= openAllUpTo || change === "signature";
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
  // Every entry, bundled ones too: counts go by these.
  entries: ShownEntry[];
  // What the section shows, in order: entries and bundles.
  items: Item[];
  notices: SharedKeys[];
}

// Instances of one type in one group and module (D-405): one closed
// section, the members inside.
export interface Bundle {
  // bundle:<side> <module> <change> <kind> <subject>
  key: string;
  kind: InstKind;
  subject: string;
  members: ShownEntry[];
  // One per member: "Eq", or "ToJSON (Foo Int)".
  labels: string[];
}

export type Item =
  { kind: "entry"; entry: ShownEntry } | { kind: "bundle"; bundle: Bundle };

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
      m = { ref, side, path: r.path, entries: [], items: [], notices: [] };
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
      m.items = bundled(change, m);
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

// As the server's kindRank: both family instance kinds are 3.
const kindRanks: Record<UnitKind, number> = {
  type: 0,
  class: 1,
  method: 2,
  faminst: 3,
  datainst: 3,
  instance: 4,
  patsyn: 5,
  value: 6,
};

const kindRank = (e: ChangeEntry): number =>
  kindRanks[mainRef(e)?.kind ?? "value"];

const isFamInst = (k: UnitKind): boolean => k === "faminst" || k === "datainst";

const isInstanceKind = (k: UnitKind): k is InstKind =>
  k === "instance" || isFamInst(k);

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

// Instance bundles (D-405). Only these groups: there an instance says
// nothing beyond its class. A changed instance is its own entry.
const bundledChanges: ReadonlySet<EntryChange> = new Set([
  "added",
  "removed",
  "moved-or-renamed",
  "formatting",
]);

// Cut s at sep where it is at the top level: not in brackets or a
// string literal.
function splitTop(s: string, sep: string): string[] {
  const out: string[] = [];
  let cur = "";
  let depth = 0;
  let quote = false;
  for (let i = 0; i < s.length; i++) {
    const ch = s[i] ?? "";
    if (quote) {
      cur += ch;
      if (ch === "\\") cur += s[++i] ?? "";
      else if (ch === '"') quote = false;
      continue;
    }
    if (ch === '"') quote = true;
    else if (ch === "(" || ch === "[") depth++;
    else if (ch === ")" || ch === "]") depth = Math.max(0, depth - 1);
    else if (ch === sep && depth === 0) {
      out.push(cur);
      cur = "";
      continue;
    }
    cur += ch;
  }
  out.push(cur);
  return out;
}

// The top-level words of an instance head: names, literals, operators
// and bracketed groups. "Maybe a" -> ["Maybe", "a"]; "a (State a)" ->
// ["a", "(State a)"].
export function headWords(head: string): string[] {
  return splitTop(head, " ").filter((w) => w !== "");
}

// A type name, maybe with its module: "T", "Data.Map.Map".
const isCon = (w: string) => /^\p{Lu}[\p{L}\p{N}_']*$/u.test(unqualified(w));
const isVar = (w: string) => /^[\p{Ll}_][\p{L}\p{N}_']*$/u.test(w);
// An operator word: "->", ":+:", "~", "M.:+:". Not a name, literal or
// group.
const isOp = (w: string) => !/^[\p{L}\p{N}_'"([]/u.test(unqualified(w));

// The first name in a group in parens, if it is a type applied (not a
// tuple, not an operator): "(State a)" -> State.
function groupName(w: string): string | undefined {
  if (!w.startsWith("(") || !w.endsWith(")")) return undefined;
  const body = w.slice(1, -1);
  if (splitTop(body, ",").length > 1) return undefined;
  const inner = headWords(body);
  const name = inner[0];
  return !inner.some(isOp) && name !== undefined && isCon(name)
    ? name
    : undefined;
}

// What an instance may be about, from its key (Note [Instance keys]),
// best guess first. A family instance: the family. Else the type in
// the head:
// - the first word, if a type name ("T a", "Maybe Int");
// - the last argument, or the first name in it if in parens
//   ("a (State a)" -> State);
// - else (a variable, a list, a tuple, an operator) the class.
// Both the first and the last word can be type names
// ("MonadReader Env App", or "Maybe Int"): then both, and bundled()
// picks one.
export function subjectChoices(r: Pick<DeclRef, "id" | "kind">): string[] {
  const p = splitInst(r.id);
  if (p === undefined) return [];
  const cls = p.cls === "" ? [] : [p.cls];
  if (isFamInst(r.kind)) return cls;
  const ws = headWords(p.head);
  if (ws.some(isOp)) return cls;
  const first = ws[0];
  const last = ws.at(-1);
  const lastName =
    last === undefined ? undefined : isCon(last) ? last : groupName(last);
  const out: string[] = [];
  if (first !== undefined && isCon(first)) out.push(first);
  if (lastName !== undefined && ws.length > 1 && lastName !== out[0]) {
    out.push(lastName);
  }
  return out.length > 0 ? out : cls;
}

// The best guess alone: see subjectChoices.
export function instanceSubject(
  r: Pick<DeclRef, "id" | "kind">,
): string | undefined {
  return subjectChoices(r)[0];
}

// A member's label in its bundle: the class alone when the head is the
// subject on variables ("Eq" for "Eq T a"), else its name.
export function memberLabel(
  r: Pick<DeclRef, "id" | "kind">,
  subject: string,
): string {
  const p = splitInst(r.id);
  if (p === undefined || isFamInst(r.kind)) return idName(r.id);
  const [first, ...rest] = headWords(p.head);
  return first === subject && rest.every(isVar) ? p.cls : idName(r.id);
}

// The id of a subject's own entry: a type, or the class.
const subjectIds = (s: string) => [`type:${s}`, `class:${s}`];

// A module section's items: instances of one subject (two or more) in
// one bundle, right after the subject's own entry if it is here, else
// at its first member's place.
function bundled(change: EntryChange, m: ModuleSection): Item[] {
  const plain = (): Item[] =>
    m.entries.map((entry) => ({ kind: "entry", entry }));
  if (!bundledChanges.has(change)) return plain();
  const insts = m.entries.flatMap((e) => {
    const r = mainRef(e);
    if (r === undefined || e.half !== undefined) return [];
    const kind = r.kind;
    if (!isInstanceKind(kind)) return [];
    return [{ e, r, kind, choices: subjectChoices(r) }];
  });
  // Two choices ("MonadReader Env App"): the one other instances here
  // are surely about wins ("Functor App"), then the one with its own
  // entry here; else the first.
  const sure = new Set(
    insts.filter((i) => i.choices.length === 1).map((i) => i.choices[0]),
  );
  const own = new Set(m.entries.map((e) => mainRef(e)?.id ?? ""));
  const score = (s: string) =>
    (sure.has(s) ? 2 : 0) + (subjectIds(s).some((id) => own.has(id)) ? 1 : 0);
  const found = new Map<string, Bundle>();
  for (const { e, r, kind, choices } of insts) {
    const [first, other] = choices;
    const subject =
      other !== undefined && score(other) > score(first ?? "") ? other : first;
    if (subject === undefined || subject === "") continue;
    const key = `bundle:${m.side} ${m.ref} ${change} ${kind} ${subject}`;
    let b = found.get(key);
    if (b === undefined) {
      b = { key, kind, subject, members: [], labels: [] };
      found.set(key, b);
    }
    b.members.push(e);
    b.labels.push(memberLabel(r, subject));
  }
  const bundles = [...found.values()].filter((b) => b.members.length > 1);
  if (bundles.length === 0) return plain();
  const of = new Map<ShownEntry, Bundle>();
  for (const b of bundles) for (const e of b.members) of.set(e, b);
  // Bundles placed after their subject's entry.
  const after = new Map<ShownEntry, Bundle[]>();
  const placed = new Set<Bundle>();
  for (const b of bundles) {
    const ids = subjectIds(b.subject);
    const owner = m.entries.find(
      (e) => !of.has(e) && ids.includes(mainRef(e)?.id ?? ""),
    );
    if (owner === undefined) continue;
    after.set(owner, [...(after.get(owner) ?? []), b]);
    placed.add(b);
  }
  const out: Item[] = [];
  for (const e of m.entries) {
    const b = of.get(e);
    if (b !== undefined) {
      if (b.members[0] === e && !placed.has(b)) {
        out.push({ kind: "bundle", bundle: b });
      }
      continue;
    }
    out.push({ kind: "entry", entry: e });
    for (const a of after.get(e) ?? []) out.push({ kind: "bundle", bundle: a });
  }
  return out;
}

// The name in an id: "val:area" -> "area", "val:<+>" -> "(<+>)",
// "inst:Eq:TS" -> "Eq TS", "inst:M.:<::f g" -> "(M.:<:) f g".
export function idName(id: string): string {
  const m = /^([a-z]+):(.*)$/s.exec(id);
  if (m === null) return id;
  const [, ns = "", rest = ""] = m;
  if (ns === "inst") {
    const p = splitInst(id);
    if (p === undefined) return rest;
    const cls = isOperator(p.cls) ? `(${p.cls})` : p.cls;
    return p.head === "" ? cls : `${cls} ${p.head}`;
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

// Kinds whose whole change shows in the head (D-418).
const headOnly = new Set<UnitKind>(["type", "class", "faminst", "datainst"]);

// The entry has a + and a diff (D-418). Not for a signature change of
// a type, class or family instance with marks and no docs change: the
// head shows it all. Values, methods, pattern synonyms and instances
// keep it: the body may have changed too (D-40).
export function hasEntryDiff(e: ChangeEntry): boolean {
  const r = mainRef(e);
  return !(
    e.change === "signature" &&
    !e.docsAlso &&
    !hasNoMarks(e) &&
    r !== undefined &&
    headOnly.has(r.kind)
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
  if (isInstanceKind(r.kind)) return entryTitle(r);
  const name = /^[a-z]+:(.*)$/s.exec(r.id)?.[1] ?? r.id;
  return qualified(moduleName(r.modules[0] ?? "", mainSide(e)), name);
}
