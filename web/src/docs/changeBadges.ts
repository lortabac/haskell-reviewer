// Change badges on a docs page (D-391): which declaration of the page
// each api/changes entry is, and what was removed from the module.
// Pure.
import type { ChangeEntry, ChangesNotice, DeclRef } from "../api/changes";
import type { AnyDecl, Declaration, Handle } from "../api/module";
import { entryOwnHash, idName } from "../changes/entries";
import { badgeLabel, badgeTexts, movedTo, renamedTo } from "../changes/words";
import type { DiffSessionSide } from "../sides";
import type { PageIndex } from "./pageIndex";
import { shown } from "./sections";

export type Tone = "added" | "removed" | "modified" | "muted" | "renamed";

export interface Badge {
  entry: ChangeEntry;
  label: string;
  tone: Tone;
  // The entry's hash on /changes.
  hash: string;
}

// A declaration of the base module not on head here.
export interface RemovedItem {
  entry: ChangeEntry;
  base: DeclRef;
  // "removed", "moved to M", "moved to M, renamed to x".
  label: string;
  tone: Tone;
  hash: string;
}

export interface PageChanges {
  byHandle: ReadonlyMap<Handle, Badge>;
  // Head pages only, by base line.
  removed: RemovedItem[];
}

export function badgeTone(e: ChangeEntry): Tone {
  switch (e.change) {
    case "added":
      return "added";
    case "removed":
      return "removed";
    case "signature":
    case "body":
    case "docs":
      return "modified";
    case "formatting":
      return "muted";
    case "moved-or-renamed":
      return "renamed";
  }
}

interface Index {
  decls: readonly AnyDecl[];
  idOf: (d: AnyDecl) => string;
}

// moduleName: a head module ref's name (for "moved to M").
export function pageChanges(
  entries: readonly ChangeEntry[],
  side: DiffSessionSide,
  moduleRef: string,
  ix: Index,
  moduleName: (ref: string) => string,
): PageChanges {
  const here = (r: DeclRef | null): r is DeclRef =>
    r !== null && r.modules.includes(moduleRef);
  const byId = new Map<string, ChangeEntry[]>();
  for (const e of entries) {
    const r = side === "head" ? e.head : e.base;
    if (!here(r)) continue;
    const list = byId.get(r.id);
    if (list === undefined) byId.set(r.id, [e]);
    else list.push(e);
  }
  const byHandle = new Map<Handle, Badge>();
  const used = new Set<ChangeEntry>();
  const give = (d: AnyDecl, e: ChangeEntry) => {
    used.add(e);
    byHandle.set(d.n, {
      entry: e,
      label: badgeLabel(e),
      tone: badgeTone(e),
      hash: entryOwnHash(e) ?? "",
    });
  };
  const free = (d: AnyDecl) =>
    byId.get(ix.idOf(d))?.filter((e) => !used.has(e)) ?? [];
  // A shared key or a CPP copy: first the entry whose lines hold the
  // declaration's line, then the rest in page order.
  for (const d of ix.decls) {
    const e = free(d).find((x) => {
      const r = side === "head" ? x.head : x.base;
      return r !== null && r.lines[0] <= d.line && d.line <= r.lines[1];
    });
    if (e !== undefined) give(d, e);
  }
  for (const d of ix.decls) {
    if (byHandle.has(d.n)) continue;
    const e = free(d)[0];
    if (e !== undefined) give(d, e);
  }
  const removed: RemovedItem[] = [];
  if (side === "head") {
    for (const e of entries) {
      const b = e.base;
      const h = e.head;
      if (!here(b) || h?.modules.includes(moduleRef) === true) continue;
      let label: string = badgeTexts.removed;
      let tone: Tone = "removed";
      if (h !== null) {
        label = movedTo(moduleName(h.modules[0] ?? ""));
        if (e.renamed) label += ", " + renamedTo(idName(h.id));
        tone = "renamed";
      }
      removed.push({
        entry: e,
        base: b,
        label,
        tone,
        hash: entryOwnHash(e) ?? "",
      });
    }
    removed.sort((x, y) => x.base.lines[0] - y.base.lines[0]);
  }
  return { byHandle, removed };
}

type ModuleMoved = Extract<ChangesNotice, { kind: "module-moved" }>;

// The module moved whole, seen from this page: the other side's ref.
export function movedModule(
  notices: readonly ChangesNotice[],
  side: DiffSessionSide,
  moduleRef: string,
): string | undefined {
  for (const n of notices) {
    if (n.kind !== "module-moved") continue;
    const m: ModuleMoved = n;
    const [mine, other] = side === "head" ? [m.head, m.base] : [m.base, m.head];
    if (mine.includes(moduleRef)) return other[0];
  }
  return undefined;
}

// Badged ones that Exported only hides (not counting instances, as
// the toolbar's count, D-204).
export function hiddenChanged(
  byHandle: ReadonlyMap<Handle, Badge>,
  ix: Pick<PageIndex, "byHandle" | "topOf" | "page">,
  exportedOnly: boolean,
): number {
  if (!exportedOnly) return 0;
  const tops = new Set<AnyDecl>(
    ix.page.declarations.filter(
      (d): d is Exclude<Declaration, { kind: "splice" }> => d.kind !== "splice",
    ),
  );
  let n = 0;
  for (const h of byHandle.keys()) {
    const d = ix.byHandle.get(h);
    if (d === undefined) continue;
    const top = ix.topOf(d);
    if (!tops.has(top)) continue;
    const t = top as Declaration;
    if (t.kind === "instance" || t.kind === "faminst") continue;
    if (!shown(t, true) || (d !== top && !d.exported)) n++;
  }
  return n;
}
