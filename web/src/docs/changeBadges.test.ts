// @vitest-environment node
import { describe, expect, it } from "vitest";
import type { ChangeEntry, ChangesNotice, DeclRef } from "../api/changes";
import type { AnyDecl } from "../api/module";
import { changesFixture } from "../../test/changes";
import { badgeLabel } from "../changes/words";
import { badgeTone, movedModule, pageChanges } from "./changeBadges";

const semantic = changesFixture("semantic") as unknown as {
  entries: ChangeEntry[];
  notices: ChangesNotice[];
};

// A page with these (id, line) declarations, handles from 0.
function page(decls: [string, number][]) {
  const ds = decls.map(([id, line], n) => ({ n, id, line }));
  return {
    decls: ds as unknown as AnyDecl[],
    idOf: (d: AnyDecl) => (d as unknown as { id: string }).id,
  };
}

const name = (r: string) => `N.${r}`;

function ref(over: Partial<DeclRef>): DeclRef {
  return {
    modules: ["M"],
    path: "M.hs",
    id: "val:f",
    kind: "value",
    lines: [1, 2],
    code: null,
    marks: [],
    ...over,
  };
}

function entry(over: Partial<ChangeEntry>): ChangeEntry {
  return {
    change: "body",
    docsAlso: false,
    moved: false,
    renamed: false,
    link: { kind: "by-key" },
    base: ref({}),
    head: ref({}),
    ...over,
  };
}

const labels = (c: ReturnType<typeof pageChanges>) =>
  [...c.byHandle.entries()].map(([n, b]) => [n, b.label]);

describe("pageChanges", () => {
  it("head side: sig changed, added, by id", () => {
    const c = pageChanges(
      semantic.entries,
      "head",
      "Sig",
      page([["val:sigF", 3]]),
      name,
    );
    expect(labels(c)).toEqual([[0, "signature changed"]]);
    expect(c.byHandle.get(0)?.hash).toBe("#Sig@val%3AsigF");
    expect(c.removed).toEqual([]);
  });

  it("class methods and an added method", () => {
    const c = pageChanges(
      semantic.entries,
      "head",
      "Class",
      page([
        ["class:Shape", 3],
        ["val:area", 4],
        ["val:perimeter", 5],
        ["class:Named", 6],
        ["val:name", 7],
      ]),
      name,
    );
    expect(labels(c)).toEqual([
      [1, "signature changed"],
      [2, "added"],
      [3, "signature changed"],
    ]);
  });

  it("instances: an added one", () => {
    const c = pageChanges(
      semantic.entries,
      "head",
      "DerivAdd",
      page([
        ["type:DA", 3],
        ["inst:Show:DA", 3],
        ["inst:Eq:DA", 3],
      ]),
      name,
    );
    expect(labels(c)).toEqual([
      [0, "signature changed"],
      [2, "added"],
    ]);
  });

  it("base side: removed and moved; head side: moved, G4 flags only", () => {
    const base = pageChanges(
      semantic.entries,
      "base",
      "MoveFrom",
      page([
        ["val:stay", 3],
        ["val:movedF", 6],
        ["val:movedSig", 9],
      ]),
      name,
    );
    expect(labels(base)).toEqual([
      [1, "moved"],
      [2, "signature changed, moved"],
    ]);
    expect(base.removed).toEqual([]);
    const head = pageChanges(
      semantic.entries,
      "head",
      "MoveTo",
      page([
        ["val:movedF", 3],
        ["val:movedSig", 6],
      ]),
      name,
    );
    expect(labels(head)).toEqual([
      [0, "moved"],
      [1, "signature changed, moved"],
    ]);
    expect(head.byHandle.get(0)?.tone).toBe("renamed");
  });

  it("removed list: removed, moved to, not renamed in place", () => {
    const from = pageChanges(
      semantic.entries,
      "head",
      "MoveFrom",
      page([["val:stay", 3]]),
      name,
    );
    expect(from.removed.map((r) => [r.base.id, r.label])).toEqual([
      ["val:movedF", "moved to N.MoveTo"],
      ["val:movedSig", "moved to N.MoveTo"],
    ]);
    const removed = pageChanges(
      semantic.entries,
      "head",
      "Removed",
      page([["val:removedKeep", 3]]),
      name,
    );
    expect(removed.removed.map((r) => [r.base.id, r.label, r.tone])).toEqual([
      ["val:removedT", "removed", "removed"],
    ]);
    expect(removed.removed[0]?.hash).toBe("#Removed@val%3AremovedT");
    const rename = pageChanges(
      semantic.entries,
      "head",
      "Rename",
      page([
        ["val:newName", 3],
        ["val:newBody", 6],
      ]),
      name,
    );
    expect(rename.removed).toEqual([]);
    expect(labels(rename)).toEqual([
      [0, "renamed"],
      [1, "body changed, renamed"],
    ]);
  });

  it("moved and renamed away: both said", () => {
    const e = entry({
      change: "moved-or-renamed",
      moved: true,
      renamed: true,
      head: ref({ modules: ["B"], id: "val:g" }),
    });
    const c = pageChanges([e], "head", "M", page([]), name);
    expect(c.removed[0]?.label).toBe("moved to N.B, renamed to g");
  });

  it("merged modules: any of the refs", () => {
    const e = entry({ head: ref({ modules: ["a:M", "b:M"] }) });
    const c = pageChanges([e], "head", "b:M", page([["val:f", 1]]), name);
    expect(labels(c)).toEqual([[0, "body changed"]]);
  });

  it("a shared key or CPP copy: by line, each entry once", () => {
    const e1 = entry({ head: ref({ lines: [1, 2] }) });
    const e2 = entry({ change: "docs", head: ref({ lines: [5, 6] }) });
    const c = pageChanges(
      [e1, e2],
      "head",
      "M",
      page([
        ["val:f", 5],
        ["val:f", 1],
        ["val:f", 9],
      ]),
      name,
    );
    expect(labels(c)).toEqual([
      [0, "docs changed"],
      [1, "body changed"],
    ]);
  });

  it("one entry, two same-id decls: the one at its lines", () => {
    const e = entry({ head: ref({ lines: [5, 6] }) });
    const c = pageChanges(
      [e],
      "head",
      "M",
      page([
        ["val:f", 1],
        ["val:f", 5],
      ]),
      name,
    );
    expect(labels(c)).toEqual([[1, "body changed"]]);
  });

  it("page order not line order: still by line", () => {
    const e1 = entry({ head: ref({ lines: [1, 2] }) });
    const e2 = entry({ change: "docs", head: ref({ lines: [5, 6] }) });
    const c = pageChanges(
      [e1, e2],
      "head",
      "M",
      page([
        ["val:f", 5],
        ["val:f", 1],
      ]),
      name,
    );
    expect(labels(c)).toEqual([
      [0, "docs changed"],
      [1, "body changed"],
    ]);
  });

  it("no line match: left over ones in page order", () => {
    const e = entry({ head: ref({ lines: [20, 21] }) });
    const c = pageChanges(
      [e],
      "head",
      "M",
      page([
        ["val:f", 1],
        ["val:f", 5],
      ]),
      name,
    );
    expect(labels(c)).toEqual([[0, "body changed"]]);
  });

  it("entries of other modules are ignored", () => {
    const c = pageChanges(
      [entry({})],
      "head",
      "Other",
      page([["val:f", 1]]),
      name,
    );
    expect(c.byHandle.size).toBe(0);
  });
});

describe("labels and tones", () => {
  it("class word, then flags; no docs also", () => {
    expect(badgeLabel(entry({ change: "signature", docsAlso: true }))).toBe(
      "signature changed",
    );
    expect(badgeLabel(entry({ change: "formatting" }))).toBe("formatting only");
    expect(
      badgeLabel(
        entry({ change: "moved-or-renamed", moved: true, renamed: true }),
      ),
    ).toBe("moved, renamed");
    expect(badgeTone(entry({ change: "formatting" }))).toBe("muted");
    expect(badgeTone(entry({ change: "docs" }))).toBe("modified");
    expect(badgeTone(entry({ change: "added" }))).toBe("added");
  });
});

describe("movedModule", () => {
  const notice: ChangesNotice = {
    kind: "module-moved",
    base: ["Old"],
    head: ["New"],
    entries: [],
  };
  it("the other side's ref, by side", () => {
    expect(movedModule([notice], "head", "New")).toBe("Old");
    expect(movedModule([notice], "base", "Old")).toBe("New");
    expect(movedModule([notice], "head", "Old")).toBeUndefined();
  });
});
