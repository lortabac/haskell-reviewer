import { describe, expect, it } from "vitest";
import { type ChangeEntry, type DeclRef, decodeChanges } from "../api/changes";
import type { ModuleOrder } from "../modules/order";
import { changesFixture } from "../../test/changes";
import {
  canSplit,
  entryFlags,
  entryCopyText,
  entryHash,
  entryLinks,
  entryKey,
  isMovement,
  movementsOnly,
  splitEntries,
  entryOwnHash,
  entryLocation,
  entryTitle,
  groupEntries,
  hasNoMarks,
  idName,
  mainRef,
  markSet,
  moduleRank,
  openByCount,
  parseEntryHash,
} from "./entries";
import { filteredText, noMarksNote, pendingText, summaryText } from "./words";

function ready() {
  const c = decodeChanges(changesFixture("semantic"));
  if (c.kind !== "ready") throw new Error("not ready");
  return c;
}

function ref(over: Partial<DeclRef> = {}): DeclRef {
  return {
    modules: ["A"],
    path: "src/A.hs",
    id: "val:f",
    kind: "value",
    lines: [3, 5],
    code: [["var", "f"]],
    marks: [],
    ...over,
  };
}

function entry(over: Partial<ChangeEntry> = {}): ChangeEntry {
  return {
    change: "body",
    docsAlso: false,
    moved: false,
    renamed: false,
    link: { kind: "by-key" },
    base: ref({ code: null }),
    head: ref(),
    ...over,
  };
}

function order(refs: string[]): ModuleOrder {
  return {
    all: refs.map((r) => ({ ref: r, name: r })),
    at: new Map(refs.map((r, i) => [r, i])),
    changed: [],
  };
}

const byRef = moduleRank(undefined, undefined);

describe("groupEntries", () => {
  it("groups the fixture by class, in SPEC order", () => {
    const c = ready();
    const g = groupEntries(c.entries, c.notices, byRef);
    expect(g.groups.map((x) => x.change)).toEqual([
      "signature",
      "added",
      "removed",
      "body",
      "docs",
      "moved-or-renamed",
      "formatting",
    ]);
    expect(g.entries).toBe(c.entries.length);
    const sig = g.groups[0]!;
    // By ref here (no trees): Class first.
    expect(sig.modules[0]?.ref).toBe("Class");
    expect(sig.modules[0]?.entries.map((e) => e.head?.id)).toEqual([
      "class:Named",
      "val:area",
    ]);
    // A removed one goes under its base module.
    const removed = g.groups.find((x) => x.change === "removed")!;
    expect(removed.modules.every((m) => m.side === "base")).toBe(true);
  });

  it("modules in sidebar order: head's tree, then base's, then by ref", () => {
    const rank = moduleRank(order(["B", "A"]), order(["Z", "Gone"]));
    const es = [
      entry({ head: ref({ modules: ["X"] }) }),
      entry({ head: ref({ modules: ["A"] }) }),
      entry({ change: "body", head: null, base: ref({ modules: ["Gone"] }) }),
      entry({ head: ref({ modules: ["B"] }) }),
    ];
    const g = groupEntries(es, [], rank);
    expect(g.groups[0]?.modules.map((m) => m.ref)).toEqual([
      "B",
      "A",
      "Gone",
      "X",
    ]);
    expect(g.modules).toBe(4);
  });

  it("a removed entry in a module still on head goes by head's tree", () => {
    // DerivDel is on both sides (an instance removed from it), Gone
    // only on base: DerivDel first, though base's tree has Gone first.
    const rank = moduleRank(order(["DerivDel"]), order(["Gone", "DerivDel"]));
    const removed = (m: string) =>
      entry({ change: "removed", head: null, base: ref({ modules: [m] }) });
    const g = groupEntries([removed("Gone"), removed("DerivDel")], [], rank);
    expect(g.groups[0]?.modules.map((m) => m.ref)).toEqual([
      "DerivDel",
      "Gone",
    ]);
  });

  it("a module with removed and other entries counts once", () => {
    const g = groupEntries(
      [
        entry({ head: ref({ modules: ["A"] }) }),
        entry({ change: "removed", head: null, base: ref({ modules: ["A"] }) }),
      ],
      [],
      byRef,
    );
    expect(g.modules).toBe(1);
    expect(g.entries).toBe(2);
  });

  it("notices: shared keys in their module, module moved in its group", () => {
    const es = [entry({ head: ref({ id: "inst:Eq:T", kind: "instance" }) })];
    const g = groupEntries(
      es,
      [
        {
          kind: "shared-keys",
          modules: ["A"],
          id: "inst:Eq:T",
          base: 2,
          head: 1,
        },
        { kind: "renames-skipped", unitKind: "value", base: 9, head: 9 },
        { kind: "module-moved", base: ["Old"], head: ["New"], entries: [] },
      ],
      byRef,
    );
    expect(g.groups[0]?.modules[0]?.notices).toHaveLength(1);
    expect(g.notices.map((n) => n.kind)).toEqual(["renames-skipped"]);
    const moved = g.groups.find((x) => x.change === "moved-or-renamed");
    expect(moved?.moved).toHaveLength(1);
    expect(moved?.modules).toEqual([]);
  });

  it("open up to 500 entries", () => {
    expect(openByCount(500)).toBe(true);
    expect(openByCount(501)).toBe(false);
  });
});

describe("entry texts", () => {
  it("names and titles", () => {
    expect(idName("val:area")).toBe("area");
    expect(idName("val:<+>")).toBe("(<+>)");
    expect(idName("inst:Eq:TS")).toBe("Eq TS");
    expect(idName("inst:Show:Wrap a")).toBe("Show Wrap a");
    expect(entryTitle(ref({ id: "class:Named", kind: "class" }))).toBe(
      "class Named",
    );
    expect(entryTitle(ref({ id: "val:area", kind: "method" }))).toBe(
      "method area",
    );
    expect(entryTitle(ref({ id: "val:sigF" }))).toBe("sigF");
    // A value with no signature: the name, from the id.
    expect(entryTitle(ref({ id: "val:g", code: [] }))).toBe("g");
  });

  it("flags of the fixture's moved, renamed and inferred entries", () => {
    const c = ready();
    const name = (r: string) => `M.${r}`;
    const of = (id: string) => {
      const e = c.entries.find((x) => x.head?.id === id);
      if (e === undefined) throw new Error(id);
      return entryFlags(e, name);
    };
    expect(of("val:movedSig")).toEqual([
      { kind: "text", text: "moved from M.MoveFrom" },
    ]);
    expect(of("val:newBody")).toEqual([
      { kind: "text", text: "renamed from oldBody" },
      { kind: "inferred", text: "inferred", tip: "Paired by similarity: 87%" },
    ]);
    expect(of("val:sdF")).toEqual([
      { kind: "text", text: "docs also changed" },
    ]);
  });

  it("follows a rename", () => {
    const e = entry({
      renamed: true,
      link: {
        kind: "follows",
        renames: [
          {
            base: { module: "A", id: "type:Foo" },
            head: { module: "A", id: "type:Bar" },
          },
        ],
      },
      base: ref({ id: "inst:Show:Foo" }),
    });
    expect(entryFlags(e, (r) => r).map((f) => f.text)).toEqual([
      "renamed from Show Foo",
      "follows Foo → Bar",
    ]);
  });

  it("a signature change with no marks gets a note by kind", () => {
    const e = entry({
      change: "signature",
      base: ref({ kind: "instance" }),
      head: ref({ kind: "instance" }),
    });
    expect(hasNoMarks(e)).toBe(true);
    expect(hasNoMarks({ ...e, head: ref({ marks: [0] }) })).toBe(false);
    expect(hasNoMarks({ ...e, change: "body" })).toBe(false);
    expect(noMarksNote("instance")).toMatch(/instance form or deriving/);
    expect(noMarksNote("value")).toMatch(/WARNING or DEPRECATED/);
  });

  it("marks are token objects", () => {
    const r = ref({
      code: [
        ["var", "f"],
        ["sp", " "],
        ["con", "Int"],
      ],
      marks: [2, 9],
    });
    const m = markSet(r);
    expect([...m]).toEqual([r.code?.[2]]);
  });

  it("copy location: path:first-last of the main side", () => {
    expect(entryLocation(entry())).toBe("src/A.hs:3-5");
    expect(
      entryLocation(
        entry({ head: null, base: ref({ path: "B.hs", lines: [7, 7] }) }),
      ),
    ).toBe("B.hs:7");
  });

  it("texts", () => {
    expect(pendingText(12, 40)).toBe("Loading changes… 12 of 40 modules");
    expect(summaryText(30, 19)).toBe("30 entries in 19 modules.");
    expect(summaryText(1, 1)).toBe("1 entry in 1 module.");
  });
});

describe("entry hash", () => {
  it("round-trips, @ in the ref and in the decl", () => {
    for (const [r, id] of [
      ["A", "val:f"],
      ["pkg@x:A", "val:@?="],
      ["A", "inst:Show:Maybe a"],
    ] as const) {
      expect(parseEntryHash(entryHash(r, id))).toEqual({ ref: r, id });
    }
    // As typed: a raw @ in the decl.
    expect(parseEntryHash("#A@val:@?=")).toEqual({ ref: "A", id: "val:@?=" });
    expect(parseEntryHash("#nothing")).toBeUndefined();
    expect(parseEntryHash("#@val:f")).toBeUndefined();
    expect(parseEntryHash("#A@%E0")).toBeUndefined();
  });

  it("an entry's own hash: its main side's ref and id", () => {
    expect(entryOwnHash(entry())).toBe("#A@val%3Af");
  });
});

describe("movements and split pairs (D-389)", () => {
  const inferred = entry({
    change: "body",
    renamed: true,
    link: { kind: "inferred", score: 87 },
    base: ref({ id: "val:old", lines: [3, 4], code: null }),
    head: ref({ id: "val:new", lines: [9, 10] }),
  });
  const follows = entry({
    change: "moved-or-renamed",
    renamed: true,
    link: {
      kind: "follows",
      renames: [
        {
          base: { module: "A", id: "val:old" },
          head: { module: "A", id: "val:new" },
        },
      ],
    },
    base: ref({ id: "inst:Show:Old", kind: "instance", lines: [20, 20] }),
    head: ref({ id: "inst:Show:New", kind: "instance", lines: [30, 30] }),
  });
  const plain = entry({ head: ref({ id: "val:g", lines: [5, 6] }) });
  const moved = entry({ moved: true, head: ref({ id: "val:m" }) });

  it("movements: moved, renamed, following a rename", () => {
    expect([inferred, follows, plain, moved].map(isMovement)).toEqual([
      true,
      true,
      false,
      true,
    ]);
  });

  it("only inferred pairs split", () => {
    expect([inferred, follows, plain].map(canSplit)).toEqual([
      true,
      false,
      false,
    ]);
  });

  it("a split pair and its followers become halves", () => {
    const key = entryKey(inferred);
    const out = splitEntries([plain, inferred, follows], new Set([key]));
    expect(out.map((e) => [e.change, mainRef(e)?.id])).toEqual([
      ["body", "val:g"],
      ["removed", "val:old"],
      ["added", "val:new"],
      ["removed", "inst:Show:Old"],
      ["added", "inst:Show:New"],
    ]);
    // The added half keeps the pair's key; both halves undo the pair.
    expect(entryKey(out[2]!)).toBe(key);
    expect(out[1]?.half?.pairs).toEqual([key]);
    expect(out[3]?.half?.pairs).toEqual([key]);
    expect(out[3]?.half?.pairKey).toBe(entryKey(follows));
    expect(entryFlags(out[1]!, (r) => r)).toEqual([
      { kind: "text", text: "was paired with new" },
    ]);
    // Not split: as they are.
    expect(splitEntries([inferred], new Set())).toEqual([inferred]);
  });

  it("halves sort into place: kind, line, id", () => {
    const late = entry({
      change: "added",
      link: null,
      base: null,
      head: ref({ id: "val:z", lines: [20, 20] }),
    });
    const type = entry({
      change: "added",
      link: null,
      base: null,
      head: ref({ id: "type:T", kind: "type", lines: [40, 40] }),
    });
    const out = splitEntries(
      [type, late, inferred],
      new Set([entryKey(inferred)]),
    );
    const g = groupEntries(out, [], () => 0);
    const added = g.groups.find((x) => x.change === "added");
    expect(added?.modules[0]?.entries.map((e) => e.head?.id)).toEqual([
      "type:T",
      "val:new",
      "val:z",
    ]);
  });

  it("movements only: halves stay, notices of other entries go", () => {
    const halves = splitEntries([inferred], new Set([entryKey(inferred)]));
    const r = movementsOnly(
      [plain, moved, ...halves],
      [
        { kind: "shared-keys", modules: ["A"], id: "val:g", base: 2, head: 2 },
        { kind: "shared-keys", modules: ["A"], id: "val:m", base: 2, head: 2 },
        { kind: "renames-skipped", unitKind: "value", base: 9, head: 9 },
      ],
    );
    expect(r.entries.map((e) => mainRef(e)?.id)).toEqual([
      "val:m",
      "val:old",
      "val:new",
    ]);
    expect(
      r.notices.map((n) => (n.kind === "shared-keys" ? n.id : n.kind)),
    ).toEqual(["val:m", "renames-skipped"]);
    expect(filteredText(4, 30)).toBe("4 of 30 entries shown (movements only).");
  });
});

describe("entryLinks", () => {
  const diffLink = (
    side: string,
    path: string,
    at?: { side: string; line: number },
  ) => `/diff/${path}#${side}-L${at?.line ?? 0}`;
  const link = (e: ChangeEntry) => entryLinks(e, diffLink);
  it("a head entry: its first line on head", () => {
    expect(link(entry())).toEqual({
      docs: "/docs/head/A#val%3Af",
      source: "/src/head/src/A.hs#L3",
      diff: "/diff/src/A.hs#head-L3",
    });
  });
  it("a removed one: base", () => {
    const e = entry({ head: null, base: ref({ lines: [6, 7] }) });
    expect(link(e)).toEqual({
      docs: "/docs/base/A#val%3Af",
      source: "/src/base/src/A.hs#L6",
      diff: "/diff/src/A.hs#base-L6",
    });
  });
  it("a moved one: the head module", () => {
    const e = entry({ head: ref({ modules: ["B"], path: "src/B.hs" }) });
    expect(link(e)?.docs).toBe("/docs/head/B#val%3Af");
  });
  it("a split half: its own side", () => {
    const [removed, added] = splitEntries(
      [entry({ link: { kind: "inferred", score: 80 } })],
      new Set([entryKey(entry({ link: { kind: "inferred", score: 80 } }))]),
    );
    expect(link(removed!)?.source).toContain("/src/base/");
    expect(link(added!)?.source).toContain("/src/head/");
  });
  it("no diff for the file", () => {
    expect(entryLinks(entry(), () => undefined)?.diff).toBeUndefined();
  });
});

describe("entryCopyText", () => {
  const mod = (r: string) => `M.${r}`;
  it("a value, an operator, a method, a type", () => {
    expect(entryCopyText(entry(), mod)).toBe("M.A.f");
    const op = entry({ head: ref({ id: "val:<+>" }) });
    expect(entryCopyText(op, mod)).toBe("M.A.<+>");
    const m = entry({ head: ref({ id: "val:area", kind: "method" }) });
    expect(entryCopyText(m, mod)).toBe("M.A.area");
    const t = entry({ head: ref({ id: "type:T", kind: "type" }) });
    expect(entryCopyText(t, mod)).toBe("M.A.T");
  });
  it("an instance: its title", () => {
    const i = entry({ head: ref({ id: "inst:Eq:TS", kind: "instance" }) });
    expect(entryCopyText(i, mod)).toBe("instance Eq TS");
  });
});
