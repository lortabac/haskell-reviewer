import { describe, expect, it } from "vitest";
import {
  type ChangeEntry,
  type DeclRef,
  decodeChanges,
  entryChanges,
} from "../api/changes";
import type { ModuleOrder } from "../modules/order";
import { changesFixture } from "../../test/changes";
import {
  canSplit,
  entryFlags,
  entryCopyText,
  entryHash,
  entryLinks,
  entryKey,
  splitEntries,
  entryOwnHash,
  entryLocation,
  entryTitle,
  groupEntries,
  hasEntryDiff,
  hasNoMarks,
  idName,
  mainRef,
  markSet,
  moduleRank,
  initiallyOpen,
  instanceSubject,
  memberLabel,
  subjectChoices,
  parseEntryHash,
  headWords,
} from "./entries";
import { bundleTitle, noMarksNote, pendingText, summaryText } from "./words";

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

  it("open at first: all up to 500 but two; over it Signature (D-402)", () => {
    const open = (total: number) =>
      entryChanges.filter((c) => initiallyOpen(c, total));
    expect(open(500)).toEqual([
      "added",
      "removed",
      "signature",
      "body",
      "docs",
    ]);
    expect(open(501)).toEqual(["signature"]);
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
    expect(entryTitle(ref({ id: "inst:F:Int", kind: "faminst" }))).toBe(
      "type instance F Int",
    );
    expect(entryTitle(ref({ id: "inst:D:Int", kind: "datainst" }))).toBe(
      "data instance D Int",
    );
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

  it("no entry diff where the head shows it all (D-418)", () => {
    const sig = (kind: DeclRef["kind"], over: Partial<ChangeEntry> = {}) =>
      entry({
        change: "signature",
        base: ref({ kind }),
        head: ref({ kind, marks: [0] }),
        ...over,
      });
    for (const k of ["type", "class", "faminst", "datainst"] as const) {
      expect(hasEntryDiff(sig(k))).toBe(false);
      expect(hasEntryDiff(sig(k, { docsAlso: true }))).toBe(true);
      expect(hasEntryDiff(sig(k, { head: ref({ kind: k }) }))).toBe(true);
      expect(hasEntryDiff(sig(k, { change: "body" }))).toBe(true);
      expect(hasEntryDiff(sig(k, { change: "added", base: null }))).toBe(true);
    }
    for (const k of ["value", "method", "patsyn", "instance"] as const) {
      expect(hasEntryDiff(sig(k))).toBe(true);
    }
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

describe("split pairs (D-389)", () => {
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
    // A type and a data instance rank the same: by line.
    const fam = entry({
      change: "added",
      link: null,
      base: null,
      head: ref({ id: "inst:F:Int", kind: "faminst", lines: [30, 30] }),
    });
    const data = entry({
      change: "added",
      link: null,
      base: null,
      head: ref({ id: "inst:D:Int", kind: "datainst", lines: [25, 25] }),
    });
    const out = splitEntries(
      [type, fam, data, late, inferred],
      new Set([entryKey(inferred)]),
    );
    const g = groupEntries(out, [], () => 0);
    const added = g.groups.find((x) => x.change === "added");
    expect(added?.modules[0]?.entries.map((e) => e.head?.id)).toEqual([
      "type:T",
      "inst:D:Int",
      "inst:F:Int",
      "val:new",
      "val:z",
    ]);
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
    const d = entry({ head: ref({ id: "inst:D:Int", kind: "datainst" }) });
    expect(entryCopyText(d, mod)).toBe("data instance D Int");
  });
});

describe("instance bundles (D-405)", () => {
  const inst = (id: string) => ({ id, kind: "instance" as const });

  it("headWords splits at the top level only", () => {
    expect(headWords("Maybe a")).toEqual(["Maybe", "a"]);
    expect(headWords("a (State a)")).toEqual(["a", "(State a)"]);
    expect(headWords('"x y" T [a b]')).toEqual(['"x y"', "T", "[a b]"]);
    expect(headWords("")).toEqual([]);
  });

  it("instanceSubject over the key forms", () => {
    const cases: [string, string][] = [
      // One argument, as is.
      ["inst:Eq:T", "T"],
      ["inst:Eq:T a", "T"],
      ["inst:Show:Maybe Int", "Maybe"],
      ["inst:Functor:Either a", "Either"],
      // Several: each in argument position, the last one counts.
      ["inst:MonadState:a (State a)", "State"],
      ["inst:MonadReader:a (ReaderT a b)", "ReaderT"],
      ['inst:HasField:"x" T Int', "Int"],
      // Several, the first a type name: a guess, the first.
      ["inst:Convert:A B", "A"],
      // The class: a variable, a list, a tuple, an operator, a literal.
      ["inst:Num:a", "Num"],
      ["inst:Show:[a]", "Show"],
      ["inst:Show:(a, b)", "Show"],
      ["inst:C:b (Maybe a, b)", "C"],
      // A comma after a group is still at the top: a tuple.
      ["inst:C:a (T (Maybe a), b)", "C"],
      ["inst:C:a (T (a, b))", "T"],
      ["inst:Show:a -> b", "Show"],
      ["inst:Generic:a :+: b", "Generic"],
      ["inst:C:a (b :+: c)", "C"],
      ["inst:KnownNat:1", "KnownNat"],
      ["inst:C:a (->)", "C"],
      ["inst:C:'True", "C"],
      ["inst:C:", "C"],
    ];
    for (const [id, want] of cases) {
      expect(instanceSubject(inst(id)), id).toBe(want);
    }
    // A family instance: the family.
    expect(instanceSubject({ id: "inst:F:[a]", kind: "faminst" })).toBe("F");
    expect(instanceSubject({ id: "inst:F:T a", kind: "faminst" })).toBe("F");
    expect(instanceSubject({ id: "inst:D:Int", kind: "datainst" })).toBe("D");
    // Not an instance.
    expect(instanceSubject({ id: "type:T", kind: "type" })).toBeUndefined();
  });

  it("subjectChoices: two type names give both, the first first", () => {
    expect(subjectChoices(inst("inst:MonadReader:Env App"))).toEqual([
      "Env",
      "App",
    ]);
    expect(subjectChoices(inst("inst:MonadBase:IO (App a)"))).toEqual([
      "IO",
      "App",
    ]);
    expect(subjectChoices(inst("inst:Eq:T a"))).toEqual(["T"]);
    expect(subjectChoices(inst("inst:Eq:T"))).toEqual(["T"]);
    expect(subjectChoices(inst("inst:Num:a"))).toEqual(["Num"]);
  });

  it("a symbolic class: the class is its symbols, never empty", () => {
    expect(instanceSubject(inst("inst::<::f (f :+: g)"))).toBe(":<:");
    expect(instanceSubject(inst("inst:<::a b"))).toBe("<:");
    expect(instanceSubject(inst("inst:~~:T a"))).toBe("T");
    expect(idName("inst::<::f (f :+: g)")).toBe("(:<:) f (f :+: g)");
    expect(idName("inst:<::a b")).toBe("(<:) a b");
    expect(idName("inst:Eq:TS")).toBe("Eq TS");
    expect(memberLabel(inst("inst::<::f g"), ":<:")).toBe("(:<:) f g");
    expect(bundleTitle("instance", ":<:", 2)).toBe("instances of (:<:) (2)");
  });

  it("member labels: the class when the head is the subject on variables", () => {
    expect(memberLabel(inst("inst:Eq:T a b"), "T")).toBe("Eq");
    expect(memberLabel(inst("inst:Eq:T"), "T")).toBe("Eq");
    expect(memberLabel(inst("inst:ToJSON:T Int"), "T")).toBe("ToJSON T Int");
    expect(memberLabel(inst("inst:MonadState:a (State a)"), "State")).toBe(
      "MonadState a (State a)",
    );
    expect(memberLabel({ id: "inst:F:T a", kind: "faminst" }, "F")).toBe(
      "F T a",
    );
  });

  it("qualified keys (D-407): classes, operators, head types", () => {
    // A qualified class.
    expect(idName("inst:Data.OpenApi.ToSchema:T")).toBe(
      "Data.OpenApi.ToSchema T",
    );
    expect(instanceSubject(inst("inst:Data.OpenApi.ToSchema:T"))).toBe("T");
    expect(memberLabel(inst("inst:Data.OpenApi.ToSchema:T"), "T")).toBe(
      "Data.OpenApi.ToSchema",
    );
    // A qualified operator class.
    expect(idName("inst:Data.Comp.:<::f (f :+: g)")).toBe(
      "(Data.Comp.:<:) f (f :+: g)",
    );
    expect(instanceSubject(inst("inst:Data.Comp.:<::f g"))).toBe(
      "Data.Comp.:<:",
    );
    expect(memberLabel(inst("inst:M.:<::f g"), "M.:<:")).toBe("(M.:<:) f g");
    expect(bundleTitle("instance", "M.:<:", 2)).toBe(
      "instances of (M.:<:) (2)",
    );
    expect(idName("inst:M.~~:a b")).toBe("(M.~~) a b");
    // A qualified head type.
    expect(subjectChoices(inst("inst:Show:Data.Map.Map a b"))).toEqual([
      "Data.Map.Map",
    ]);
    expect(subjectChoices(inst("inst:C:a (Data.Map.Map a)"))).toEqual([
      "Data.Map.Map",
    ]);
    expect(subjectChoices(inst("inst:MonadReader:A.Env App"))).toEqual([
      "A.Env",
      "App",
    ]);
    expect(memberLabel(inst("inst:Eq:Data.Map.Map a b"), "Data.Map.Map")).toBe(
      "Eq",
    );
    // A qualified operator in the head: the class.
    expect(subjectChoices(inst("inst:Generic:a M.:+: b"))).toEqual(["Generic"]);
    expect(subjectChoices(inst("inst:C:(M.:+:) a"))).toEqual(["C"]);
    // A qualified family.
    expect(instanceSubject({ id: "inst:Fam.F:T a", kind: "faminst" })).toBe(
      "Fam.F",
    );
  });

  it("memberLabel of a data instance", () => {
    expect(memberLabel({ id: "inst:D:T a", kind: "datainst" }, "D")).toBe(
      "D T a",
    );
  });

  it("bundleTitle", () => {
    expect(bundleTitle("instance", "Foo", 3)).toBe("instances of Foo (3)");
    expect(bundleTitle("faminst", "F", 2)).toBe("type instances of F (2)");
    expect(bundleTitle("datainst", "D", 2)).toBe("data instances of D (2)");
  });

  const at = (id: string, line: number, kind: DeclRef["kind"] = "instance") =>
    ref({ id, kind, lines: [line, line] });
  const added = (r: DeclRef): ChangeEntry =>
    entry({ change: "added", link: null, base: null, head: r });
  const section = (es: ChangeEntry[]) => {
    const g = groupEntries(es, [], byRef);
    return g.groups[0]!.modules[0]!;
  };
  const shape = (es: ChangeEntry[]) =>
    section(es).items.map((it) =>
      it.kind === "entry"
        ? mainRef(it.entry)!.id
        : `${it.bundle.key} [${it.bundle.labels.join(", ")}]`,
    );

  it("bundles two or more, after the subject's own entry", () => {
    const es = [
      added(at("type:Foo", 1, "type")),
      added(at("type:Bar", 5, "type")),
      added(at("inst:Show:Bar", 9)),
      added(at("inst:Eq:Foo", 10)),
      added(at("inst:Show:Foo", 10)),
      added(at("inst:Eq:Baz", 12)),
      added(at("inst:Show:Baz", 14)),
      added(at("inst:Num:a", 20)),
    ];
    expect(shape(es)).toEqual([
      "type:Foo",
      "bundle:head A added instance Foo [Eq, Show]",
      "type:Bar",
      // One instance: a plain entry.
      "inst:Show:Bar",
      // No own entry here: at its first member's place.
      "bundle:head A added instance Baz [Eq, Show]",
      "inst:Num:a",
    ]);
    // Counts go by entries, bundled ones too.
    const g = groupEntries(es, [], byRef);
    expect(g.entries).toBe(8);
    expect(g.groups[0]!.modules[0]!.entries).toHaveLength(8);
  });

  it("two classes of one name bundle with their modules (D-407)", () => {
    const es = [
      added(at("type:User", 1, "type")),
      added(at("inst:Data.OpenApi.ToSchema:User", 3)),
      added(at("inst:ToSchema:User", 5)),
      added(at("inst:Generics.SOP.Generic:User", 7)),
    ];
    expect(shape(es)).toEqual([
      "type:User",
      "bundle:head A added instance User [Data.OpenApi.ToSchema, ToSchema, Generics.SOP.Generic]",
    ]);
  });

  it("family instances bundle by family, apart from instances", () => {
    const es = [
      added(at("type:F", 1, "type")),
      added(at("inst:F:Int", 3, "faminst")),
      added(at("inst:F:Bool", 4, "faminst")),
    ];
    expect(shape(es)).toEqual([
      "type:F",
      "bundle:head A added faminst F [F Int, F Bool]",
    ]);
  });

  it("data instances bundle by family, apart from type instances", () => {
    const es = [
      added(at("inst:F:Int", 3, "faminst")),
      added(at("inst:F:Bool", 4, "faminst")),
      added(at("inst:D:Int", 5, "datainst")),
      added(at("inst:D:Bool", 6, "datainst")),
    ];
    expect(shape(es)).toEqual([
      "bundle:head A added faminst F [F Int, F Bool]",
      "bundle:head A added datainst D [D Int, D Bool]",
    ]);
  });

  it("bundles in Added, Removed, Moved or renamed only and Formatting only", () => {
    const two = (change: ChangeEntry["change"]): ChangeEntry[] =>
      ["inst:Eq:T", "inst:Show:T"].map((id, i) =>
        entry({
          change,
          base: at(id, i + 1),
          head: at(id, i + 1),
          link: change === "removed" ? null : { kind: "by-key" },
          ...(change === "removed" ? { head: null } : {}),
          ...(change === "added" ? { base: null, link: null } : {}),
        }),
      );
    for (const c of entryChanges) {
      const items = section(two(c)).items;
      const bundled = ["added", "removed", "moved-or-renamed", "formatting"];
      expect(
        items.map((i) => i.kind),
        c,
      ).toEqual(bundled.includes(c) ? ["bundle"] : ["entry", "entry"]);
    }
    // Removed: keyed on base.
    expect(section(two("removed")).items[0]).toMatchObject({
      bundle: { key: "bundle:base A removed instance T" },
    });
  });

  it("a split half is never bundled", () => {
    const half = {
      ...added(at("inst:Eq:T", 1)),
      half: { pairKey: "k", pairs: ["k"], other: at("inst:Eq:U", 1) },
    };
    expect(shape([half, added(at("inst:Show:T", 2))])).toEqual([
      "inst:Eq:T",
      "inst:Show:T",
    ]);
  });

  it("the semantic fixture: one bundle per type in Bundle", () => {
    const c = ready();
    const g = groupEntries(c.entries, c.notices, byRef);
    const add = g.groups.find((x) => x.change === "added")!;
    const m = add.modules.find((x) => x.ref === "Bundle")!;
    expect(
      m.items.map((it) =>
        it.kind === "entry" ? mainRef(it.entry)!.id : it.bundle.subject,
      ),
    ).toEqual([
      "type:Fresh",
      "Fresh",
      "type:Env",
      "type:S",
      "type:App",
      "App",
      "Kept",
    ]);
  });

  it("mtl-style deriving: the type other instances are about wins", () => {
    expect(
      shape([
        added(at("inst:MonadReader:Env App", 3)),
        added(at("inst:Functor:App", 3)),
      ]),
    ).toEqual([
      "bundle:head A added instance App [MonadReader Env App, Functor]",
    ]);
    expect(
      shape([
        added(at("type:S", 1, "type")),
        added(at("type:App", 2, "type")),
        added(at("inst:MonadState:S App", 3)),
        added(at("inst:Functor:App", 3)),
      ]),
    ).toEqual([
      "type:S",
      "type:App",
      "bundle:head A added instance App [MonadState S App, Functor]",
    ]);
    // Only one has its own entry here: that one.
    expect(
      shape([
        added(at("type:App", 1, "type")),
        added(at("inst:MonadState:S App", 3)),
        added(at("inst:MonadReader:Env App", 3)),
      ]),
    ).toEqual([
      "type:App",
      "bundle:head A added instance App [MonadState S App, MonadReader Env App]",
    ]);
    // Neither: the first.
    expect(
      shape([added(at("inst:Convert:A B", 1)), added(at("inst:Show:A", 2))]),
    ).toEqual(["bundle:head A added instance A [Convert A B, Show]"]);
  });

  it("an empty class never makes a bundle", () => {
    expect(shape([added(at("inst::a", 1)), added(at("inst::b", 2))])).toEqual([
      "inst::a",
      "inst::b",
    ]);
  });
});
