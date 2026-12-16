import { describe, expect, it } from "vitest";
import { rng } from "../../test/random";
import type { ModuleChange, ModuleEntry, ModuleTree } from "../api/modules";
import { compareModuleNames, namePrefixes } from "./names";
import { buildNameTree, type NameNode, type NameTree } from "./nameTree";
import { indexRefs } from "./store";
import {
  changedModules,
  type ComponentView,
  type ModuleView,
  unionModules,
} from "./union";

function mod(name: string, change: ModuleChange | null = null): ModuleEntry {
  return {
    name,
    id: `p:lib:${name}`,
    ref: name,
    role: "exposed",
    source: { kind: "module", path: `src/${name}.hs` },
    change,
    settingsChanged: false,
  };
}

function tree(modules: ModuleEntry[]): ModuleTree {
  return {
    generation: 1,
    notices: [],
    packages: [
      {
        name: "p",
        version: "1",
        cabalFile: "p/p.cabal",
        components: [{ name: "lib", buildable: true, modules }],
      },
    ],
    broken: [],
    other: [],
    warnings: [],
  };
}

// The lib of head, with base's ghosts.
function view(head: ModuleEntry[], base?: ModuleEntry[]): ModuleView {
  return unionModules(
    tree(head),
    base === undefined ? undefined : tree(base),
    "head",
  );
}

function lib(v: ModuleView): ComponentView {
  const c = v.packages[0]?.components[0];
  if (c === undefined) throw new Error("no lib");
  return c;
}

const names = (...ns: string[]): NameTree =>
  buildNameTree(lib(view(ns.map((n) => mod(n)))));

// A row as text: label, "*" for a module, "+n" when n changed under
// it, then its rows.
type Shape = string | [string, Shape[]];
function shape(rows: NameNode[]): Shape[] {
  return rows.map((r) => {
    const head =
      r.label +
      (r.item === undefined ? "" : "*") +
      (r.changed > 0 ? `+${r.changed}` : "");
    return r.children.length === 0 ? head : [head, shape(r.children)];
  });
}

// Every module row, top down.
function walk(rows: NameNode[]): string[] {
  return rows.flatMap((r) => [
    ...(r.item === undefined ? [] : [r.item.entry.name]),
    ...walk(r.children),
  ]);
}

describe("compareModuleNames", () => {
  it("part by part, a name before the names under it", () => {
    const sorted = ["A.B'", "A.B.C", "A.BC", "A.B", "A", "B", "A.B.C.D"].sort(
      compareModuleNames,
    );
    expect(sorted).toEqual([
      "A",
      "A.B",
      "A.B.C",
      "A.B.C.D",
      "A.B'",
      "A.BC",
      "B",
    ]);
  });

  it("code points in a part; equal names are 0", () => {
    expect(compareModuleNames("A.Z", "A.a")).toBeLessThan(0);
    expect(compareModuleNames("A.\u{1F600}", "A.�")).toBeGreaterThan(0);
    expect(compareModuleNames("A.B", "A.B")).toBe(0);
  });

  it("namePrefixes", () => {
    expect(namePrefixes("A.B.C")).toEqual(["A", "A.B"]);
    expect(namePrefixes("Main")).toEqual([]);
    expect(namePrefixes("A..B")).toEqual(["A", "A."]);
  });
});

describe("buildNameTree", () => {
  it("groups by the dots; a shared prefix goes on the component row", () => {
    const t = names(
      "HaskellReviewer.Core.Parser",
      "HaskellReviewer.Core.Resolve",
      "HaskellReviewer.App",
    );
    expect(t.lead).toBe("HaskellReviewer");
    expect(shape(t.rows)).toEqual(["App*", ["Core", ["Parser*", "Resolve*"]]]);
    expect(t.rows[1]?.name).toBe("HaskellReviewer.Core");
  });

  it("a part with one thing under it is one row", () => {
    const t = names("A.X", "B.C.D.E", "B.C.D.F", "Legacy.PathMap");
    expect(t.lead).toBeUndefined();
    expect(shape(t.rows)).toEqual([
      "A.X*",
      ["B.C.D", ["E*", "F*"]],
      "Legacy.PathMap*",
    ]);
    expect(t.rows[1]?.name).toBe("B.C.D");
    expect(t.rows[2]?.name).toBe("Legacy.PathMap");
  });

  it("a module that is a prefix: one row with its modules under it", () => {
    const t = names("M", "M.Core.Parser", "M.Core.Parser.Lex", "M.Core.X");
    expect(t.lead).toBeUndefined();
    expect(shape(t.rows)).toEqual([
      ["M*", [["Core", [["Parser*", ["Lex*"]], "X*"]]]],
    ]);
  });

  it("a chain stops at a module", () => {
    const t = names("Z", "A.B", "A.B.C.D");
    expect(shape(t.rows)).toEqual([["A.B*", ["C.D*"]], "Z*"]);
  });

  it("lead: never a module; a single module keeps its last part", () => {
    expect(names("Main").lead).toBeUndefined();
    expect(shape(names("Main").rows)).toEqual(["Main*"]);
    const one = names("A.B.C");
    expect(one.lead).toBe("A.B");
    expect(shape(one.rows)).toEqual(["C*"]);
    expect(one.rows[0]?.name).toBe("A.B.C");
    // A module at the shared prefix stops the fold.
    const m = names("A", "A.B", "A.C");
    expect(m.lead).toBeUndefined();
    expect(shape(m.rows)).toEqual([["A*", ["B*", "C*"]]]);
    expect(names("A.B", "A.B.C", "A.B.D").lead).toBe("A");
  });

  it("ghosts are in folders and in the joins; changed counts", () => {
    const v = view(
      [mod("P.Keep"), mod("P.Mod", "modified"), mod("Q.R.S")],
      [mod("P.Keep"), mod("Q.R.Gone", "removed"), mod("Q.R.S")],
    );
    const t = buildNameTree(lib(v));
    expect(t.lead).toBeUndefined();
    expect(shape(t.rows)).toEqual([
      ["P+1", ["Keep*", "Mod*"]],
      ["Q.R+1", ["Gone*", "S*"]],
    ]);
    expect(t.changed).toBe(2);
    expect(t.rows[1]?.children[0]?.item?.ghostOn).toBe("base");
  });

  it("a chain of ghosts only is one row too", () => {
    const v = view([mod("A.X")], [mod("A.X"), mod("A.Old.Deep.M", "removed")]);
    expect(shape(buildNameTree(lib(v)).rows)).toEqual(["Old.Deep.M*", "X*"]);
    expect(buildNameTree(lib(v)).lead).toBe("A");
  });

  it("same name twice: a row each, the last has the modules under it", () => {
    const real = mod("A.B");
    const ghost = { ...mod("A.B", "removed"), id: "q:lib:A.B" };
    const v = view([real, mod("A.B.C"), mod("Z")], [ghost]);
    const t = buildNameTree(lib(v));
    expect(shape(t.rows)).toEqual(["A.B*", ["A.B*", ["C*"]], "Z*"]);
    expect(t.rows[0]?.item?.ghostOn).toBeUndefined();
    expect(t.rows[1]?.item?.ghostOn).toBe("base");
  });

  it("empty parts", () => {
    const t = names("A..B", "A.C", "X");
    expect(walk(t.rows)).toEqual(["A..B", "A.C", "X"]);
    expect(shape(t.rows)).toEqual([["A", [".B*", "C*"]], "X*"]);
  });

  it("the filter never changes the shape: made from all modules", () => {
    const v = view([mod("A.B.C", "modified"), mod("A.B.D"), mod("Z")]);
    const t = buildNameTree(lib(v));
    expect(shape(t.rows)).toEqual([["A.B+1", ["C*", "D*"]], "Z*"]);
    // The filter keeps the groups above the changed module.
    const f = changedModules(v);
    expect([...f.groups].filter((k) => k.startsWith('["n"')).sort()).toEqual(
      [
        JSON.stringify(["n", "p/p.cabal", "lib", "A"]),
        JSON.stringify(["n", "p/p.cabal", "lib", "A.B"]),
      ].sort(),
    );
  });

  it("order: the tree top down is the sorted list, each module once", () => {
    const next = rng(7);
    const parts = ["A", "B", "B'", "Ab", "a", "C", ""];
    for (let round = 0; round < 50; round++) {
      const ns = new Set<string>();
      const n = 1 + Math.floor(next() * 30);
      for (let i = 0; i < n; i++) {
        const depth = 1 + Math.floor(next() * 4);
        const ps: string[] = [];
        for (let d = 0; d < depth; d++) {
          ps.push(parts[Math.floor(next() * parts.length)] ?? "A");
        }
        ns.add(ps.join("."));
      }
      const list = [...ns];
      const t = names(...list);
      expect(walk(t.rows)).toEqual([...list].sort(compareModuleNames));
      expect(
        lib(view(list.map((x) => mod(x)))).modules.map((m) => m.entry.name),
      ).toEqual(walk(t.rows));
    }
  });
});

// 10,000 modules: the work behind the sidebar stays linear. Takes
// ~100 ms here; quadratic work took seconds.
describe("10,000 modules", () => {
  it("view, filter, index and name tree in time", () => {
    const next = rng(42);
    const words = ["Core", "Data", "Types", "Internal", "Server", "Api"];
    const ns = new Set<string>();
    while (ns.size < 10000) {
      const depth = 2 + Math.floor(next() * 4);
      const ps = ["Acme"];
      for (let i = 1; i < depth; i++) {
        const w = words[Math.floor(next() * words.length)] ?? "X";
        ps.push(i === depth - 1 ? `${w}${Math.floor(next() * 50)}` : w);
      }
      ns.add(ps.join("."));
    }
    const all = [...ns];
    const head = tree(
      all
        .slice(0, 9800)
        .map((n, i) => mod(n, i % 10 === 0 ? "modified" : null)),
    );
    const base = tree(all.map((n, i) => mod(n, i >= 9800 ? "removed" : null)));
    const start = performance.now();
    const v = unionModules(head, base, "head");
    const f = changedModules(v);
    const refs = indexRefs(head);
    const t = buildNameTree(lib(v));
    expect(performance.now() - start).toBeLessThan(2000);
    expect(walk(t.rows)).toHaveLength(10000);
    expect(f.count).toBe(980 + 200);
    // By ref and by id.
    expect(refs.size).toBe(19600);
  });
});
