// One order for every list of changed files (D-422): Home's list,
// Other changes and the ] walk agree, on generated change sets.
import { describe, expect, it } from "vitest";
import { rng } from "../../test/random";
import type { OtherChange } from "../api/changes";
import type { ChangedFile, DiffFiles, FileStatus } from "../api/diffFiles";
import { otherPath, sortOthers } from "../changes/otherOrder";
import { compareCodePoints, compareTreePaths } from "../files/tree";
import { diffOrder, filePlace, fileStep } from "./fileOrder";

// Tricky names: case, dots, underscore, accents, above U+FFFF.
const segments = [
  "a",
  "A",
  "a.b",
  "_",
  "é",
  "\u{1f600}",
  "b",
  "B",
  "z",
  "a.hs",
];

function randomPaths(next: () => number, n: number): string[] {
  const pick = <T>(xs: readonly T[]): T =>
    xs[Math.floor(next() * xs.length)] as T;
  const set = new Set<string>();
  for (let i = 0; i < n; i++) {
    const depth = 1 + Math.floor(next() * 4);
    const parts = Array.from({ length: depth }, () => pick(segments));
    set.add(parts.join("/"));
  }
  // A path can't be a file and a folder.
  const all = [...set];
  return all.filter((p) => !all.some((q) => q.startsWith(`${p}/`)));
}

function randomDiff(seed: number): DiffFiles {
  const next = rng(seed);
  const paths = randomPaths(next, 5 + Math.floor(next() * 60));
  const used = new Set(paths);
  const files: ChangedFile[] = paths.map((path, i) => {
    const r = next();
    const status: FileStatus =
      r < 0.25
        ? "added"
        : r < 0.5
          ? "modified"
          : r < 0.7
            ? "removed"
            : "renamed";
    let oldPath: string | null = null;
    if (status === "renamed") {
      oldPath = `old${i}/${path}`;
      while (used.has(oldPath)) oldPath += "x";
      used.add(oldPath);
    }
    return {
      path,
      oldPath,
      status,
      similarity: oldPath === null ? null : 90,
      note: null,
    };
  });
  // The answer's order: plain path order.
  files.sort((a, b) => compareCodePoints(a.path, b.path));
  return {
    generation: 1,
    base: { label: "b", commit: null },
    head: { label: "h", commit: null },
    files,
    outside: null,
    renameLimitHit: false,
    truncated: false,
  };
}

// A subset of the files as the server lists them: module items, then
// settings, then file items.
function randomOthers(seed: number, files: readonly ChangedFile[]) {
  const next = rng(seed);
  const modules: OtherChange[] = [];
  const fileItems: OtherChange[] = [];
  for (const f of files) {
    if (next() < 0.5) continue;
    const r = next();
    if (r < 0.25) {
      fileItems.push({
        kind: "file",
        status: f.status,
        path: f.path,
        oldPath: f.oldPath,
      });
    } else if (r < 0.5) {
      modules.push({
        kind: "too-slow",
        basePath: f.oldPath ?? f.path,
        headPath: f.path,
      } as OtherChange);
    } else if (r < 0.75) {
      modules.push({
        kind: "outside",
        basePath: f.oldPath ?? f.path,
        headPath: f.path,
        areas: [],
      } as unknown as OtherChange);
    } else if (f.status === "removed") {
      modules.push({
        kind: "not-parsed",
        on: "base",
        basePath: f.path,
        headPath: null,
      } as OtherChange);
    } else {
      // Only the base path is known (a rename's old path).
      modules.push({
        kind: "not-parsed",
        on: "base",
        basePath: f.oldPath ?? f.path,
        headPath: null,
      } as OtherChange);
    }
  }
  const settings = [1, 2].map((count): OtherChange => ({
    kind: "settings",
    package: "p",
    component: "lib",
    count,
  }));
  return [...modules, ...settings, ...fileItems];
}

const seeds = Array.from({ length: 60 }, (_, i) => i + 1);

// Walks with ] or [ from start, at most n+1 steps: a wrong order fails
// the check, it can't hang.
function walkFrom(
  paths: readonly string[],
  start: string | undefined,
  dir: 1 | -1,
): string[] {
  const out: string[] = [];
  let at = start;
  while (at !== undefined && out.length <= paths.length) {
    out.push(at);
    const s = fileStep(paths, at, dir, (p) => p);
    at = typeof s === "string" ? undefined : s.href;
  }
  return out;
}

describe.each(seeds)("order, seed %i", (seed) => {
  const diff = randomDiff(seed);
  const o = diffOrder(diff);
  // An independent sort of the same paths.
  const want = diff.files.map((f) => f.path).sort(compareTreePaths);

  it("Home's list is the ] walk, every file once", () => {
    expect(o.files.map((f) => f.path)).toEqual(want);
    expect(walkFrom(o.paths, o.paths[0], 1)).toEqual(want);
  });

  it("[ from the last file is the reverse", () => {
    expect(walkFrom(o.paths, o.paths.at(-1), -1)).toEqual([...want].reverse());
  });

  it("from a rename's base path, ] goes on after the head's place", () => {
    const renames = diff.files.filter((f) => f.oldPath !== null);
    for (const f of renames) {
      const base = f.oldPath ?? "";
      const key = o.heads.get(base) ?? base;
      const s = fileStep(o.paths, key, 1, (p) => p);
      const next = want[want.indexOf(f.path) + 1];
      expect(typeof s === "string" ? undefined : s.href).toBe(next);
    }
  });

  it("Other changes: a subsequence of Home's order, settings last", () => {
    const others = sortOthers(randomOthers(seed, diff.files), o.heads);
    const keys = others.flatMap((x) => {
      const p = otherPath(x);
      return p === undefined ? [] : [o.heads.get(p) ?? p];
    });
    let from = 0;
    for (const k of keys) {
      const i = want.indexOf(k, from);
      expect(i).toBeGreaterThanOrEqual(from);
      from = i;
    }
    const nSettings = others.filter((x) => x.kind === "settings").length;
    expect(nSettings).toBe(2);
    expect(others.slice(-nSettings).every((x) => x.kind === "settings")).toBe(
      true,
    );
  });

  it("the place of the i-th file is i+1 of n", () => {
    want.forEach((p, i) => {
      expect(filePlace(o.paths, p)).toEqual({ at: i + 1, total: want.length });
    });
  });
});

describe("a name that is a file on one side and a folder on the other", () => {
  const file = (path: string, status: FileStatus): ChangedFile => ({
    path,
    oldPath: null,
    status,
    similarity: null,
    note: null,
  });
  const diff: DiffFiles = {
    generation: 1,
    base: { label: "b", commit: null },
    head: { label: "h", commit: null },
    // The answer's order: "a" before "a/b".
    files: [file("a", "removed"), file("a/b", "added"), file("c", "added")],
    outside: null,
    renameLimitHit: false,
    truncated: false,
  };

  it("the folder first; Home and the ] walk agree", () => {
    const o = diffOrder(diff);
    expect(o.paths).toEqual(["a/b", "a", "c"]);
    expect(walkFrom(o.paths, o.paths[0], 1)).toEqual(o.paths);
    expect(walkFrom(o.paths, o.paths.at(-1), -1)).toEqual(
      [...o.paths].reverse(),
    );
  });
});
