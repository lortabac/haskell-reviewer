import { describe, expect, it } from "vitest";
import { type ChangeEntry, decodeChanges } from "../api/changes";
import { changesFixture } from "../../test/changes";
import { entryAtLine, changesTarget, otherTarget } from "./landing";
import { otherKey, otherPlaces } from "./otherStops";
import type { ChangesState } from "./store";
import { changesTexts } from "./words";

function ready(): Extract<ChangesState, { kind: "ready" }> {
  const c = decodeChanges(changesFixture("semantic"));
  if (c.kind !== "ready") throw new Error("not ready");
  return { kind: "ready", value: c };
}

const id = (e: ChangeEntry | undefined) => (e?.head ?? e?.base)?.id;

describe("entryAtLine", () => {
  const es = ready().value.entries;
  it("a line of the head, docs lines too", () => {
    expect(id(entryAtLine(es, "head", "sem/src/Sig.hs", 4))).toBe("val:sigF");
    expect(id(entryAtLine(es, "head", "sem/src/Docs.hs", 3))).toBe("val:docsF");
  });
  it("a removed one is on base", () => {
    expect(id(entryAtLine(es, "base", "sem/src/Removed.hs", 6))).toBe(
      "val:removedT",
    );
    expect(entryAtLine(es, "head", "sem/src/Removed.hs", 6)).toBeUndefined();
  });
  it("a moved one: the base path finds the head entry", () => {
    const e = entryAtLine(es, "base", "sem/src/MoveFrom.hs", 9);
    expect(e?.head?.modules).toEqual(["MoveTo"]);
    expect(id(e)).toBe("val:movedSig");
  });
  it("the smallest span wins, a method over its class", () => {
    const one = (
      id: string,
      lines: [number, number],
      kind: "class" | "method",
    ) =>
      ({
        ...es[0]!,
        head: { ...es[0]!.head!, path: "P.hs", id, kind, lines },
      }) as ChangeEntry;
    const list = [
      one("class:C", [3, 9], "class"),
      one("val:m", [5, 5], "method"),
    ];
    expect(id(entryAtLine(list, "head", "P.hs", 5))).toBe("val:m");
    expect(id(entryAtLine(list, "head", "P.hs", 4))).toBe("class:C");
  });
  it("a tie: the first", () => {
    const a = {
      ...es[0]!,
      head: { ...es[0]!.head!, path: "P.hs", id: "val:a", lines: [2, 3] },
    };
    const b = { ...a, head: { ...a.head, id: "val:b" } };
    expect(id(entryAtLine([a, b] as ChangeEntry[], "head", "P.hs", 2))).toBe(
      "val:a",
    );
  });
  it("outside every entry, or another path: none", () => {
    expect(entryAtLine(es, "head", "sem/src/Sig.hs", 1)).toBeUndefined();
    expect(entryAtLine(es, "head", "sem/src/Sig.hs", 40)).toBeUndefined();
    expect(entryAtLine(es, "head", "nope.hs", 3)).toBeUndefined();
  });
});

describe("changesTarget", () => {
  it("the entry's hash", () => {
    expect(changesTarget(ready(), "head", "sem/src/Sig.hs", 3)).toEqual({
      href: "/changes#Sig@val%3AsigF",
    });
  });
  it("no entry: the top, with words", () => {
    expect(changesTarget(ready(), "head", "sem/src/Sig.hs", 1)).toEqual({
      href: "/changes",
      words: changesTexts.noChangeHere,
    });
  });
  it("no answer yet: the top, no words", () => {
    expect(
      changesTarget({ kind: "pending", ready: 1, total: 3 }, "head", "a.hs", 1),
    ).toEqual({ href: "/changes" });
    expect(changesTarget({ kind: "loading" }, "head", "a.hs", 1)).toEqual({
      href: "/changes",
    });
  });
});

describe("the file's line in Other changes (D-429)", () => {
  const st = ready();
  it("each side's path; a file only on the other side: none", () => {
    expect(otherTarget(st, "head", "notes.txt")).toEqual({
      href: "/changes#file:notes.txt",
    });
    expect(otherTarget(st, "base", "notes.txt")).toBeUndefined();
    expect(otherTarget(st, "base", "old.txt")?.href).toBe(
      "/changes#file:old.txt",
    );
    expect(otherTarget(st, "head", "sem/src/Sig.hs")).toBeUndefined();
    expect(otherTarget({ kind: "loading" }, "head", "notes.txt")).toBe(
      undefined,
    );
  });
  it("no entry at the line: that line; words if the file has code", () => {
    expect(changesTarget(st, "head", "sem/src/Splice.hs", 1)).toEqual({
      href: "/changes#file:sem%2Fsrc%2FSplice.hs",
      words: changesTexts.noChangeHere,
    });
    expect(changesTarget(st, "head", "sem/src/Broken.hs", 3)).toEqual({
      href: "/changes#file:sem%2Fsrc%2FBroken.hs",
    });
  });
  it("no cursor: a file with code may have entries, none", () => {
    expect(otherTarget(st, "head", "sem/src/Splice.hs")).toBeUndefined();
    expect(otherTarget(st, "head", "sem/src/Splice.hs", true)?.words).toBe(
      changesTexts.noChangeHere,
    );
  });
  it("a rename: each side's path, one line", () => {
    const o = {
      kind: "file",
      status: "renamed",
      path: "b.txt",
      oldPath: "a.txt",
    } as const;
    const s = { ...st, value: { ...st.value, others: [o] } };
    const href = "/changes#file:b.txt";
    expect(otherTarget(s, "base", "a.txt")).toEqual({ href });
    expect(otherTarget(s, "head", "b.txt")).toEqual({ href });
    expect(otherTarget(s, "head", "a.txt")).toBeUndefined();
  });
  it("a module that changed component: two lines, each its side", () => {
    const f = { kind: "file", path: "src/R.hs", oldPath: null } as const;
    const gone = { ...f, status: "removed" } as const;
    const added = { ...f, status: "added" } as const;
    expect(otherKey(gone)).not.toBe(otherKey(added));
    const ref = () => "R";
    expect(otherPlaces(gone, ref).source?.href).toBe("/src/base/src/R.hs");
    expect(otherPlaces(added, ref).source?.href).toBe("/src/head/src/R.hs");
    expect(otherPlaces(added, ref).docs?.href).toBe("/docs/head/R");
  });
  it("one key per line", () => {
    const keys = st.value.others.map(otherKey);
    expect(new Set(keys).size).toBe(keys.length);
  });
});
