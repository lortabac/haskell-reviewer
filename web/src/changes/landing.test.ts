import { describe, expect, it } from "vitest";
import { type ChangeEntry, decodeChanges } from "../api/changes";
import { changesFixture } from "../../test/changes";
import { entryAtLine, changesTarget } from "./landing";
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
