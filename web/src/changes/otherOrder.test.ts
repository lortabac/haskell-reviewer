import { describe, expect, it } from "vitest";
import type { OtherChange } from "../api/changes";
import { otherPath, sortOthers } from "./otherOrder";

const file = (path: string, oldPath: string | null = null): OtherChange => ({
  kind: "file",
  status: oldPath === null ? "added" : "renamed",
  path,
  oldPath,
});
const settings: OtherChange = {
  kind: "settings",
  package: "p",
  component: "lib",
  count: 1,
};
const outside = (headPath: string): OtherChange =>
  ({
    kind: "outside",
    basePath: headPath,
    headPath,
    areas: [],
  }) as unknown as OtherChange;
const tooSlow = (headPath: string): OtherChange =>
  ({ kind: "too-slow", basePath: headPath, headPath }) as OtherChange;
const notParsed = (
  basePath: string | null,
  headPath: string | null,
): OtherChange =>
  ({ kind: "not-parsed", on: "head", basePath, headPath }) as OtherChange;

describe("otherPath", () => {
  it("the path an item is listed by", () => {
    expect(otherPath(file("a"))).toBe("a");
    expect(otherPath(outside("b"))).toBe("b");
    expect(otherPath(tooSlow("c"))).toBe("c");
    expect(otherPath(notParsed("x", "d"))).toBe("d");
    expect(otherPath(notParsed("x", null))).toBe("x");
    expect(otherPath(settings)).toBeUndefined();
  });
});

describe("sortOthers", () => {
  it("file tree order, settings last", () => {
    const got = sortOthers([
      settings,
      file("z.txt"),
      outside("src/b.hs"),
      tooSlow("src/a.hs"),
      notParsed(null, "lib/x.hs"),
    ]);
    expect(got.map((o) => otherPath(o))).toEqual([
      "lib/x.hs",
      "src/a.hs",
      "src/b.hs",
      "z.txt",
      undefined,
    ]);
  });

  it("a rename's base path takes its head path's place", () => {
    const items = [notParsed("old/A.hs", null), file("p/B.hs")];
    expect(sortOthers(items).map((o) => o.kind)).toEqual([
      "not-parsed",
      "file",
    ]);
    const heads = new Map([["old/A.hs", "zz/A.hs"]]);
    expect(sortOthers(items, heads).map((o) => o.kind)).toEqual([
      "file",
      "not-parsed",
    ]);
  });
});
