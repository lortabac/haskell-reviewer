import { describe, expect, it } from "vitest";
import { decodeAffected } from "./affected";
import { DecodeError } from "./decode";

const use = {
  id: "val:sigF",
  module: "Sig",
  why: "signature",
  entry: { module: "Sig", id: "val:sigF" },
};

const user = {
  side: "head",
  modules: ["Callers"],
  path: "sem/src/Callers.hs",
  id: "val:useSig",
  kind: "value",
  lines: [9, 10],
  line: 10,
  guess: false,
  uses: [use],
};

const ready = {
  generation: 1,
  kind: "ready",
  partial: false,
  total: 1,
  users: [user],
};

describe("affected answer", () => {
  it("takes a ready one and a pending one", () => {
    expect(decodeAffected(ready)).toEqual(ready);
    const pending = { generation: 2, kind: "pending", ready: 1, total: 3 };
    expect(decodeAffected(pending)).toEqual(pending);
  });

  it("takes more users than shown, and a null path", () => {
    const a = { ...ready, total: 1067, users: [{ ...user, path: null }] };
    expect(decodeAffected(a)).toEqual(a);
  });

  it("bad values are errors", () => {
    const bad: unknown[] = [
      null,
      { ...ready, kind: "nope" },
      { ...ready, total: 0 },
      { ...ready, partial: "no" },
      { ...ready, users: [{ ...user, side: "tree" }] },
      { ...ready, users: [{ ...user, modules: [] }] },
      { ...ready, users: [{ ...user, uses: [] }] },
      { ...ready, users: [{ ...user, kind: "thing" }] },
      { ...ready, users: [{ ...user, lines: [1] }] },
      { ...ready, users: [{ ...user, line: 0 }] },
      { ...ready, users: [{ ...user, uses: [{ ...use, why: "body" }] }] },
      { ...ready, users: [{ ...user, uses: [{ ...use, entry: null }] }] },
      { generation: 1, kind: "pending", ready: 1 },
    ];
    for (const b of bad) expect(() => decodeAffected(b)).toThrow(DecodeError);
  });
});
