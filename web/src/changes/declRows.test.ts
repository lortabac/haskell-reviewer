import { describe, expect, it } from "vitest";
import { type DeclAnswer, decodeDeclAnswer } from "../api/changes";
import { fixture } from "../../test/fixtures";
import { declTable } from "./declRows";

type Ready = Extract<DeclAnswer, { kind: "ready" }>;

function ready(name: string): Ready {
  const a = decodeDeclAnswer(fixture(name));
  if (a.kind !== "ready") throw new Error("not ready");
  return a;
}

const code = (line: number, text: string, marks: [number, number][] = []) =>
  ({ kind: "code", line, text, marks }) as const;

describe("declTable", () => {
  it("rows from the runs, elisions, marks on changed rows only", () => {
    const t = declTable(ready("changes-decl"));
    if (t.kind !== "rows") throw new Error(t.kind);
    expect(
      t.rows.map((r) =>
        r.kind === "code"
          ? [r.op, r.base, r.head, r.text, r.marks]
          : [r.op, "elided", r.base, r.head],
      ),
    ).toEqual([
      ["delete", 1, null, "f :: Int", [[6, 9]]],
      ["insert", null, 1, "f :: Integer", [[6, 13]]],
      ["equal", "elided", 1, 2],
      ["equal", 3, 4, "f = 1", []],
    ]);
  });

  it("a half: its own side, all removed or added, no marks", () => {
    const t = declTable(ready("changes-decl"), "base");
    if (t.kind !== "rows") throw new Error(t.kind);
    expect(
      t.rows.map((r) => [r.op, r.kind === "code" ? r.marks : null]),
    ).toEqual([
      ["delete", []],
      ["delete", null],
      ["delete", []],
    ]);
  });

  it("too slow, no lines, too many rows: the file diff", () => {
    expect(declTable(ready("changes-decl-too-slow"))).toEqual({
      kind: "too-slow",
    });
    const a = ready("changes-decl-added");
    expect(
      declTable({
        ...a,
        head: { path: "B.hs", lines: [] },
        diff: { kind: "lines", runs: [] },
      }),
    ).toEqual({ kind: "too-slow" });
    const lines = Array.from({ length: 401 }, (_, i) => code(i + 1, "x"));
    expect(
      declTable({
        ...a,
        head: { path: "B.hs", lines },
        diff: { kind: "lines", runs: [["insert", 401]] },
      }),
    ).toEqual({ kind: "too-long", rows: 401 });
  });

  it("runs that don't fit: a mismatch", () => {
    const a = ready("changes-decl-added");
    expect(
      declTable({ ...a, diff: { kind: "lines", runs: [["insert", 5]] } }),
    ).toEqual({ kind: "mismatch" });
  });
});
