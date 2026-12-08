// The rows of an entry's diff table, from the api/changes/decl answer
// (D-389). Pure.
import type { ColRange, DeclAnswer, DeclLine } from "../api/changes";
import { countsMatch, deleteRow, insertRow, rowsOf } from "../diff/rows";
import type { MainSide } from "./entries";

// More lines than this on a side, or rows in the table: a link to the
// file diff instead (D-389).
export const maxDeclLines = 400;

export type RowOp = "equal" | "delete" | "insert";

export type DeclRow =
  | {
      kind: "code";
      op: RowOp;
      // Line numbers on each side; null: not on that side.
      base: number | null;
      head: number | null;
      // The text, and where its highlighting is: head's for an equal
      // row.
      text: string;
      side: MainSide;
      line: number;
      marks: ColRange[];
    }
  | {
      kind: "elided";
      op: RowOp;
      // Lines left out on each side; null: not on that side.
      base: number | null;
      head: number | null;
    };

type Ready = Extract<DeclAnswer, { kind: "ready" }>;

export type DeclTable =
  | { kind: "rows"; rows: DeclRow[] }
  // Runs that don't fit the lines.
  | { kind: "mismatch" }
  // Too slow or nothing: the file diff.
  | { kind: "too-slow" }
  // More rows than maxDeclLines: the file diff.
  | { kind: "too-long"; rows: number };

function rowOf(
  op: RowOp,
  b: DeclLine | undefined,
  h: DeclLine | undefined,
): DeclRow {
  const one = h ?? b;
  if (one === undefined || one.kind === "elided") {
    const count = (l: DeclLine | undefined) =>
      l?.kind === "elided" ? l.count : null;
    return { kind: "elided", op, base: count(b), head: count(h) };
  }
  const side: MainSide = h !== undefined ? "head" : "base";
  const num = (l: DeclLine | undefined) => (l?.kind === "code" ? l.line : null);
  return {
    kind: "code",
    op,
    base: num(b),
    head: num(h),
    text: one.text,
    side,
    line: one.line,
    // Marks only on changed rows.
    marks: op === "equal" ? [] : one.marks,
  };
}

// only: a split half shows its own side, all removed or added.
export function declTable(a: Ready, only?: MainSide): DeclTable {
  const base = a.base?.lines ?? [];
  const head = a.head?.lines ?? [];
  let rows: DeclRow[];
  if (only === "base") {
    rows = base.map((l) => ({ ...rowOf("delete", l, undefined), marks: [] }));
  } else if (only === "head") {
    rows = head.map((l) => ({ ...rowOf("insert", undefined, l), marks: [] }));
  } else {
    if (a.diff.kind === "too-slow") return { kind: "too-slow" };
    const r = rowsOf(a.diff.runs);
    if (!countsMatch(r, base.length, head.length)) return { kind: "mismatch" };
    rows = [];
    for (let i = 0; i < r.count; i++) {
      const k = r.kind[i];
      const b = k === insertRow ? undefined : base[(r.base[i] ?? 1) - 1];
      const h = k === deleteRow ? undefined : head[(r.head[i] ?? 1) - 1];
      const op: RowOp =
        k === insertRow ? "insert" : k === deleteRow ? "delete" : "equal";
      rows.push(rowOf(op, b, h));
    }
  }
  if (rows.length === 0) return { kind: "too-slow" };
  if (rows.length > maxDeclLines) {
    return { kind: "too-long", rows: rows.length };
  }
  return { kind: "rows", rows };
}

// A ref's line count, docs included.
export function lineCount(lines: [number, number]): number {
  return lines[1] - lines[0] + 1;
}
