// Where a diff line goes after a reload (D-356). Pure.
//
// Base is a fixed commit, so a base line stays. A head line is kept
// through base: mapLine (D-349) takes it to a base line, and we keep
// how far it is from that base line's own head line. In the new rows:
// that base line's head line plus the offset, clamped to head. No
// base line to go through (an added file): the same line, clamped.
// Head has no lines any more (the file was removed): that base line.
import type { DiffSessionSide } from "../sides";
import { clampLine } from "../source/keepLine";
import { mapLine } from "./mapLine";
import type { Rows } from "./rows";
import { lineOn, sideOfRow } from "./split";

export interface DiffPlace {
  side: DiffSessionSide;
  line: number;
  // Head only: the base line it goes through, and the offset.
  base?: { line: number; offset: number };
}

export function diffPlaceOf(
  rows: Rows,
  side: DiffSessionSide,
  line: number,
): DiffPlace {
  if (side === "base") return { side, line };
  const b = mapLine(rows, "head", line);
  if (b === undefined) return { side, line };
  const back = mapLine(rows, "base", b.line);
  if (back === undefined) return { side, line };
  return { side, line, base: { line: b.line, offset: line - back.line } };
}

export function diffLineOf(
  place: DiffPlace,
  rows: Rows,
): { side: DiffSessionSide; line: number } {
  if (place.side === "base") {
    return { side: "base", line: clampLine(place.line, rows.baseCount) };
  }
  const b = place.base;
  if (b === undefined) {
    return { side: "head", line: clampLine(place.line, rows.headCount) };
  }
  if (rows.headCount === 0) {
    return { side: "base", line: clampLine(b.line, rows.baseCount) };
  }
  const h = mapLine(rows, "base", b.line);
  const line = h === undefined ? place.line : h.line + b.offset;
  return { side: "head", line: clampLine(line, rows.headCount) };
}

// Both steps at once (the tests).
export function keepDiffLine(
  oldRows: Rows,
  newRows: Rows,
  side: DiffSessionSide,
  line: number,
): { side: DiffSessionSide; line: number } {
  return diffLineOf(diffPlaceOf(oldRows, side, line), newRows);
}

// A place read back from history state. Undefined: not one.
export function diffPlaceFrom(v: unknown): DiffPlace | undefined {
  if (typeof v !== "object" || v === null) return undefined;
  const { side, line, base } = v as Record<string, unknown>;
  if (side !== "base" && side !== "head") return undefined;
  if (typeof line !== "number" || !Number.isInteger(line)) return undefined;
  if (base === undefined) return { side, line };
  if (typeof base !== "object" || base === null) return undefined;
  const { line: bl, offset } = base as Record<string, unknown>;
  if (typeof bl !== "number" || typeof offset !== "number") return undefined;
  return { side, line, base: { line: bl, offset } };
}

// What a diff reload keeps (D-356, D-370): the cursor's place. bare:
// the page had no hash, so none after either. It carries the cursor's
// column and gap (no origin in history: a later F5 or Back lands as a
// fresh page) and top: the first row on screen then, and how many
// items (display lines; a gap is one) were on screen under it.
export interface Bare {
  col: number;
  gap?: true;
  top?: { place: DiffPlace; below: number };
}

export type DiffKeep = DiffPlace & { bare?: Bare };

// A row's place: its own side's line (unified: head on an equal row).
export function rowPlace(rows: Rows, row: number): DiffPlace {
  const side = sideOfRow(rows, row);
  return diffPlaceOf(rows, side, lineOn(rows, row, side));
}

// The unified row of a kept place in new rows, and its side.
export function diffRowOf(
  place: DiffPlace,
  rows: Rows,
): { row: number; side: DiffSessionSide } {
  const at = diffLineOf(place, rows);
  const map = at.side === "base" ? rows.baseRow : rows.headRow;
  return { row: map[at.line] ?? 0, side: at.side };
}

// A keep read back from history state. Undefined: not one.
export function diffKeepFrom(v: unknown): DiffKeep | undefined {
  const p = diffPlaceFrom(v);
  if (p === undefined) return undefined;
  const { bare } = v as Record<string, unknown>;
  if (typeof bare !== "object" || bare === null) return p;
  const { col, gap, top } = bare as Record<string, unknown>;
  const out: Bare = { col: typeof col === "number" && col >= 0 ? col : 0 };
  if (gap === true) out.gap = true;
  if (typeof top === "object" && top !== null) {
    const { place, below } = top as Record<string, unknown>;
    const tp = diffPlaceFrom(place);
    if (tp !== undefined && typeof below === "number" && below >= 0) {
      out.top = { place: tp, below };
    }
  }
  return { ...p, bare: out };
}
