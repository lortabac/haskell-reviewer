// Heads in lines on the Changes view (D-418). The wire's head is a
// flat token list with no line breaks: cut it where ormolu would, for
// data, newtype and class heads. Pure; any other shape gives undefined
// and the page keeps the flowed head.
import type { Code } from "../api/code";
import { closes, depths, notSyntax } from "../docs/signature";

// A line of a head: code[from..to), spaces trimmed. indent in ch.
export interface HeadLine {
  indent: number;
  from: number;
  to: number;
}

// What we know of each token before cutting.
interface Info {
  code: Code;
  // Bracket depth before each token.
  before: number[];
  // Syntax: not a space, string, comment, pragma, macro, nor a word
  // inside a pragma.
  syntax: boolean[];
  // The first token of a pragma ({-# ...).
  pragOpen: boolean[];
}

function info(code: Code): Info | undefined {
  const after = depths(code);
  const before = code.map((_, i) => (i === 0 ? 0 : (after[i - 1] ?? 0)));
  const syntax: boolean[] = [];
  const pragOpen: boolean[] = [];
  let inPrag = false;
  for (let i = 0; i < code.length; i++) {
    const [cls, text] = code[i]!;
    const d = before[i]!;
    if (cls === "prag" && text.startsWith("{-#")) {
      inPrag = true;
      pragOpen.push(true);
    } else pragOpen.push(false);
    syntax.push(cls !== "sp" && !notSyntax.has(cls) && !inPrag);
    if (cls === "prag" && text.endsWith("#-}")) inPrag = false;
    // A close at depth 0: depths stops at 0, so it doesn't balance.
    if (cls === "pun" && d === 0 && closes.has(text)) return undefined;
    if (cls === "mac" && d === 0) return undefined;
  }
  if ((after[after.length - 1] ?? 0) !== 0) return undefined;
  return { code, before, syntax, pragOpen };
}

const isKw = (c: Code, i: number, ...ws: string[]) =>
  c[i]?.[0] === "kw" && ws.includes(c[i][1]);
const isPun = (c: Code, i: number, w: string) =>
  c[i]?.[0] === "pun" && c[i][1] === w;
const isFixity = (c: Code, i: number) =>
  c[i]?.[0] === "kw" && /^infix[lr]?$/.test(c[i][1]);

function prevSyntax(n: Info, i: number): number {
  let k = i - 1;
  while (k >= 0 && !n.syntax[k]) k--;
  return k;
}

function nextSyntax(n: Info, i: number): number {
  let k = i + 1;
  while (k < n.code.length && !n.syntax[k]) k++;
  return k;
}

// A keyword that starts a declaration: data, newtype, class, type,
// infix*. Not as the second word (type data, data instance) or after
// deriving (deriving newtype).
function declStart(n: Info, i: number): boolean {
  if (!n.syntax[i] || n.before[i] !== 0) return false;
  if (
    !isKw(n.code, i, "data", "newtype", "class", "type") &&
    !isFixity(n.code, i)
  )
    return false;
  return !isKw(n.code, prevSyntax(n, i), "type", "data", "deriving");
}

// The main keyword (data, newtype, class; type of type data), if the
// head is one we lay out.
function mainStart(n: Info): number | undefined {
  for (let i = 0; i < n.code.length; i++) {
    if (!declStart(n, i)) continue;
    if (isKw(n.code, i, "data", "newtype", "class")) return i;
    if (isKw(n.code, i, "type") && isKw(n.code, nextSyntax(n, i), "data"))
      return i;
  }
  return undefined;
}

// Several constructors: a top-level | after the main keyword, before
// deriving or a GADT's where.
function several(n: Info, main: number): boolean {
  if (isKw(n.code, main, "class")) return false;
  for (let i = main + 1; i < n.code.length; i++) {
    if (!n.syntax[i] || n.before[i] !== 0) continue;
    if (isKw(n.code, i, "deriving", "where")) return false;
    if (i > main && declStart(n, i)) return false;
    if (isPun(n.code, i, "|")) return true;
  }
  return false;
}

// Several constructors: on either side of a change, so both are cut
// alike.
export function hasSeveralCons(code: Code): boolean {
  const n = info(code);
  const m = n === undefined ? undefined : mainStart(n);
  return n !== undefined && m !== undefined && several(n, m);
}

// The index of the } that closes the { at i, or -1.
function closing(n: Info, i: number): number {
  const d = n.before[i]!;
  for (let k = i + 1; k < n.code.length; k++) {
    if (n.syntax[k] && n.before[k] === d + 1 && isPun(n.code, k, "}")) return k;
  }
  return -1;
}

// The head in lines, or undefined: not a data, newtype or class head,
// or a shape we can't read. severalCons: from both sides of a change.
export function cutHead(
  code: Code,
  severalCons?: boolean,
): HeadLine[] | undefined {
  if (code.length === 0) return undefined;
  const n = info(code);
  if (n === undefined) return undefined;
  const main = mainStart(n);
  if (main === undefined || !declStart(n, nextSyntax(n, -1))) return undefined;
  const isClass = isKw(code, main, "class");
  const many = severalCons ?? several(n, main);
  // Where lines start: token index -> indent.
  const cuts = new Map<number, number>();
  const cut = (i: number, indent: number) => {
    if (!cuts.has(i)) cuts.set(i, indent);
  };
  // pre: before the main keyword; data, gadt, class: its body;
  // after: a line after it (role, fixity).
  type Mode = "pre" | "data" | "gadt" | "class" | "after";
  let mode: Mode = "pre";
  let seenEq = false;
  // The constructor's indent.
  let ci = 0;
  let i = 0;
  while (i < code.length) {
    const top = n.before[i] === 0;
    // A pragma in a class body: MINIMAL and such.
    if (mode === "class" && top && n.pragOpen[i]) {
      cut(i, 2);
      i++;
      continue;
    }
    if (!n.syntax[i] || !top) {
      i++;
      continue;
    }
    if (i === main) {
      if (i > 0) cut(i, 0);
      mode = isClass ? "pre" : "data";
      i++;
      continue;
    }
    if (mode === "class") {
      // Method fixities are never in the head (Units.hs): a fixity, or
      // the class's own kind signature, comes after the body.
      if (isFixity(code, i) || classKindSig(n, i, main)) {
        cut(i, 0);
        mode = "after";
        i++;
        continue;
      }
      if (
        isKw(code, i, "type", "data", "default") &&
        !isKw(code, prevSyntax(n, i), "type", "data")
      )
        cut(i, 2);
      i++;
      continue;
    }
    if (declStart(n, i)) {
      // Before the main one: a kind signature or such. After: a role
      // or fixity line. A second main keyword: not ours.
      if (
        mode !== "pre" &&
        mode !== "after" &&
        isKw(code, i, "data", "newtype", "class")
      )
        return undefined;
      if (i > 0) cut(i, 0);
      if (i > main) mode = "after";
      i++;
      continue;
    }
    if (mode === "pre") {
      // The class's where: its body starts.
      if (isClass && i > main && isKw(code, i, "where")) mode = "class";
      i++;
      continue;
    }
    if (mode === "after") {
      i++;
      continue;
    }
    // data or gadt.
    if (isKw(code, i, "deriving")) {
      cut(i, 2);
      i++;
      continue;
    }
    if (mode === "data") {
      if (isKw(code, i, "where") && !seenEq) {
        mode = "gadt";
        ci = 2;
        i++;
        continue;
      }
      if (isPun(code, i, "=") && !seenEq) {
        seenEq = true;
        if (many) {
          cut(i, 2);
          ci = 2;
        }
        i++;
        continue;
      }
      if (isPun(code, i, "|") && many) {
        cut(i, 2);
        i++;
        continue;
      }
    }
    if (mode === "gadt" && isPun(code, i, "::")) {
      const s = gadtNames(n, i);
      if (s === undefined) return undefined;
      cut(s, 2);
      i++;
      continue;
    }
    if (isPun(code, i, "{")) {
      const p = prevSyntax(n, i);
      const afterName =
        code[p]?.[0] === "con" || (mode === "gadt" && isPun(code, p, "::"));
      if (afterName) {
        const end = closing(n, i);
        if (end === -1) return undefined;
        record(n, i, end, ci, cut);
        i = end + 1;
        continue;
      }
    }
    i++;
  }
  return lines(code, cuts);
}

// The names a class head gives: after its context (=>), before its
// fundeps (|) or where.
function classNames(n: Info, main: number): Set<string> {
  const c = n.code;
  let from = main + 1;
  let to = c.length;
  for (let k = main + 1; k < c.length; k++) {
    if (!n.syntax[k] || n.before[k] !== 0) continue;
    if (isPun(c, k, "=>")) from = k + 1;
    if (isPun(c, k, "|") || isKw(c, k, "where")) {
      to = k;
      break;
    }
  }
  const out = new Set<string>();
  for (let k = from; k < to; k++) {
    const cls = c[k]?.[0];
    if (cls === "con" || cls === "conop" || cls === "op") out.add(c[k]![1]);
  }
  return out;
}

// A class's own kind signature after its body: "type C :: K", not an
// associated type, family or default (type F a :: K names F).
function classKindSig(n: Info, i: number, main: number): boolean {
  const c = n.code;
  if (!isKw(c, i, "type") || isKw(c, prevSyntax(n, i), "type", "data"))
    return false;
  const next = nextSyntax(n, i);
  if (isKw(c, next, "family", "instance")) return false;
  const names = classNames(n, main);
  let named = false;
  for (let k = next; k < c.length; k++) {
    if (!n.syntax[k]) continue;
    if (n.before[k] === 0 && isPun(c, k, "::")) return named;
    if (n.before[k] === 0 && (isPun(c, k, "=") || c[k]?.[0] === "kw"))
      return false;
    if (names.has(c[k]![1])) named = true;
  }
  return false;
}

// The start of a GADT line: the names before its ::, as A, B or (:+).
function gadtNames(n: Info, colons: number): number | undefined {
  const c = n.code;
  let start: number | undefined;
  let k = prevSyntax(n, colons);
  for (;;) {
    if (c[k]?.[0] === "con") start = k;
    else if (
      isPun(c, k, ")") &&
      c[prevSyntax(n, k)]?.[0] === "conop" &&
      isPun(c, prevSyntax(n, prevSyntax(n, k)), "(")
    )
      start = prevSyntax(n, prevSyntax(n, k));
    else return start;
    const before = prevSyntax(n, start);
    if (!isPun(c, before, ",")) return start;
    k = prevSyntax(n, before);
  }
}

// A record's braces: { on a line, a field a line (cut after a , once a
// :: came), } on a line. One field stays inline.
function record(
  n: Info,
  open: number,
  end: number,
  ci: number,
  cut: (i: number, indent: number) => void,
): void {
  const inner = n.before[open]! + 1;
  const after: number[] = [];
  let colons = false;
  for (let k = open + 1; k < end; k++) {
    if (!n.syntax[k] || n.before[k] !== inner) continue;
    if (isPun(n.code, k, "::")) colons = true;
    else if (isPun(n.code, k, ",") && colons) {
      after.push(k + 1);
      colons = false;
    }
  }
  if (after.length === 0) return;
  cut(open, ci + 2);
  for (const k of after) cut(k, ci + 4);
  cut(end, ci + 2);
}

function lines(code: Code, cuts: Map<number, number>): HeadLine[] {
  const starts = [...cuts.keys()].sort((a, b) => a - b);
  const out: HeadLine[] = [];
  const push = (from: number, to: number, indent: number) => {
    while (from < to && code[from]?.[0] === "sp") from++;
    while (to > from && code[to - 1]?.[0] === "sp") to--;
    if (from < to) out.push({ indent, from, to });
  };
  let from = 0;
  let indent = 0;
  for (const s of starts) {
    push(from, s, indent);
    from = s;
    indent = cuts.get(s)!;
  }
  push(from, code.length, indent);
  return out;
}

// Each line has a marked token.
export function markedLines(
  lines: HeadLine[],
  marks: ReadonlySet<number>,
): boolean[] {
  return lines.map((l) => {
    for (let k = l.from; k < l.to; k++) if (marks.has(k)) return true;
    return false;
  });
}

// A comma the diff slid: a line whose only mark is its last ",", then a
// line all marked but its last ",". Mark that last "," instead, so the
// first line is the same as the other side's (a field added or removed
// in the middle).
export function slideCommas(
  code: Code,
  lines: HeadLine[],
  marks: ReadonlySet<number>,
): Set<number> {
  const out = new Set(marks);
  const toks = (l: HeadLine) => {
    const r: number[] = [];
    for (let k = l.from; k < l.to; k++) if (code[k]?.[0] !== "sp") r.push(k);
    return r;
  };
  for (let x = 0; x + 1 < lines.length; x++) {
    const a = toks(lines[x]!);
    const b = toks(lines[x + 1]!);
    const lastA = a[a.length - 1];
    const lastB = b[b.length - 1];
    if (lastA === undefined || lastB === undefined || b.length < 2) continue;
    if (!isPun(code, lastA, ",") || !isPun(code, lastB, ",")) continue;
    if (!out.has(lastA) || out.has(lastB)) continue;
    if (a.slice(0, -1).some((k) => out.has(k))) continue;
    if (!b.slice(0, -1).every((k) => out.has(k))) continue;
    out.delete(lastA);
    out.add(lastB);
  }
  return out;
}

// One side of a signature change, in lines.
export interface SideLines {
  code: Code;
  lines: HeadLine[];
  marks: ReadonlySet<number>;
}

// A row of the mini diff: a line the same on both sides (head's), or
// one side's changed line.
export interface HeadRow {
  kind: "same" | "before" | "after";
  line: HeadLine;
}

// Both sides as rows: same lines once, changed ones in blocks, − then +
// (D-389). The unmarked tokens are equal and in order on both sides
// (D-385), so a line's place is its count of unmarked tokens: no diff
// here. Lines cut differently on each side (a record on one side
// only) just come out as blocks. Undefined if the sides don't agree on
// the unmarked tokens (a server bug).
export function pairRows(
  base: SideLines,
  head: SideLines,
): HeadRow[] | undefined {
  const b = ordinals(base);
  const h = ordinals(head);
  if (b.total !== h.total) return undefined;
  const bm = markedLines(base.lines, base.marks);
  const hm = markedLines(head.lines, head.marks);
  const out: HeadRow[] = [];
  let block: { before: HeadRow[]; after: HeadRow[] } = {
    before: [],
    after: [],
  };
  const flush = () => {
    out.push(...block.before, ...block.after);
    block = { before: [], after: [] };
  };
  let i = 0;
  let j = 0;
  const nb = base.lines.length;
  const nh = head.lines.length;
  while (i < nb || j < nh) {
    if (
      i < nb &&
      j < nh &&
      !bm[i] &&
      !hm[j] &&
      b.start[i] === h.start[j] &&
      b.text[i] === h.text[j]
    ) {
      flush();
      out.push({ kind: "same", line: head.lines[j]! });
      i++;
      j++;
    } else if (j === nh || (i < nb && b.end[i]! <= h.end[j]!)) {
      block.before.push({ kind: "before", line: base.lines[i++]! });
    } else {
      block.after.push({ kind: "after", line: head.lines[j++]! });
    }
  }
  flush();
  return out;
}

// Per line: unmarked tokens before it and up to its end, and its text.
function ordinals(s: SideLines) {
  const start: number[] = [];
  const end: number[] = [];
  const text: string[] = [];
  let n = 0;
  let at = 0;
  const count = (to: number) => {
    for (; at < to; at++) {
      if (s.code[at]?.[0] !== "sp" && !s.marks.has(at)) n++;
    }
  };
  for (const l of s.lines) {
    count(l.from);
    start.push(n);
    count(l.to);
    end.push(n);
    text.push(
      s.code
        .slice(l.from, l.to)
        .filter((t) => t[0] !== "sp")
        .map((t) => t[1])
        .join(" "),
    );
  }
  count(s.code.length);
  return { start, end, text, total: n };
}

// The line with the main keyword (data, newtype, class), if any.
export function mainLine(code: Code, lines: HeadLine[]): HeadLine | undefined {
  const n = info(code);
  const m = n === undefined ? undefined : mainStart(n);
  return m === undefined
    ? undefined
    : lines.find((l) => l.from <= m && m < l.to);
}

// A run of rows left out: "⋯ n lines".
export interface Elided {
  kind: "elided";
  // Its place among the runs, to open it.
  id: number;
  rows: HeadRow[];
}

// The rows to show: every changed row, one row of context each side,
// row 0 and the declaration line (main: after a kind signature, it
// isn't row 0). Hidden runs of 2 or more become one Elided; a run of 1
// is shown, it takes the same room.
export function excerpt(
  rows: HeadRow[],
  main?: HeadLine,
): (HeadRow | Elided)[] {
  const keep = rows.map((r, x) => x === 0 || r.line === main);
  rows.forEach((r, x) => {
    if (r.kind === "same") return;
    for (const y of [x - 1, x, x + 1])
      if (y >= 0 && y < rows.length) keep[y] = true;
  });
  const out: (HeadRow | Elided)[] = [];
  let run: HeadRow[] = [];
  let id = 0;
  const flush = () => {
    if (run.length === 1) out.push(run[0]!);
    else if (run.length > 1) out.push({ kind: "elided", id: id++, rows: run });
    run = [];
  };
  rows.forEach((r, x) => {
    if (keep[x]) {
      flush();
      out.push(r);
    } else run.push(r);
  });
  flush();
  return out;
}

// A long head with nothing marked: more than 15 lines show 12.
export const capOver = 15;
export const capTo = 12;

export function capLines(lines: HeadLine[]): {
  shown: HeadLine[];
  hidden: number;
} {
  return lines.length > capOver
    ? { shown: lines.slice(0, capTo), hidden: lines.length - capTo }
    : { shown: lines, hidden: 0 };
}
