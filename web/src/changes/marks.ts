// Line marks of an entry's diff (D-389): the server says which
// columns differ (api/changes/decl); here the styled pieces are cut at
// those columns and the marked ones go in a <mark>.
import type { ColRange } from "../api/changes";
import { utf16Cols } from "../source/columns";
import type { StyledPiece } from "../source/display";
import { lineNodes } from "../source/paint";

export interface MarkedPiece extends StyledPiece {
  mark: boolean;
}

// The pieces of line cut at the marks (code point columns from 1, end
// exclusive, in order). A piece's text is as long as its slice of the
// line (control glyphs too), so offsets add up.
export function markPieces(
  line: string,
  ps: readonly StyledPiece[],
  marks: readonly ColRange[],
): MarkedPiece[] {
  if (marks.length === 0) return ps.map((p) => ({ ...p, mark: false }));
  // Ranges in UTF-16 offsets, cut to go up.
  const cps: number[] = [];
  let last = 1;
  for (const [a, b] of marks) {
    last = Math.max(last, a);
    cps.push(last);
    last = Math.max(last, b);
    cps.push(last);
  }
  const cols = utf16Cols(line, cps);
  // Cut points, and whether the text after each one is marked.
  const cuts: number[] = [];
  for (let k = 0; k + 1 < cols.length; k += 2) {
    const a = cols[k] ?? 0;
    const b = cols[k + 1] ?? a;
    if (b > a) cuts.push(a, b);
  }
  const out: MarkedPiece[] = [];
  let pos = 0;
  let c = 0;
  for (const p of ps) {
    const end = pos + p.text.length;
    let from = pos;
    while (from < end) {
      while (c < cuts.length && (cuts[c] ?? 0) <= from) c++;
      const to = Math.min(end, cuts[c] ?? end);
      // Inside a range when an odd number of cuts are at or before.
      out.push({
        ...p,
        text: p.text.slice(from - pos, to - pos),
        mark: c % 2 === 1,
      });
      from = to;
    }
    pos = end;
  }
  return out;
}

// The pieces as nodes: marked runs in <mark class="dd-mark">. No
// links (D-11). hover: whether a link word has a card; its pieces go
// in <span class="code-hover" data-link>, for the hover card (pointer
// only). A word cut by a mark gets a span on each side of the cut.
export function markedNodes(
  ps: readonly MarkedPiece[],
  hover?: (link: number) => boolean,
): Node[] {
  const out: Node[] = [];
  let i = 0;
  while (i < ps.length) {
    const m = ps[i]?.mark === true;
    let j = i;
    while (j < ps.length && (ps[j]?.mark === true) === m) j++;
    const nodes = hoverNodes(ps.slice(i, j), hover);
    if (m) {
      const el = document.createElement("mark");
      el.className = "dd-mark";
      el.append(...nodes);
      out.push(el);
    } else out.push(...nodes);
    i = j;
  }
  return out;
}

// Runs of the same link word with a card go in a span.
function hoverNodes(
  ps: readonly StyledPiece[],
  hover: ((link: number) => boolean) | undefined,
): Node[] {
  if (hover === undefined) return lineNodes(ps);
  const out: Node[] = [];
  const key = (p: StyledPiece | undefined) =>
    p !== undefined && p.link !== 0 && hover(p.link) ? p.link : 0;
  let i = 0;
  while (i < ps.length) {
    const k = key(ps[i]);
    let j = i;
    while (j < ps.length && key(ps[j]) === k) j++;
    const nodes = lineNodes(ps.slice(i, j));
    if (k === 0) out.push(...nodes);
    else {
      const el = document.createElement("span");
      el.className = "code-hover";
      el.dataset.link = String(k);
      el.append(...nodes);
      out.push(el);
    }
    i = j;
  }
  return out;
}
