// The outline popup's list (source/OutlineButton.tsx, D-420): where it
// opens and the type-ahead.
import type { OutlineEntry } from "../api/source";
import { declAtLine } from "../keys/outline";

// Letters typed this close together are one word.
export const typeAheadDelay = 500;

// The entry around the line, else the first one.
export function currentEntry(
  entries: readonly OutlineEntry[],
  line: number | undefined,
): number {
  if (line === undefined) return 0;
  const e = declAtLine(entries, line);
  return e === undefined ? 0 : Math.max(0, entries.indexOf(e));
}

// The typed word after one more key: the key alone after a pause.
export function typed(
  word: string,
  last: number,
  key: string,
  now: number,
): string {
  return now - last > typeAheadDelay ? key : word + key;
}

// The entry the typed word jumps to, from the one at `from`. One
// letter, or the same letter again: the next entry with it, round the
// end. More letters: the first from `from` on that starts with them.
// Undefined: none.
export function typeAhead(
  labels: readonly string[],
  from: number,
  word: string,
): number | undefined {
  const w = word.toLowerCase();
  if (w === "" || labels.length === 0) return undefined;
  const cs = [...w];
  const same = cs.every((c) => c === cs[0]);
  const want = same ? cs[0]! : w;
  const start = same ? from + 1 : from;
  for (let i = 0; i < labels.length; i++) {
    const k = (((start + i) % labels.length) + labels.length) % labels.length;
    if (labels[k]!.toLowerCase().startsWith(want)) return k;
  }
  return undefined;
}
