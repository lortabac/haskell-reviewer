// Where 3 goes from a file's page (SPEC §4.6): the entry whose lines
// hold the line, else the file's line in Other changes. Pure.
import type { ChangeEntry } from "../api/changes";
import type { Side } from "../sides";
import { type ViewTarget, changesPath } from "../keys/KeysProvider";
import { entryOwnHash, type MainSide } from "./entries";
import { otherAt, otherHash } from "./otherStops";
import type { ChangesState } from "./store";
import { changesTexts } from "./words";

// The entry with the smallest span around the line, on that side and
// path. A tie: the first in the answer. Between declarations: none.
export function entryAtLine(
  entries: readonly ChangeEntry[],
  side: MainSide,
  path: string,
  line: number,
): ChangeEntry | undefined {
  let best: ChangeEntry | undefined;
  let span = Infinity;
  for (const e of entries) {
    const r = side === "head" ? e.head : e.base;
    if (r === null || r.path !== path) continue;
    const [a, b] = r.lines;
    if (line < a || line > b || b - a >= span) continue;
    best = e;
    span = b - a;
  }
  return best;
}

// The Changes view at the file's line in Other changes (D-429).
// Undefined: none, or no answer yet. noEntry: the place has no entry.
// Else (no cursor to tell by) a file that may have entries gives none.
export function otherTarget(
  state: ChangesState,
  side: Side,
  path: string,
  noEntry = false,
): ViewTarget | undefined {
  if (state.kind !== "ready" || side === "tree") return undefined;
  const o = otherAt(state.value.others, side, path);
  const hash = o === undefined ? undefined : otherHash(o);
  if (o === undefined || hash === undefined) return undefined;
  const href = changesPath + hash;
  if (o.kind !== "outside") return { href };
  return noEntry ? { href, words: changesTexts.noChangeHere } : undefined;
}

// The Changes view at that line's entry. No answer yet: its top. No
// entry: the file's line in Other changes, else the top, with words.
export function changesTarget(
  state: ChangesState,
  side: MainSide,
  path: string,
  line: number,
): ViewTarget {
  if (state.kind !== "ready") return { href: changesPath };
  const e = entryAtLine(state.value.entries, side, path, line);
  const hash = e === undefined ? undefined : entryOwnHash(e);
  if (hash !== undefined) return { href: changesPath + hash };
  return (
    otherTarget(state, side, path, true) ?? {
      href: changesPath,
      words: changesTexts.noChangeHere,
    }
  );
}
