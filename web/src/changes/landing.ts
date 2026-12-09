// Where 3 goes from docs, source and diff (SPEC §4.6): the entry whose
// lines hold the line. Pure.
import type { ChangeEntry } from "../api/changes";
import { type ViewTarget, changesPath } from "../keys/KeysProvider";
import { entryOwnHash, type MainSide } from "./entries";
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

// The Changes view at that line's entry. No answer yet: its top. No
// entry: its top, with words.
export function changesTarget(
  state: ChangesState,
  side: MainSide,
  path: string,
  line: number,
): ViewTarget {
  if (state.kind !== "ready") return { href: changesPath };
  const e = entryAtLine(state.value.entries, side, path, line);
  const hash = e === undefined ? undefined : entryOwnHash(e);
  return hash === undefined
    ? { href: changesPath, words: changesTexts.noChangeHere }
    : { href: changesPath + hash };
}
