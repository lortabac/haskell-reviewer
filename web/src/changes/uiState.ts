// What the reader did on the Changes view, kept in the history entry
// (D-389): open groups, entries with their diff shown, pairs shown as
// removed + added, the entry (or Affected user, D-403) with focus, and
// where 3 came from (D-428). Back to the page gets it all again,
// Affected open too. Not saved anywhere else (G21).
import type { EntryChange } from "../api/changes";
import { entryChanges } from "../api/changes";

// A place in another view: a router path and its state.
export interface Place {
  href: string;
  state?: unknown;
}

// The page 3 was pressed on (D-428): its place in each view it has.
export interface CameFrom {
  // The entry 3 went to, as a hash. "": none, the top.
  hash: string;
  docs?: Place;
  source?: Place;
  diff?: Place;
}

export interface ChangesUi {
  // Groups the reader opened or closed.
  open: Partial<Record<EntryChange, boolean>>;
  // Entry keys (entryKey) with their diff open, and open instance
  // bundles (Bundle.key, D-405).
  expanded: string[];
  split: string[];
  // The entry with focus when we left.
  focus: string | undefined;
  // The Affected user whose link we followed (ShownUser.key, D-403).
  user: string | undefined;
  // Affected (not modified) open: Back opens it and asks again.
  affected: boolean;
  // The last entry that had focus: 1, 2 and 4 follow it (D-428).
  last: string | undefined;
  // Undefined: not by 3, or from a page with no views (Home).
  from: CameFrom | undefined;
}

export const emptyUi: ChangesUi = {
  open: {},
  expanded: [],
  split: [],
  focus: undefined,
  user: undefined,
  affected: false,
  last: undefined,
  from: undefined,
};

const stateKey = "changesUi";

const strings = (v: unknown): string[] =>
  Array.isArray(v) ? v.filter((x): x is string => typeof x === "string") : [];

// Copied: the router's state may be a proxy, which history can't take.
function readPlace(v: unknown): Place | undefined {
  if (typeof v !== "object" || v === null) return undefined;
  const { href, state } = v as Record<string, unknown>;
  if (typeof href !== "string") return undefined;
  return state === undefined
    ? { href }
    : { href, state: JSON.parse(JSON.stringify(state)) as unknown };
}

function readFrom(v: unknown): CameFrom | undefined {
  if (typeof v !== "object" || v === null) return undefined;
  const o = v as Record<string, unknown>;
  if (typeof o.hash !== "string") return undefined;
  const from: CameFrom = { hash: o.hash };
  for (const to of ["docs", "source", "diff"] as const) {
    const p = readPlace(o[to]);
    if (p !== undefined) from[to] = p;
  }
  return from;
}

// The ui in a history state (the router's location.state), if any.
// Anything odd is dropped.
export function readUi(state: unknown): ChangesUi | undefined {
  if (typeof state !== "object" || state === null) return undefined;
  const v = (state as Record<string, unknown>)[stateKey];
  if (typeof v !== "object" || v === null) return undefined;
  const o = v as Record<string, unknown>;
  const open: Partial<Record<EntryChange, boolean>> = {};
  if (typeof o.open === "object" && o.open !== null) {
    const raw = o.open as Record<string, unknown>;
    for (const c of entryChanges) {
      const b = raw[c];
      if (typeof b === "boolean") open[c] = b;
    }
  }
  return {
    open,
    expanded: strings(o.expanded),
    split: strings(o.split),
    focus: typeof o.focus === "string" ? o.focus : undefined,
    user: typeof o.user === "string" ? o.user : undefined,
    affected: o.affected === true,
    last: typeof o.last === "string" ? o.last : undefined,
    from: readFrom(o.from),
  };
}

// A state to navigate with: the ui in it.
export function uiState(ui: ChangesUi): Record<string, unknown> {
  return { [stateKey]: ui };
}

// Put the ui in the current history entry, keeping what else is there.
// Native: the router would render again (and it reads the state on
// popstate anyway).
// A failed write (a browser's rate limit, SecurityError) only loses
// what Back would restore.
export function writeUi(ui: ChangesUi): void {
  const h = window.history;
  const old = (h.state as Record<string, unknown> | null) ?? {};
  try {
    h.replaceState({ ...old, [stateKey]: ui }, "");
  } catch {
    // Kept in memory: the page still has it.
  }
}

// The search without ?only=: the old Movements only filter (D-402).
// Undefined when there is none.
export function searchWithoutOnly(search: string): string | undefined {
  const q = new URLSearchParams(search);
  if (!q.has("only")) return undefined;
  q.delete("only");
  const s = q.toString();
  return s === "" ? "" : `?${s}`;
}
