// What the reader did on the Changes view, kept in the history entry
// (D-389): open groups, entries with their diff shown, pairs shown as
// removed + added, and the entry (or Affected user, D-403) with focus.
// Back to the page gets it all again, Affected open too. Not saved
// anywhere else (G21).
import type { EntryChange } from "../api/changes";
import { entryChanges } from "../api/changes";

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
}

export const emptyUi: ChangesUi = {
  open: {},
  expanded: [],
  split: [],
  focus: undefined,
  user: undefined,
  affected: false,
};

const stateKey = "changesUi";

const strings = (v: unknown): string[] =>
  Array.isArray(v) ? v.filter((x): x is string => typeof x === "string") : [];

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
