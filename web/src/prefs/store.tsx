// The UI preferences (theme, exported only, sidebar view, single-key
// shortcuts, changed only, diff layout, sidebar hidden, sidebar
// width): kept in a
// signal each, changed optimistically, saved with api/prefs (D-197,
// D-203). Diff follows focus is only read: it comes from config.toml
// and is never saved (D-409). The first GET happens in main.tsx, before
// render (so the theme is right from the first paint); this provider
// only takes that value and keeps it in sync with the server from then
// on.
import {
  type Accessor,
  createContext,
  createEffect,
  createSignal,
  type JSX,
  onCleanup,
  onMount,
  type ParentProps,
  useContext,
} from "solid-js";
import { postJson } from "../api/client";
import {
  decodePrefs,
  type DiffLayout,
  type Prefs,
  type SidebarView,
  type Theme,
} from "../api/prefs";
import { applyTheme } from "./theme";

export interface PrefsApi {
  theme: Accessor<Theme>;
  setTheme: (t: Theme) => void;
  exportedOnly: Accessor<boolean>;
  setExportedOnly: (v: boolean) => void;
  sidebar: Accessor<SidebarView>;
  setSidebar: (v: SidebarView) => void;
  singleKeyShortcuts: Accessor<boolean>;
  setSingleKeyShortcuts: (v: boolean) => void;
  changedOnly: Accessor<boolean>;
  setChangedOnly: (v: boolean) => void;
  diffLayout: Accessor<DiffLayout>;
  setDiffLayout: (v: DiffLayout) => void;
  sidebarHidden: Accessor<boolean>;
  setSidebarHidden: (v: boolean) => void;
  // In rem (D-417).
  sidebarWidth: Accessor<number>;
  setSidebarWidth: (v: number) => void;
  diffFollowsFocus: Accessor<boolean>;
  // A save failed: a polite status for the header's live region. Clears
  // once every key's latest save has succeeded.
  status: Accessor<string | undefined>;
}

type Key = Exclude<keyof Prefs, "diffFollowsFocus">;
const keys: readonly Key[] = [
  "theme",
  "exportedOnly",
  "sidebar",
  "singleKeyShortcuts",
  "changedOnly",
  "diffLayout",
  "sidebarHidden",
  "sidebarWidth",
];

const PrefsContext = createContext<PrefsApi>();

export function PrefsProvider(
  props: ParentProps<{
    initial: Prefs;
    // main.tsx's own GET, not raced against the 500 ms fallback: when
    // it resolves, late (or the race's loser), it fills in whatever
    // keys the user hasn't touched since (C3).
    pending?: Promise<Prefs>;
  }>,
): JSX.Element {
  const [theme, setThemeSignal] = createSignal(props.initial.theme);
  const [exportedOnly, setExportedOnlySignal] = createSignal(
    props.initial.exportedOnly,
  );
  const [sidebar, setSidebarSignal] = createSignal(props.initial.sidebar);
  const [singleKeyShortcuts, setShortcutsSignal] = createSignal(
    props.initial.singleKeyShortcuts,
  );
  const [changedOnly, setChangedOnlySignal] = createSignal(
    props.initial.changedOnly,
  );
  const [diffLayout, setDiffLayoutSignal] = createSignal(
    props.initial.diffLayout,
  );
  const [sidebarHidden, setSidebarHiddenSignal] = createSignal(
    props.initial.sidebarHidden,
  );
  const [sidebarWidth, setSidebarWidthSignal] = createSignal(
    props.initial.sidebarWidth,
  );
  const [diffFollowsFocus, setDiffFollowsFocusSignal] = createSignal(
    props.initial.diffFollowsFocus,
  );
  const [status, setStatusSignal] = createSignal<string>();

  // main.tsx already set it once, before this mounts; this keeps it in
  // sync with every later change (and tests that mount the app alone).
  createEffect(() => applyTheme(document.documentElement, theme()));

  // A repeated identical message needs a real gap before it's set
  // again, or Chromium's accessibility tree sees no diff within the
  // same task and never re-announces it (round 2 review: a same-task
  // clear-then-set wasn't enough). Clear now; set (if there's still
  // something to say) a bit later. A newer call cancels a still-
  // pending one, so only the latest status ever lands.
  let statusTimer: ReturnType<typeof setTimeout> | undefined;
  const setStatus = (msg: string | undefined): void => {
    if (statusTimer !== undefined) clearTimeout(statusTimer);
    statusTimer = undefined;
    setStatusSignal(undefined);
    if (msg !== undefined) {
      statusTimer = setTimeout(() => {
        statusTimer = undefined;
        setStatusSignal(msg);
      }, 100);
    }
  };
  onCleanup(() => {
    if (statusTimer !== undefined) clearTimeout(statusTimer);
  });

  // A key touched by the user since mount: a late GET (pending, below)
  // must not override it.
  const touched: Record<Key, boolean> = {
    theme: false,
    exportedOnly: false,
    sidebar: false,
    singleKeyShortcuts: false,
    changedOnly: false,
    diffLayout: false,
    sidebarHidden: false,
    sidebarWidth: false,
  };
  // A plain promise, read once (not a reactive value): no effect
  // needed, but onMount gives eslint-plugin-solid the "one-time" scope
  // it expects for a prop read outside JSX.
  onMount(() => {
    void props.pending?.then((p) => {
      if (!touched.theme) setThemeSignal(p.theme);
      if (!touched.exportedOnly) setExportedOnlySignal(p.exportedOnly);
      if (!touched.sidebar) setSidebarSignal(p.sidebar);
      if (!touched.singleKeyShortcuts) setShortcutsSignal(p.singleKeyShortcuts);
      if (!touched.changedOnly) setChangedOnlySignal(p.changedOnly);
      if (!touched.diffLayout) setDiffLayoutSignal(p.diffLayout);
      if (!touched.sidebarHidden) setSidebarHiddenSignal(p.sidebarHidden);
      if (!touched.sidebarWidth) setSidebarWidthSignal(p.sidebarWidth);
      setDiffFollowsFocusSignal(p.diffFollowsFocus);
    });
  });

  // Only the latest outstanding save *of that key* may change that
  // key's failed flag: an earlier one's answer, arriving after a later
  // one for the same key already settled, says nothing new (C2). Each
  // key has its own counter, so a failed theme save can't be hidden by
  // an unrelated, later exportedOnly save succeeding (round 2 review).
  // The status shows while any key's latest save has failed, and
  // clears only once every key's latest save has succeeded.
  const latest: Record<Key, number> = {
    theme: 0,
    exportedOnly: 0,
    sidebar: 0,
    singleKeyShortcuts: 0,
    changedOnly: 0,
    diffLayout: 0,
    sidebarHidden: 0,
    sidebarWidth: 0,
  };
  const failed: Record<Key, boolean> = {
    theme: false,
    exportedOnly: false,
    sidebar: false,
    singleKeyShortcuts: false,
    changedOnly: false,
    diffLayout: false,
    sidebarHidden: false,
    sidebarWidth: false,
  };
  const updateStatus = (): void => {
    setStatus(
      keys.some((k) => failed[k])
        ? "Couldn't save this preference."
        : undefined,
    );
  };
  // Same-key POSTs can still reach the server out of order (two clicks
  // close together: Dark, then Light): accepted, not corrected for.
  // It's one process, one lock per store (Session.Prefs), on
  // localhost; the window is a few ms (D-200's Note [Saving
  // preferences]), and the client's own value is never touched by
  // either answer (C2) either way.
  const save = (key: Key, patch: Partial<Pick<Prefs, Key>>): void => {
    const mine = ++latest[key];
    // keepalive: a save right before a reload still gets there.
    postJson("/api/prefs", patch, decodePrefs, { keepalive: true }).then(
      (r) => {
        if (mine !== latest[key]) return;
        failed[key] = r.kind !== "ok";
        updateStatus();
      },
      () => {
        if (mine !== latest[key]) return;
        failed[key] = true;
        updateStatus();
      },
    );
  };

  // The value we chose is never replaced by a save's answer (C2): it
  // only reports whether the save worked, via status. A click that
  // doesn't change anything (the already-pressed theme button) is a
  // no-op: no touch, no save.
  const api: PrefsApi = {
    theme,
    setTheme: (t) => {
      if (t === theme()) return;
      touched.theme = true;
      setThemeSignal(t);
      save("theme", { theme: t });
    },
    exportedOnly,
    setExportedOnly: (v) => {
      if (v === exportedOnly()) return;
      touched.exportedOnly = true;
      setExportedOnlySignal(v);
      save("exportedOnly", { exportedOnly: v });
    },
    sidebar,
    setSidebar: (v) => {
      if (v === sidebar()) return;
      touched.sidebar = true;
      setSidebarSignal(v);
      save("sidebar", { sidebar: v });
    },
    singleKeyShortcuts,
    setSingleKeyShortcuts: (v) => {
      if (v === singleKeyShortcuts()) return;
      touched.singleKeyShortcuts = true;
      setShortcutsSignal(v);
      save("singleKeyShortcuts", { singleKeyShortcuts: v });
    },
    changedOnly,
    setChangedOnly: (v) => {
      if (v === changedOnly()) return;
      touched.changedOnly = true;
      setChangedOnlySignal(v);
      save("changedOnly", { changedOnly: v });
    },
    diffLayout,
    setDiffLayout: (v) => {
      if (v === diffLayout()) return;
      touched.diffLayout = true;
      setDiffLayoutSignal(v);
      save("diffLayout", { diffLayout: v });
    },
    sidebarHidden,
    setSidebarHidden: (v) => {
      if (v === sidebarHidden()) return;
      touched.sidebarHidden = true;
      setSidebarHiddenSignal(v);
      save("sidebarHidden", { sidebarHidden: v });
    },
    sidebarWidth,
    setSidebarWidth: (v) => {
      if (v === sidebarWidth()) return;
      touched.sidebarWidth = true;
      setSidebarWidthSignal(v);
      save("sidebarWidth", { sidebarWidth: v });
    },
    diffFollowsFocus,
    status,
  };
  return (
    <PrefsContext.Provider value={api}>{props.children}</PrefsContext.Provider>
  );
}

export function usePrefs(): PrefsApi {
  const p = useContext(PrefsContext);
  if (p === undefined) throw new Error("usePrefs: no PrefsProvider");
  return p;
}

// A save failure, announced politely in the header. Mounted (and kept
// in the DOM) at all times: only its text changes (C4), so the region
// is there before there is anything to say and a screen reader never
// misses an announcement. docs.css keeps it out of the header's gap
// while it's empty, without taking it out of the accessibility tree.
export function PrefsStatus(): JSX.Element {
  const prefs = usePrefs();
  return (
    <p class="prefs-status" aria-live="polite">
      {prefs.status() ?? ""}
    </p>
  );
}
