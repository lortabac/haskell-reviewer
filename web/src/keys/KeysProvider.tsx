// Single-key shortcuts (SPEC §5.3, D-297): one dispatcher on document,
// the ? overlay, the view links of the header. Views add their own
// actions with useKeyActions and their Docs / Source links with
// useViewLinks; the latest one added wins.
import { useLocation, useNavigate, useResolvedPath } from "@solidjs/router";
import {
  type Accessor,
  createContext,
  createEffect,
  createSignal,
  type JSX,
  on,
  onCleanup,
  onMount,
  type ParentProps,
  useContext,
} from "solid-js";
import { fileStepTexts, notDiffMode } from "../diff/words";
import { parseOtherHash } from "../changes/otherStops";
import { type CameFrom, emptyUi, uiState } from "../changes/uiState";
import { usePrefs } from "../prefs/store";
import { useSession } from "../session";
import { copyText } from "../copy/clipboard";
import { withBase } from "../files/paths";
import type { DiffSessionSide } from "../sides";
import { createDispatcher } from "./dispatch";
import type { FileStep, Place } from "./fileSteps";
import type { ActionId } from "./keymap";
import { KeysHelp } from "./KeysHelp";

// True: done. A string: done, and say it (no link here, …). afterNav:
// done, and say it once the navigation it started has changed the URL
// (the status is cleared by then); dropped after 1 s, or by any key.
// False: nothing to do here, the key
// goes on.
export type Done = true | string | { afterNav: string };

export type KeyHandler = () => false | Done;

export type KeyActions = Partial<Record<ActionId, KeyHandler>>;

export type ViewName = "docs" | "source" | "refs" | "changes" | "diff";

export type ToView = Exclude<ViewName, "refs">;

export interface ViewTarget {
  // A router path (no base).
  href: string;
  state?: unknown;
  // Said once the navigation is done (3 with no entry here).
  words?: string;
}

export interface ViewLinks {
  current: ViewName;
  // Router paths. Undefined: this page has none.
  docs: () => string | undefined;
  source: () => string | undefined;
  // The diff of this page's file (diff mode only). Undefined: none.
  diff?: () => string | undefined;
  // The Changes view (diff mode only). Not given: its top.
  changes?: () => string | undefined;
  // Where 1 / 2 / 3 / 4 and the header links go: the same place in the
  // other view. Undefined: docs() / source() / changes() / diff().
  // null: none here (said). Also asked for the page's own view: the
  // exact place, for the way back from Changes (D-428).
  at?: (to: ToView) => ViewTarget | null | undefined;
  // What to say when a view has no target here, if not the default.
  missing?: (to: ToView) => string | undefined;
  // Called right before goView leaves this page.
  leave?: () => void;
  // Where a reload lands on this page (D-354). Undefined: the URL as
  // it is.
  here?: () => ViewTarget | undefined;
}

// What Copy location copies: a text, or words to say instead.
export type LocationText = string | { say: string };

// Where b goes, with the line or declaration. Words: said there.
export interface SideGo {
  href: string;
  state?: unknown;
  words?: string;
}

// base / head in the header and b (D-349, D-363). go: top is the
// other page's top (the header link); at, only on use: the exact place
// (else top). off: why not. here: the page does it (the diff view).
// both-off: both items off, b says why (the Changes view).
export type SideTarget =
  | {
      kind: "go";
      side: DiffSessionSide;
      top: string;
      at?: () => SideGo;
      leave?: () => void;
    }
  | { kind: "off"; side: DiffSessionSide; why: string }
  | { kind: "both-off"; why: string }
  | { kind: "here"; run: (fromKey: boolean) => Done };

export const noOtherSide = "No other side for this page.";

// The diff page's base / head items (D-363).
export const bothSidesText = "This page shows both sides: use Other side.";

export const noLocation = "No location here.";

export interface KeysApi {
  links: Accessor<ViewLinks | undefined>;
  // Where the header's item of a view goes. Undefined: muted.
  viewHref: (to: ToView) => string | undefined;
  // Go to the other view, keeping the place.
  goView: (to: ToView) => void;
  // opener: the button that opened it, to get focus back if nothing
  // else had it (WebKit doesn't focus a clicked button).
  openHelp: (opener?: HTMLElement) => void;
  // For the polite status in the header.
  status: Accessor<string>;
  // Say something on the status line.
  say: (text: string) => void;
  // Say it once the navigation about to start has changed the URL.
  sayAfterNav: (text: string) => void;
  // The navigation about to start keeps the status line as it is (a
  // reload landing that fixes its line, D-356).
  keepStatus: () => void;
  // The view's Copy location, if it has one (the header button).
  location: Accessor<(() => LocationText | undefined) | undefined>;
  // True when text was copied.
  copyLocation: () => Promise<boolean>;
  // The page's side switch, if it has one (the header item).
  sideTarget: Accessor<(() => SideTarget | undefined) | undefined>;
  goSide: (fromKey?: boolean) => void;
  // ] and [, and the Previous / Next file buttons (fromButton).
  stepFile: (dir: 1 | -1, fromButton?: boolean) => void;
  // The button of dir on the page a button press of dir went to: true
  // once, if it should take focus back (D-350).
  takeRefocus: (dir: 1 | -1) => boolean;
  register: (actions: KeyActions) => () => void;
  addLinks: (links: ViewLinks) => () => void;
  addLocation: (f: () => LocationText | undefined) => () => void;
  addSideTarget: (f: () => SideTarget | undefined) => () => void;
  addFileSteps: (
    f: (dir: 1 | -1) => FileStep,
    place?: () => Place | undefined,
  ) => () => void;
  // Where the page is in its ] / [ list. Undefined: nowhere to say.
  filePlace: Accessor<Place | undefined>;
}

export const KeysContext = createContext<KeysApi>();

export function useKeys(): KeysApi | undefined {
  return useContext(KeysContext);
}

// Actions of a view, while it lives. No-op outside a KeysProvider
// (tests that mount a view alone).
export function useKeyActions(actions: KeyActions): void {
  const keys = useKeys();
  if (keys === undefined) return;
  onCleanup(keys.register(actions));
}

export function useViewLinks(links: ViewLinks): void {
  const keys = useKeys();
  if (keys === undefined) return;
  onCleanup(keys.addLinks(links));
}

// Copy location of a view, while it lives.
export function useCopyLocation(f: () => LocationText | undefined): void {
  const keys = useKeys();
  if (keys === undefined) return;
  onCleanup(keys.addLocation(f));
}

// The page's side switch, while it lives.
export function useSideTarget(f: () => SideTarget | undefined): void {
  const keys = useKeys();
  if (keys === undefined) return;
  onCleanup(keys.addSideTarget(f));
}

// ] and [ of a view, while it lives.
// place: "3 of 857", if the page is in the list.
export function useFileSteps(
  f: (dir: 1 | -1) => FileStep,
  place?: () => Place | undefined,
): void {
  const keys = useKeys();
  if (keys === undefined) return;
  onCleanup(keys.addFileSteps(f, place));
}

// A stack of handlers: the top one wins; add gives the remover.
function stack<T>(): {
  all: Accessor<readonly T[]>;
  add: (x: T) => () => void;
} {
  const [all, setAll] = createSignal<readonly T[]>([]);
  return {
    all,
    add: (x) => {
      setAll((xs) => [...xs, x]);
      return () => setAll((xs) => xs.filter((y) => y !== x));
    },
  };
}

const missingWords = {
  docs: "No docs for this page.",
  source: "No source for this page.",
  changes: "No changes for this page.",
  diff: "No diff for this page.",
};

// The Changes view's top (SPEC §4.1).
export const changesPath = "/changes";

export function KeysProvider(props: ParentProps): JSX.Element {
  const prefs = usePrefs();
  const session = useSession();
  const navigate = useNavigate();
  const [helpOpen, setHelpOpen] = createSignal(false);
  let opener: HTMLElement | undefined;
  const actions = stack<KeyActions>();
  const linkStack = stack<ViewLinks>();
  const links = () => linkStack.all().at(-1);
  const locations = stack<() => LocationText | undefined>();
  const locationFn = () => locations.all().at(-1);
  const sides = stack<() => SideTarget | undefined>();
  const sideTarget = () => sides.all().at(-1);
  const steps = stack<{
    step: (dir: 1 | -1) => FileStep;
    place?: () => Place | undefined;
  }>();

  // The same text again isn't read: it gets a no-break space at the
  // end, or loses it (as in FindBar). Cleared after a while.
  const [status, setStatus] = createSignal("");
  let timer: ReturnType<typeof setTimeout> | undefined;
  const say = (text: string) => {
    const old = status();
    const nbsp = "\u00a0";
    if (text !== "" && old.replace(/\u00a0$/, "") === text) {
      setStatus(old.endsWith(nbsp) ? text : text + nbsp);
    } else setStatus(text);
    clearTimeout(timer);
    timer = setTimeout(() => setStatus(""), 5000);
  };
  onCleanup(() => clearTimeout(timer));
  // Words for after the next navigation (KeyHandler's afterNav).
  // Dropped after 1 s, or by any key.
  let afterNav: string | undefined;
  let afterNavTimer: ReturnType<typeof setTimeout> | undefined;
  const dropAfterNav = () => {
    clearTimeout(afterNavTimer);
    afterNav = undefined;
  };
  onCleanup(() => clearTimeout(afterNavTimer));
  // Only set right before a navigation that changes the URL.
  let keepNextStatus = false;
  // A new page: the old words are about the old one.
  const location = useLocation();
  createEffect(
    on(
      () => [location.pathname, location.search, location.hash],
      () => {
        if (keepNextStatus) {
          keepNextStatus = false;
          return;
        }
        clearTimeout(timer);
        const words = afterNav;
        dropAfterNav();
        if (words !== undefined) say(words);
        else setStatus("");
      },
      { defer: true },
    ),
  );

  // Changes: every page has it in diff mode, Home and text search too
  // (D-388), unless the page says otherwise.
  const viewHref = (to: ToView): string | undefined => {
    const l = links();
    if (to !== "changes") return l?.[to]?.();
    if (session.mode !== "diff") return undefined;
    return l?.changes === undefined ? changesPath : l.changes();
  };

  const goView = (to: ToView): void => {
    const diffOnly = to === "diff" || to === "changes";
    if (diffOnly && session.mode !== "diff") {
      say(notDiffMode);
      return;
    }
    const l = links();
    if (l === undefined) {
      // A page with no views (Home, text search): only Changes.
      const href = to === "changes" ? viewHref(to) : undefined;
      if (href !== undefined) navigate(href);
      return;
    }
    if (l.current === to) return;
    const a = l.at?.(to);
    const t = a === null ? undefined : (a ?? hrefOnly(viewHref(to)));
    if (t === undefined) {
      say(l.missing?.(to) ?? missingWords[to]);
      return;
    }
    // Before leave: it touches the history.
    const state =
      to === "changes"
        ? uiState({ ...emptyUi, from: cameFrom(l, t.href) })
        : t.state;
    l.leave?.();
    if (t.words !== undefined) done({ afterNav: t.words });
    navigate(t.href, { state });
  };

  // The page's place in each view, for 1, 2 and 4 on Changes (D-428).
  const cameFrom = (l: ViewLinks, href: string): CameFrom => {
    const i = href.indexOf("#");
    const from: CameFrom = { hash: i < 0 ? "" : href.slice(i) };
    const entry = i >= 0 && parseOtherHash(from.hash) === undefined;
    for (const v of ["docs", "source", "diff"] as const) {
      // Docs know the declaration, not the line: the entry's own source
      // and diff are better.
      if (l.current === "docs" && v !== "docs" && entry) continue;
      const a = l.at?.(v);
      const t = a === null ? undefined : (a ?? hrefOnly(viewHref(v)));
      if (t !== undefined) from[v] = { href: t.href, state: t.state };
    }
    return from;
  };

  const done = (r: false | Done): boolean => {
    if (typeof r === "string") {
      say(r);
      return true;
    }
    if (typeof r === "object") {
      afterNav = r.afterNav;
      afterNavTimer = setTimeout(dropAfterNav, 1000);
      return true;
    }
    return r;
  };

  const goSide = (fromKey = false): void => {
    if (session.mode !== "diff") {
      say(notDiffMode);
      return;
    }
    const t = sideTarget()?.();
    if (t === undefined) {
      say(noOtherSide);
      return;
    }
    switch (t.kind) {
      case "off":
        say(t.why);
        return;
      case "both-off":
        say(t.why);
        return;
      case "here":
        done(t.run(fromKey));
        return;
      case "go": {
        const g = t.at?.() ?? { href: t.top };
        t.leave?.();
        if (g.words !== undefined) done({ afterNav: g.words });
        navigate(g.href, { state: g.state });
      }
    }
  };

  // A Previous / Next file press that navigated: the same button on
  // the page it went to takes focus back, if nothing else did, so it can
  // be pressed again (D-350). Dropped on any other page, click or key.
  let carry: { dir: 1 | -1; at: string } | undefined;
  const base = useResolvedPath(() => "/");
  const here = () => location.pathname + location.search;
  createEffect(
    on(
      here,
      (h) => {
        if (carry !== undefined && carry.at !== h) carry = undefined;
      },
      { defer: true },
    ),
  );
  const dropCarry = () => (carry = undefined);
  onMount(() => {
    document.addEventListener("pointerdown", dropCarry, true);
    document.addEventListener("keydown", dropCarry, true);
    onCleanup(() => {
      document.removeEventListener("pointerdown", dropCarry, true);
      document.removeEventListener("keydown", dropCarry, true);
    });
  });
  const takeRefocus = (dir: 1 | -1): boolean => {
    const c = carry;
    if (c === undefined || c.dir !== dir || c.at !== here()) return false;
    carry = undefined;
    return true;
  };

  // The view's leave first, so Back comes to this place.
  const stepFile = (dir: 1 | -1, fromButton = false): void => {
    carry = undefined;
    if (session.mode !== "diff") {
      say(notDiffMode);
      return;
    }
    const f = steps.all().at(-1)?.step;
    const r = f === undefined ? fileStepTexts.elsewhere : f(dir);
    if (typeof r === "string") {
      say(r);
      return;
    }
    links()?.leave?.();
    done({ afterNav: r.words });
    if (fromButton) carry = { dir, at: withBase(base(), r.href) };
    navigate(r.href);
  };

  const run = (id: ActionId): boolean => {
    dropAfterNav();
    switch (id) {
      case "help":
        opener = undefined;
        setHelpOpen(true);
        return true;
      case "search": {
        const input = document.querySelector<HTMLInputElement>(
          ".search-box-header input",
        );
        if (input === null) return false;
        input.focus();
        input.select();
        return true;
      }
      case "docsView":
        goView("docs");
        return true;
      case "sourceView":
        goView("source");
        return true;
      case "changesView":
        goView("changes");
        return true;
      case "diffView":
        goView("diff");
        return true;
      case "otherSide":
        goSide(true);
        return true;
      case "nextFile":
      case "prevFile":
        stepFile(id === "nextFile" ? 1 : -1);
        return true;
      case "copy": {
        // A tree row, a refs row: the text is in the element.
        const own = document.activeElement?.closest<HTMLElement>("[data-copy]");
        if (own !== null && own !== undefined) {
          void copyText(own.dataset.copy ?? "", say);
          return true;
        }
        // In the sidebar, the view's idea of "current" is not ours.
        if (document.activeElement?.closest(".frame-sidebar") != null) {
          return sayNothing();
        }
        return runView(id) || sayNothing();
      }
      case "firstLine":
      case "lastLine":
        return runView(id) || pageEnd(id === "firstLine");
      default:
        return runView(id) || (id === "escape" && clearSelection());
    }
  };

  // g g / G on a page with nothing to land on: the heading at the top,
  // or the bottom of the page.
  const pageEnd = (first: boolean): boolean => {
    if (first) {
      window.scrollTo({ top: 0 });
      document
        .querySelector<HTMLElement>("#main h1")
        ?.focus({ preventScroll: true });
    } else {
      window.scrollTo({ top: document.documentElement.scrollHeight });
      say("Bottom of the page.");
    }
    return true;
  };

  const sayNothing = (): boolean => {
    say("Nothing to copy here.");
    return true;
  };

  // The latest view with a handler for id.
  const runView = (id: ActionId): boolean => {
    const list = actions.all();
    for (let i = list.length - 1; i >= 0; i--) {
      const h = list[i]?.[id];
      if (h === undefined) continue;
      return done(h());
    }
    return false;
  };

  const copyLocation = async (): Promise<boolean> => {
    const t = locationFn()?.();
    if (t === undefined) say(noLocation);
    else if (typeof t === "string") return copyText(t, say);
    else say(t.say);
    return false;
  };

  const api: KeysApi = {
    links,
    viewHref,
    goView,
    openHelp: (from) => {
      opener = from;
      setHelpOpen(true);
    },
    status,
    say,
    sayAfterNav: (text) => done({ afterNav: text }),
    keepStatus: () => {
      keepNextStatus = true;
    },
    location: locationFn,
    copyLocation,
    sideTarget,
    goSide,
    stepFile,
    takeRefocus,
    register: actions.add,
    addLinks: linkStack.add,
    addLocation: locations.add,
    addSideTarget: sides.add,
    addFileSteps: (step, place) => steps.add({ step, place }),
    filePlace: () => steps.all().at(-1)?.place?.(),
  };

  onMount(() => {
    const handler = createDispatcher({
      enabled: prefs.singleKeyShortcuts,
      dialogOpen: helpOpen,
      run,
    });
    // See dispatch.ts on the order with component keys.
    document.addEventListener("keydown", handler);
    onCleanup(() => document.removeEventListener("keydown", handler));
  });

  return (
    <KeysContext.Provider value={api}>
      {props.children}
      <KeysHelp
        open={helpOpen()}
        opener={() => opener}
        onClose={() => setHelpOpen(false)}
      />
    </KeysContext.Provider>
  );
}

function hrefOnly(href: string | undefined): ViewTarget | undefined {
  return href === undefined ? undefined : { href };
}

// Esc with nothing else to close.
function clearSelection(): boolean {
  const sel = getSelection();
  if (sel === null || sel.isCollapsed) return false;
  sel.removeAllRanges();
  return true;
}

// A save failure or "no link here": polite, in the header. Mounted at
// all times, like PrefsStatus.
export function KeysStatus(): JSX.Element {
  const keys = useKeys();
  return (
    <p class="keys-status" aria-live="polite">
      {keys?.status() ?? ""}
    </p>
  );
}
