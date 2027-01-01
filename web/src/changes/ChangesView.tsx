// The Changes view: /<token>/changes[#<ref>@<decl>] (SPEC §4.6,
// D-388). The declarations the diff touches, grouped by class, then
// module. Both sides on one page: no side in the URL.
import {
  A,
  useBeforeLeave,
  useLocation,
  useNavigate,
  useResolvedPath,
} from "@solidjs/router";
import {
  type Accessor,
  createEffect,
  createMemo,
  createSelector,
  createSignal,
  createUniqueId,
  For,
  getOwner,
  type JSX,
  Match,
  on,
  onCleanup,
  onMount,
  runWithOwner,
  Show,
  Switch,
  untrack,
} from "solid-js";
import type { ChangesNotice, EntryChange } from "../api/changes";
import { docsHref } from "../api/module";
import type { LexedSource } from "../api/source";
import { CopyButton } from "../copy/CopyButton";
import { copyText } from "../copy/clipboard";
import { lastFocus } from "../copy/lastFocus";
import { useDiffLink } from "../diff/link";
import { diffOrder } from "../diff/fileOrder";
import { useDiffFiles } from "../diff/store";
import { notDiffMode } from "../diff/words";
import { sortOthers } from "./otherOrder";
import { type Links, LinksContext } from "../docs/links";
import { withBase } from "../files/paths";
import { Dynamic } from "solid-js/web";
import { findStep, goToEnd, goToSection, sections } from "../keys/docsKeys";
import { plainClick } from "../keys/plainClick";
import { useKeyHint } from "../keys/useKeyHint";
import { createSource } from "../source/createSource";
import {
  changesPath,
  noLocation,
  useCopyLocation,
  useFileSteps,
  useKeyActions,
  useKeys,
  useSideTarget,
  useViewLinks,
} from "../keys/KeysProvider";
import { moduleOrder } from "../modules/order";
import { useModules } from "../modules/store";
import { NotFound } from "../NotFound";
import { PageTitle } from "../PageTitle";
import { usePrefs } from "../prefs/store";
import { useSession } from "../session";
import { Reason } from "../ui/Reason";
import { buttonIn, Disclosure, openEnclosing } from "../ui/Disclosure";
import { keepClosedInView, trackHeight } from "../ui/stickyHeight";
import { createDeclCache } from "./declCache";
import { DeclDiff, type FetchDecl, type SourceOf } from "./DeclDiff";
import {
  type Bundle,
  canSplit,
  entryFlags,
  entryKey,
  entryCopyText,
  entryLinks,
  entryOwnHash,
  entryLocation,
  entryTitle,
  type Flag,
  type Group,
  groupEntries,
  hasEntryDiff,
  hasNoMarks,
  idName,
  initiallyOpen,
  type Item,
  type MainSide,
  mainRef,
  moduleRank,
  type ModuleSection,
  parseEntryHash,
  type ShownEntry,
  splitEntries,
} from "./entries";
import { AffectedSection } from "./AffectedSection";
import { ChangeHead } from "./ChangeHead";
import { hasTargets } from "./affected";
import { OtherChanges } from "./OtherChanges";
import { otherHash, otherKey, otherPlaces, parseOtherHash } from "./otherStops";
import { useChanges } from "./store";
import {
  type ChangesUi,
  emptyUi,
  type Place,
  readUi,
  searchWithoutOnly,
  uiState,
  writeUi,
} from "./uiState";
import {
  bundleTitle,
  changesTexts,
  copyOf,
  groupTitles,
  moduleMovedText,
  noMarksNote,
  noneOnLine,
  noneThere,
  pendingText,
  renamesSkippedText,
  sharedKeysText,
  summaryText,
} from "./words";

const entrySel = "section.change-entry";
// What j / k stop on: entries and the lines of Other changes (D-429).
const stopSel = `${entrySel}, li.change-other`;

// An instance bundle (D-405): an entry section holding entries.
const isBundle = (el: Element) => el.classList.contains("change-bundle");

interface Stop {
  hash: string | undefined;
  docs?: Place | undefined;
  source?: Place | undefined;
  diff?: Place | undefined;
}

// Open or close a bundle: a click on its button (D-408).
function toggleBundle(el: Element): void {
  buttonIn(el)?.click();
}

// Heads here have no links (SPEC §4.6: the view stays a summary).
const noLinks: Links = {
  decl: () => undefined,
  module: () => "",
  outer: () => undefined,
  live: false,
  token: (t) => t,
  name: (n) => n,
};

// Open its group (and bundle), then focus it: next frame, as WebKit
// doesn't focus inside a just-shown panel. Gives a cancel for that
// frame. before: runs in that frame, before the scroll (the diff
// follows, D-404).
function focusEntry(
  el: HTMLElement,
  before?: (el: HTMLElement) => void,
): () => void {
  openEnclosing(el);
  const f = requestAnimationFrame(() => {
    before?.(el);
    goToSection(el);
  });
  return () => cancelAnimationFrame(f);
}

// How long the followed diff waits before it opens: a held j opens
// only the entry it stops on (D-404).
const followDelay = 120;

// What the entries below the page need from it.
interface PageApi {
  ui: Accessor<ChangesUi>;
  setOpen: (c: EntryChange, open: boolean) => void;
  // An instance bundle opened or closed (in ui.expanded, D-405).
  setBundle: (key: string, open: boolean) => void;
  // The entry's diff shows: the reader opened it, or it is followed.
  diffShown: (key: string) => boolean;
  toggleDiff: (key: string) => void;
  // Focus an entry, the diff following it (D-404).
  landOn: (el: HTMLElement) => void;
  split: (e: ShownEntry) => void;
  pairAgain: (e: ShownEntry) => void;
  // The URL of an entry's own hash, filter kept.
  hrefOf: (hash: string) => string;
  // Navigate to an entry's hash, the ui going along.
  goHash: (hash: string) => void;
  generation: Accessor<number>;
  sourceOf: SourceOf;
  fetchDecl: FetchDecl;
}

export function ChangesView(): JSX.Element {
  const session = useSession();
  return (
    <Show
      when={session.mode === "diff"}
      fallback={<NotFound note={notDiffMode} />}
    >
      <ChangesPage />
    </Show>
  );
}

function ChangesPage(): JSX.Element {
  const keys = useKeys();
  const prefs = usePrefs();
  const changes = useChanges();
  const modules = useModules();
  const location = useLocation();
  const navigate = useNavigate();
  const base = useResolvedPath(() => "/");
  // This page's full path: /<token>/changes.
  const pagePath = () => withBase(base(), changesPath);
  let root: HTMLElement | undefined;

  // The reader's state, from the history entry (Back) or empty.
  const first = untrack(() => readUi(location.state)) ?? emptyUi;
  const [ui, setUi] = createSignal<ChangesUi>(first);
  const update = (f: (u: ChangesUi) => ChangesUi) => {
    const next = f(untrack(ui));
    setUi(next);
    writeUi(next);
  };
  // Moves within the page (hash, filter, Back) land on another entry:
  // it gets the ui too. Not while leaving: the router renders the next
  // page before it pushes its entry, and this one would get it.
  createEffect(
    on(
      () => [location.pathname, location.hash, location.search, location.state],
      ([path]) => {
        if (path === untrack(pagePath)) writeUi(untrack(ui));
      },
      { defer: true },
    ),
  );
  // An old ?only=movements URL (D-402): everything shows, and the URL
  // drops it, so a permalink made from it doesn't carry it on.
  onMount(() => {
    const s = searchWithoutOnly(location.search);
    if (s === undefined) return;
    navigate(changesPath + s + location.hash, {
      replace: true,
      scroll: false,
      state: uiState(untrack(ui)),
    });
  });

  // Wait for both trees: the order would change under the reader.
  const treesKnown = () =>
    !modules.loading() &&
    (modules.ok() === undefined ||
      modules.other() !== undefined ||
      modules.otherFailed());
  const ready = () => {
    const s = changes.state();
    return s.kind === "ready" && treesKnown() ? s.value : undefined;
  };
  const splitSet = createMemo(() => new Set(ui().split), undefined, {
    equals: (a, b) => a.size === b.size && [...a].every((k) => b.has(k)),
  });
  // Every entry as shown, split pairs as halves.
  const all = createMemo(() => {
    const r = ready();
    return r === undefined ? undefined : splitEntries(r.entries, splitSet());
  });
  // Sidebar order of modules.
  const rank = createMemo(() => {
    const head = modules.ok();
    const base = modules.other();
    return moduleRank(
      head === undefined ? undefined : moduleOrder(head),
      base === undefined ? undefined : moduleOrder(base),
    );
  });
  // Other changes sort again when diff-files arrives (renames).
  const diffFiles = useDiffFiles();
  const heads = () => {
    const d = diffFiles.files();
    return d === undefined ? undefined : diffOrder(d).heads;
  };
  // Its own memo: diff-files must not rebuild the groups.
  const others = createMemo(() => sortOthers(ready()?.others ?? [], heads()));
  const grouped = createMemo(() => {
    const r = ready();
    const es = all();
    if (r === undefined || es === undefined) return undefined;
    return {
      ...groupEntries(es, r.notices, rank()),
      total: es.length,
      affected: hasTargets(r.entries),
    };
  });
  const moduleName = (ref: string, side: MainSide): string => {
    const head = modules.byRef().get(ref)?.name;
    const base = modules.otherByRef()?.get(ref)?.name;
    return (side === "base" ? (base ?? head) : (head ?? base)) ?? ref;
  };

  // Highlighting per side and file, made once for the page.
  const owner = getOwner();
  // Undefined while there is no answer: createSource waits.
  const generation = () => ready()?.generation;
  const sources = new Map<string, Accessor<LexedSource | undefined>>();
  const sourceOf: SourceOf = (side, path) => {
    const k = `${side} ${path}`;
    let s = sources.get(k);
    if (s === undefined) {
      s = runWithOwner(owner, () =>
        createSource(() => path, generation, { side: () => side }),
      );
      if (s === undefined) return () => undefined;
      sources.set(k, s);
    }
    return s;
  };

  // Diff follows focus (D-404): only when config.toml turns it on
  // (D-409). The followed entry's diff: not the
  // reader's own (that's ui.expanded), not saved. shown is false for a
  // short time first, so a held j opens only where it stops.
  const [follow, setFollow] = createSignal<
    { key: string; shown: boolean } | undefined
  >();
  // One entry's memo runs on a change, not every entry's.
  const isFollowed = createSelector(() => {
    const f = follow();
    return f?.shown === true ? f.key : undefined;
  });
  let followTimer: ReturnType<typeof setTimeout> | undefined;
  const stopTimer = () => {
    if (followTimer !== undefined) clearTimeout(followTimer);
    followTimer = undefined;
  };
  onCleanup(stopTimer);
  // Moving to an entry: its diff will show, the last followed one goes
  // now. Before the scroll, so nothing above the entry moves.
  const followTo = (el: HTMLElement) => {
    if (!untrack(prefs.diffFollowsFocus)) return;
    // A bundle never opens by following (D-405), nor an entry with no
    // diff (D-418), nor a line of Other changes: the last diff closes.
    const key =
      !el.matches(entrySel) || isBundle(el) || el.dataset.noDiff !== undefined
        ? undefined
        : el.dataset.key;
    const f = untrack(follow);
    if (key !== undefined && f?.key === key && f.shown) return;
    stopTimer();
    if (key === undefined || untrack(ui).expanded.includes(key)) {
      setFollow(undefined);
      return;
    }
    setFollow({ key, shown: false });
    followTimer = setTimeout(() => {
      followTimer = undefined;
      setFollow((f) => (f?.key === key ? { key, shown: true } : f));
    }, followDelay);
  };
  // A landing: the diff follows in focusEntry's frame, so a cancelled
  // landing follows nothing, and the last diff closes just before the
  // scroll.
  const landAndFocus = (el: HTMLElement): (() => void) =>
    focusEntry(el, followTo);
  const declCache = createDeclCache();

  // After a split or Pair again: focus this entry once it is drawn.
  const [pending, setPending] = createSignal<
    { key: string; say: string } | undefined
  >();
  createEffect(
    on([grouped, pending], ([, p]) => {
      if (p === undefined) return;
      const f = requestAnimationFrame(() => {
        setPending(undefined);
        const el = [
          ...(root?.querySelectorAll<HTMLElement>(entrySel) ?? []),
        ].find((x) => x.dataset.key === p.key);
        if (el !== undefined) focusEntry(el);
        keys?.say(p.say);
      });
      onCleanup(() => cancelAnimationFrame(f));
    }),
  );
  const toggle = (list: string[], key: string, on: boolean) =>
    on
      ? [...list.filter((k) => k !== key), key]
      : list.filter((k) => k !== key);
  const page: PageApi = {
    ui,
    setOpen: (c, open) => {
      if (untrack(ui).open[c] === open) return;
      update((u) => ({ ...u, open: { ...u.open, [c]: open } }));
    },
    setBundle: (key, open) => {
      if (untrack(ui).expanded.includes(key) === open) return;
      update((u) => ({ ...u, expanded: toggle(u.expanded, key, open) }));
    },
    diffShown: (key) => ui().expanded.includes(key) || isFollowed(key),
    // + or s. On a followed diff: hide it. Pressed again: the reader's
    // own, it stays (D-404).
    toggleDiff: (key) => {
      const f = untrack(follow);
      if (f?.key === key) {
        stopTimer();
        setFollow(undefined);
        if (f.shown && !untrack(ui).expanded.includes(key)) return;
      }
      update((u) => ({
        ...u,
        expanded: toggle(u.expanded, key, !u.expanded.includes(key)),
      }));
    },
    landOn: (el) => void landAndFocus(el),
    split: (e) => {
      const key = entryKey(e);
      update((u) => ({ ...u, split: toggle(u.split, key, true) }));
      // The added half has the pair's key.
      setPending({ key, say: changesTexts.shownSplit });
    },
    pairAgain: (e) => {
      const h = e.half;
      if (h === undefined) return;
      update((u) => ({
        ...u,
        split: u.split.filter((k) => !h.pairs.includes(k)),
      }));
      setPending({ key: h.pairKey, say: changesTexts.pairedAgain });
    },
    hrefOf: (hash) => changesPath + location.search + hash,
    goHash: (hash) =>
      navigate(changesPath + location.search + hash, {
        state: uiState(untrack(ui)),
      }),
    // Entries only show with an answer.
    generation: () => generation() ?? 0,
    sourceOf,
    fetchDecl: declCache,
  };
  // Keys and header (D-379, D-388).
  // j k n p: the diff follows first, then the scroll (D-404).
  const step = (dir: 1 | -1) => () => {
    const to = root === undefined ? undefined : findStep(root, dir, stopSel);
    if (to === undefined) return changesTexts.noMore;
    followTo(to);
    goToSection(to);
    return true;
  };
  const focusedStop = (): HTMLElement | undefined => {
    const a = document.activeElement;
    if (root === undefined || a === null || !root.contains(a)) return undefined;
    return a.closest<HTMLElement>(stopSel) ?? undefined;
  };
  const focus = lastFocus(() => root, stopSel);
  // Every entry as shown, by key: the focused section's entry. A
  // bundle's is its first member (D-405).
  const byKey = createMemo(() => {
    const m = new Map((all() ?? []).map((e) => [entryKey(e), e]));
    for (const g of grouped()?.groups ?? []) {
      for (const mod of g.modules) {
        for (const it of mod.items) {
          if (it.kind !== "bundle") continue;
          const first = it.bundle.members[0];
          if (first !== undefined) m.set(it.bundle.key, first);
        }
      }
    }
    return m;
  });
  const diffLink = useDiffLink();
  const entryOf = (key: string | undefined): ShownEntry | undefined =>
    key === undefined ? undefined : byKey().get(key);
  const otherByKey = createMemo(
    () => new Map(others().map((o) => [otherKey(o), o])),
  );
  const refAt = (side: MainSide, path: string): string | undefined => {
    const refs = side === "head" ? modules.byRef() : modules.otherByRef();
    for (const r of refs?.values() ?? []) if (r.path === path) return r.ref;
    return undefined;
  };
  // Where 1, 2 and 4 go from an entry or a line of Other changes, by
  // its key. hash: its own.
  const stopOf = (key: string | undefined): Stop | undefined => {
    const e = entryOf(key);
    if (e !== undefined) {
      const l = entryLinks(e, diffLink);
      // A source or diff line: jump there, as Enter does.
      const state = { codeJump: true };
      return {
        hash: entryOwnHash(e),
        docs: l && { href: l.docs },
        source: l && { href: l.source, state },
        diff: l?.diff === undefined ? undefined : { href: l.diff, state },
      };
    }
    const o = key === undefined ? undefined : otherByKey().get(key);
    if (o === undefined) return undefined;
    return { hash: otherHash(o), ...otherPlaces(o, refAt) };
  };
  // 1, 2, 4 and the header go by the last one that had focus, also
  // once focus is elsewhere (a click on nothing). None yet, or the one
  // 3 landed on: the place 3 came from (D-428).
  const [last, setLast] = createSignal(first.last);
  onMount(() => {
    const onFocusIn = () => {
      const k = focusedStop()?.dataset.key;
      if (k !== undefined) setLast(k);
    };
    document.addEventListener("focusin", onFocusIn);
    onCleanup(() => document.removeEventListener("focusin", onFocusIn));
  });
  const placeIn = (to: "docs" | "source" | "diff"): Place | undefined => {
    const stop = stopOf(last());
    const from = ui().from;
    if (from !== undefined && (!stop || stop.hash === from.hash)) {
      const p = from[to];
      if (p !== undefined) return p;
    }
    return stop?.[to];
  };
  // g g / G: the first or last entry, the diff following as j / k.
  const endEntry = (end: "first" | "last") => () => {
    const items = root === undefined ? [] : sections(root, stopSel);
    const to = end === "first" ? items[0] : items.at(-1);
    if (to === undefined) return false;
    followTo(to);
    return goToEnd(items, end);
  };
  useKeyActions({
    firstLine: endEntry("first"),
    lastLine: endEntry("last"),
    next: step(1),
    prev: step(-1),
    nextChange: step(1),
    prevChange: step(-1),
    // s: the focused entry's diff (D-389).
    source: () => {
      const entry = focusedStop();
      if (entry?.matches(entrySel) === false) return changesTexts.noLineDiff;
      // A bundle: open or close it (D-405).
      if (entry !== undefined && isBundle(entry)) {
        toggleBundle(entry);
        return true;
      }
      const b = entry?.querySelector<HTMLElement>(
        ":scope > .change-actions > button.change-diff-toggle",
      );
      if (b == null) {
        return entry?.dataset.noDiff !== undefined
          ? changesTexts.noDiff
          : changesTexts.noEntry;
      }
      // Focus in the diff: it goes away, so focus goes to the button.
      const a = document.activeElement;
      const region = document.getElementById(
        b.getAttribute("aria-controls") ?? "",
      );
      const inside = a !== null && region?.contains(a) === true;
      b.click();
      if (inside) b.focus();
      return true;
    },
    // y: the focused entry's name (SPEC §5.7).
    copy: () => {
      const e = entryOf(focus.get()?.dataset.key);
      const text = e === undefined ? undefined : entryCopyText(e, moduleName);
      if (text === undefined) return changesTexts.noEntry;
      void copyText(text, keys?.say);
      return true;
    },
  });
  // 1, 2 and 4: see placeIn.
  useViewLinks({
    current: "changes",
    docs: () => placeIn("docs")?.href,
    source: () => placeIn("source")?.href,
    diff: () => placeIn("diff")?.href,
    changes: () => changesPath,
    at: (to) => (to === "changes" ? undefined : (placeIn(to) ?? null)),
    missing: (to) => {
      if (entryOf(last()) !== undefined) return undefined;
      if (stopOf(last()) !== undefined) return noneOnLine(to);
      return ui().from === undefined ? changesTexts.pickEntry : noneThere(to);
    },
    // A reload lands here with the reader's ui: the router's state may
    // be older than what writeUi put in the history entry.
    here: () => {
      const old = location.state;
      return {
        href: changesPath + location.search + location.hash,
        state: {
          ...(typeof old === "object" && old !== null ? old : {}),
          keep: undefined,
          ...uiState({ ...untrack(ui), last: untrack(last) }),
        },
      };
    },
  });
  useFileSteps(() => changesTexts.notHere);
  useSideTarget(() => ({ kind: "both-off", why: changesTexts.bothSides }));
  useCopyLocation(() => focus.get()?.dataset.location ?? { say: noLocation });
  // Before any navigation (a link, a key, the header, Back) and when
  // the page goes away, the entry with focus (or last with it) goes in
  // the history entry: Back focuses it again. No entry: none. Not on
  // each focus change: browsers limit how often a page may call
  // replaceState. On Back the URL has changed already: that entry is
  // not ours, nothing is written.
  // A followed Affected user's link (D-403) saves that user instead.
  // Its click tells us: WebKit doesn't focus a link on click, so focus
  // may be on the body.
  let followed: string | undefined;
  const followedUser = (): string | undefined => {
    const k = followed;
    followed = undefined;
    if (k === undefined) return undefined;
    const a = document.activeElement;
    if (a === null || a === document.body) return k;
    return a.closest<HTMLElement>("li.affected-user")?.dataset.key === k
      ? k
      : undefined;
  };
  const saveFocus = () => {
    if (window.location.pathname !== untrack(pagePath)) return;
    const user = followedUser();
    const key = user === undefined ? focus.get()?.dataset.key : undefined;
    const u = untrack(ui);
    const l = untrack(last);
    if (u.focus === key && u.user === user && u.last === l) return;
    update((u) => ({ ...u, focus: key, user, last: l }));
  };
  useBeforeLeave(() => saveFocus());
  onMount(() => {
    window.addEventListener("pagehide", saveFocus);
    onCleanup(() => window.removeEventListener("pagehide", saveFocus));
  });

  // Back to this page: focus the entry it left from. Else a hash names
  // an entry: open its group and focus it. Once per hash: a new answer
  // (a reload) doesn't focus it again. Only when focus is nowhere or
  // in the page: never taken from the header or the sidebar.
  let restore = first.focus;
  // Back to a followed Affected user: that user gets focus, not the
  // entry of the hash.
  let handled: string | undefined =
    first.user === undefined ? undefined : untrack(() => location.hash);
  const mayFocus = () => {
    const a = document.activeElement;
    return (
      a === null ||
      a === document.body ||
      (root !== undefined && root.contains(a))
    );
  };
  // The followed user is drawn (or a complete answer lacks it): focus
  // it, once (D-403).
  const restoreUser = (el: HTMLElement | undefined) => {
    update((u) => ({ ...u, user: undefined }));
    if (el === undefined || !mayFocus()) return;
    el.scrollIntoView({ block: "start" });
    el.focus({ preventScroll: true });
  };
  // Focus the entry a hash names, or say why not. Gives a cancel.
  const land = (hash: string, shown: HTMLElement[]): (() => void) => {
    const want = parseEntryHash(hash);
    const path = parseOtherHash(hash);
    const el = shown.find((e) =>
      want === undefined
        ? path !== undefined && e.dataset.path === path
        : e.dataset.ref === want.ref && e.dataset.id === want.id,
    );
    if (el !== undefined) return landAndFocus(el);
    keys?.say(changesTexts.notFound);
    return () => {};
  };
  // A link to an entry (Affected's uses): a new hash goes through the
  // URL and the effect below; the same hash again changes no URL, so
  // land here.
  const goEntry = (hash: string, ev: MouseEvent) => {
    if (!plainClick(ev)) return;
    const at = parseEntryHash(location.hash);
    const to = parseEntryHash(hash);
    if (at?.ref !== to?.ref || at?.id !== to?.id) {
      page.goHash(hash);
      return;
    }
    land(hash, [...(root?.querySelectorAll<HTMLElement>(entrySel) ?? [])]);
  };
  createEffect(
    on([grouped, () => location.hash], ([g, hash]) => {
      if (g === undefined) return;
      const back = restore;
      if (back === undefined && (hash === "" || hash === handled)) return;
      let cancel = () => {};
      // A new list before this frame: cancelled, and the next run
      // tries again. Between this frame and focusEntry's: handled is
      // set, so the landing is dropped. Dropped, never doubled.
      const frame = requestAnimationFrame(() => {
        restore = undefined;
        handled = hash;
        // Restored once: a later leave saves the focus of then.
        if (back !== undefined) update((u) => ({ ...u, focus: undefined }));
        if (!mayFocus()) return;
        const shown = [...(root?.querySelectorAll<HTMLElement>(stopSel) ?? [])];
        if (back !== undefined) {
          const el = shown.find((e) => e.dataset.key === back);
          if (el !== undefined) {
            cancel = landAndFocus(el);
            return;
          }
          if (hash === "") return;
        }
        cancel = land(hash, shown);
      });
      onCleanup(() => {
        cancelAnimationFrame(frame);
        cancel();
      });
    }),
  );

  return (
    <LinksContext.Provider value={noLinks}>
      <PageTitle text={changesTexts.title} />
      <div class="changes" ref={(el) => (root = el)}>
        <h1 tabindex="-1">{changesTexts.title}</h1>
        <Switch fallback={<p>{changesTexts.loading}</p>}>
          <Match when={changes.state().kind === "failed"}>
            <p>{changesTexts.failed}</p>
          </Match>
          <Match when={grouped()}>
            {(g) => (
              <>
                <p class="changes-summary">
                  {g().total === 0
                    ? changesTexts.empty
                    : summaryText(g().entries, g().modules)}
                </p>
                <For each={g().notices}>
                  {(n) => <Notice notice={n} moduleName={moduleName} />}
                </For>
                <For each={g().groups}>
                  {(group) => (
                    <GroupView
                      group={group}
                      open={initiallyOpen(group.change, g().total)}
                      moduleName={moduleName}
                      page={page}
                    />
                  )}
                </For>
                <Show when={others().length > 0}>
                  <OtherChanges others={others()} />
                </Show>
                <Show when={g().affected}>
                  <AffectedSection
                    open={ui().affected}
                    onToggle={(o) => update((u) => ({ ...u, affected: o }))}
                    rank={rank()}
                    moduleName={moduleName}
                    entryHref={(hash) => withBase(base(), page.hrefOf(hash))}
                    goEntry={goEntry}
                    onFollow={(k) => {
                      // The leave (if any) runs in this click: then
                      // forget it, so a click that stays can't leak.
                      followed = k;
                      setTimeout(() => (followed = undefined));
                    }}
                    restoreUser={first.user}
                    onRestore={restoreUser}
                  />
                </Show>
              </>
            )}
          </Match>
          <Match
            when={(() => {
              const s = changes.state();
              return s.kind === "pending" ? s : undefined;
            })()}
          >
            {(p) => <p>{pendingText(p().ready, p().total)}</p>}
          </Match>
        </Switch>
      </div>
    </LinksContext.Provider>
  );
}

type NameOf = (ref: string, side: MainSide) => string;

function Notice(props: {
  notice: ChangesNotice;
  moduleName: NameOf;
}): JSX.Element {
  const text = (): string => {
    const n = props.notice;
    switch (n.kind) {
      case "shared-keys":
        return sharedKeysText(idName(n.id), n.base, n.head);
      case "renames-skipped":
        return renamesSkippedText(n.unitKind, n.base, n.head);
      case "module-moved":
        return moduleMovedText(
          props.moduleName(n.base[0] ?? "", "base"),
          props.moduleName(n.head[0] ?? "", "head"),
          n.entries.length,
        );
    }
  };
  return <p class="change-notice">{text()}</p>;
}

function GroupView(props: {
  group: Group;
  open: boolean;
  moduleName: NameOf;
  page: PageApi;
}): JSX.Element {
  // Entries only: the groups add up to the summary.
  const count = () =>
    props.group.modules.reduce((n, m) => n + m.entries.length, 0);
  // Set once: then it's the reader's (kept in the history entry).
  const open = untrack(
    () => props.page.ui().open[props.group.change] ?? props.open,
  );
  // The heading sticks (D-401): its height places the module headings.
  let group: HTMLElement | undefined;
  let h2: HTMLElement | undefined;
  onMount(() => {
    if (group !== undefined && h2 !== undefined)
      onCleanup(trackHeight(h2, group, "--changes-sum-h"));
  });
  return (
    <section
      class="change-group"
      data-change={props.group.change}
      ref={(el) => (group = el)}
    >
      <Disclosure
        level={2}
        open={open}
        headingRef={(el) => (h2 = el)}
        title={`${groupTitles[props.group.change]} (${count()})`}
        onToggle={(o) => {
          props.page.setOpen(props.group.change, o);
          if (group !== undefined) keepClosedInView(group, o);
        }}
      >
        <For each={props.group.moved}>
          {(n) => <Notice notice={n} moduleName={props.moduleName} />}
        </For>
        <For each={props.group.modules}>
          {(m) => (
            <ModuleView
              module={m}
              moduleName={props.moduleName}
              page={props.page}
            />
          )}
        </For>
      </Disclosure>
    </section>
  );
}

function ModuleView(props: {
  module: ModuleSection;
  moduleName: NameOf;
  page: PageApi;
}): JSX.Element {
  const m = () => props.module;
  // The heading sticks under the group's (D-401): its height places
  // the entries when j / k scrolls.
  let section: HTMLElement | undefined;
  let h3: HTMLElement | undefined;
  onMount(() => {
    if (section !== undefined && h3 !== undefined)
      onCleanup(trackHeight(h3, section, "--changes-h3-h"));
  });
  return (
    <section class="change-module" ref={(el) => (section = el)}>
      <h3 ref={(el) => (h3 = el)}>
        <A href={docsHref(m().side, m().ref)}>
          {props.moduleName(m().ref, m().side)}
        </A>{" "}
        <span class="change-path">{m().path}</span>
      </h3>
      <For each={m().notices}>
        {(n) => (
          <p class="change-notice">
            {sharedKeysText(idName(n.id), n.base, n.head)}
          </p>
        )}
      </For>
      <For each={m().items}>
        {(it) => (
          <ItemView item={it} moduleName={props.moduleName} page={props.page} />
        )}
      </For>
    </section>
  );
}

function ItemView(props: {
  item: Item;
  moduleName: NameOf;
  page: PageApi;
}): JSX.Element {
  const entry = () =>
    props.item.kind === "entry" ? props.item.entry : undefined;
  const bundle = () =>
    props.item.kind === "bundle" ? props.item.bundle : undefined;
  return (
    <Show
      when={bundle()}
      fallback={
        <Show when={entry()}>
          {(e) => (
            <Entry
              entry={e()}
              moduleName={props.moduleName}
              page={props.page}
            />
          )}
        </Show>
      }
    >
      {(b) => (
        <BundleView
          bundle={b()}
          moduleName={props.moduleName}
          page={props.page}
        />
      )}
    </Show>
  );
}

// Instances of one type (D-405): a closed section, the button in its
// heading the toggle (Tab stop, D-45; D-408). The members are plain
// entries inside. No actions row: 1 2 4 y and Copy location use the
// first member.
function BundleView(props: {
  bundle: Bundle;
  moduleName: NameOf;
  page: PageApi;
}): JSX.Element {
  const titleId = createUniqueId();
  const b = () => props.bundle;
  const first = () => b().members[0];
  let section: HTMLElement | undefined;
  // Set once: then it's the reader's (kept in ui.expanded).
  const open = untrack(() => props.page.ui().expanded.includes(b().key));
  return (
    <section
      class="change-entry change-bundle"
      tabindex="-1"
      aria-labelledby={titleId}
      data-key={b().key}
      data-location={(() => {
        const f = first();
        return f === undefined ? undefined : entryLocation(f);
      })()}
      ref={(el) => (section = el)}
      onKeyDown={(ev) => {
        // Enter on the bundle itself: open or close it.
        if (ev.key !== "Enter" || ev.target !== section) return;
        if (ev.altKey || ev.ctrlKey || ev.metaKey || ev.shiftKey) return;
        ev.preventDefault();
        toggleBundle(section);
      }}
    >
      <Disclosure
        level={4}
        open={open}
        headingClass="change-title-row"
        onToggle={(o) => props.page.setBundle(b().key, o)}
        title={
          <>
            {/* The region's name: the title, not the labels. */}
            <span class="change-title" id={titleId}>
              {bundleTitle(b().kind, b().subject, b().members.length)}
            </span>{" "}
            <span class="change-bundle-labels">{b().labels.join(", ")}</span>
          </>
        }
      >
        <For each={b().members}>
          {(e) => (
            <Entry
              entry={e}
              moduleName={props.moduleName}
              page={props.page}
              level={5}
            />
          )}
        </For>
      </Disclosure>
    </section>
  );
}

function Entry(props: {
  entry: ShownEntry;
  moduleName: NameOf;
  page: PageApi;
  // h5 inside an instance bundle (D-405); else h4.
  level?: 4 | 5;
}): JSX.Element {
  const titleId = createUniqueId();
  const regionId = createUniqueId();
  const e = () => props.entry;
  const main = () => mainRef(e());
  const key = () => entryKey(e());
  const own = () => entryOwnHash(e());
  let section: HTMLElement | undefined;
  const base = useResolvedPath(() => "/");
  const location = useLocation();
  const title = () => (main() === undefined ? "" : entryTitle(main()!));
  // A new hash: the URL takes it and the page's hash effect focuses
  // the entry. Focusing here too would queue a second, later focus that
  // can take focus back after a quick Tab (seen in WebKit). The same
  // hash again changes no URL: focus it here.
  const onTitleClick = (ev: MouseEvent) => {
    if (!plainClick(ev)) return;
    const r = main();
    const at = parseEntryHash(location.hash);
    const here =
      r !== undefined &&
      at !== undefined &&
      at.ref === r.modules[0] &&
      at.id === r.id;
    if (r !== undefined && !here) props.page.goHash(own() ?? "");
    else if (section !== undefined) props.page.landOn(section);
  };
  const flags = () => entryFlags(e(), props.moduleName);
  // No + where the head shows the whole change (D-418).
  const withDiff = () => hasEntryDiff(e());
  const expanded = () => props.page.diffShown(key());
  const hint = useKeyHint("source", () =>
    expanded() ? changesTexts.hideDiff : changesTexts.showDiff,
  );
  // Docs, source and diff at the declaration (D-11): head's, base's
  // for a removed one.
  const diffLink = useDiffLink();
  const links = () => entryLinks(e(), diffLink);
  const docsHint = useKeyHint("docsView");
  const sourceHint = useKeyHint("sourceView");
  const diffHint = useKeyHint("diffView");
  const copyHint = useKeyHint("copy");
  const copiedText = () => entryCopyText(e(), props.moduleName);
  let sourceLink: HTMLAnchorElement | undefined;
  return (
    <section
      class="change-entry"
      tabindex="-1"
      aria-labelledby={titleId}
      data-ref={main()?.modules[0]}
      data-id={main()?.id}
      data-key={key()}
      data-location={entryLocation(e())}
      data-no-diff={withDiff() ? undefined : ""}
      ref={(el) => (section = el)}
      onKeyDown={(ev) => {
        // Enter on the entry itself: its source (D-11).
        if (ev.key !== "Enter" || ev.target !== section) return;
        if (ev.altKey || ev.ctrlKey || ev.metaKey || ev.shiftKey) return;
        if (sourceLink === undefined) return;
        ev.preventDefault();
        sourceLink.click();
      }}
    >
      <div class="change-title-row">
        <Dynamic
          component={props.level === 5 ? "h5" : "h4"}
          class="change-title"
          id={titleId}
        >
          {/* A permalink: Tab reaches every entry this way (D-45). */}
          {/* Plain: the router's <A> ignores the hash, so every title
              would be "current". */}
          <a
            href={withBase(base(), props.page.hrefOf(own() ?? ""))}
            on:click={onTitleClick}
          >
            {title()}
          </a>
        </Dynamic>
        <For each={flags()}>{(f) => <FlagView flag={f} />}</For>
      </div>
      <ChangeHead entry={e()} />
      <Show when={hasNoMarks(e()) ? main() : undefined}>
        {(r) => <p class="change-note">{noMarksNote(r().kind)}</p>}
      </Show>
      <p class="change-actions">
        <Show when={withDiff()}>
          <button
            type="button"
            class="change-action change-diff-toggle"
            aria-expanded={expanded()}
            aria-controls={regionId}
            aria-label={`${expanded() ? changesTexts.hideDiff : changesTexts.showDiff} of ${title()}`}
            data-glyph={expanded() ? "\u2212" : "+"}
            data-tip={hint().tip}
            aria-keyshortcuts={hint().shortcuts}
            onClick={() => props.page.toggleDiff(key())}
          />
        </Show>
        <Show when={links()}>
          {(l) => (
            <>
              <A
                class="change-link change-docs"
                href={l().docs}
                aria-label={`${changesTexts.docs}: ${title()}`}
                data-tip={docsHint().tip}
                aria-keyshortcuts={docsHint().shortcuts}
              >
                {changesTexts.docs}
              </A>
              <A
                class="change-link change-source"
                href={l().source}
                state={{ codeJump: true }}
                aria-label={`${changesTexts.source}: ${title()}`}
                data-tip={sourceHint().tip}
                aria-keyshortcuts={sourceHint().shortcuts}
                ref={(el: HTMLAnchorElement) => (sourceLink = el)}
              >
                {changesTexts.source}
              </A>
              <Show when={l().diff}>
                {(d) => (
                  <A
                    class="change-link change-diff"
                    href={d()}
                    state={{ codeJump: true }}
                    aria-label={`${changesTexts.diff}: ${title()}`}
                    data-tip={diffHint().tip}
                    aria-keyshortcuts={diffHint().shortcuts}
                  >
                    {changesTexts.diff}
                  </A>
                )}
              </Show>
            </>
          )}
        </Show>
        <Show when={canSplit(e())}>
          <button
            type="button"
            class="change-action"
            onClick={() => props.page.split(e())}
          >
            {changesTexts.split}
          </button>
        </Show>
        <Show when={e().half !== undefined}>
          <button
            type="button"
            class="change-action"
            onClick={() => props.page.pairAgain(e())}
          >
            {changesTexts.pairAgain}
          </button>
        </Show>
        <Show when={copiedText()}>
          {(t) => (
            <CopyButton
              text={copiedText}
              label={copyOf(t())}
              keyHint={copyHint()}
            />
          )}
        </Show>
      </p>
      <div id={regionId}>
        {/* An old history entry may have it open: it shows none. */}
        <Show when={withDiff() && expanded()}>
          <DeclDiff
            entry={e()}
            title={title()}
            generation={props.page.generation()}
            sourceOf={props.page.sourceOf}
            fetchDecl={props.page.fetchDecl}
          />
        </Show>
      </div>
    </section>
  );
}

function FlagView(props: { flag: Flag }): JSX.Element {
  const keys = useKeys();
  const id = createUniqueId();
  const inferred = () =>
    props.flag.kind === "inferred" ? props.flag : undefined;
  return (
    <Show
      when={inferred()}
      fallback={<span class="change-flag">{props.flag.text}</span>}
    >
      {(f) => (
        <>
          <button
            type="button"
            class="change-flag change-inferred"
            data-tip={f().tip}
            aria-describedby={id}
            onClick={() => keys?.say(f().tip)}
          >
            {f().text}
          </button>
          <Reason id={id} why={f().tip} />
        </>
      )}
    </Show>
  );
}
