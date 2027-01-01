// The docs view: /<token>/docs/<side>/<ref…>[#<decl>] (SPEC §4.1, §4.2).
import { useLocation, useNavigate, useResolvedPath } from "@solidjs/router";
import {
  createEffect,
  createMemo,
  createResource,
  createSignal,
  For,
  type JSX,
  Match,
  on,
  onCleanup,
  Show,
  Switch,
  untrack,
} from "solid-js";
import { getCbor } from "../api/client";
import {
  type AnyDecl,
  decodeModulePage,
  docsHref,
  type ModulePage as Page,
  type ParsedModule,
  type TextOnlyModule,
} from "../api/module";
import { useDiffLink } from "../diff/link";
import { useAnswerGeneration } from "../events/generation";
import { useGoneHome, useQuietReload } from "../events/ReloadApply";
import { hrefFor, lineHref, withBase } from "../files/paths";
import { usePageSide, useSession } from "../session";
import { pageLinkInfos } from "../source/links";
import {
  currentItem,
  currentSection,
  goToEnd,
  ownOf,
  stepSection,
  topSections,
} from "../keys/docsKeys";
import {
  useCopyLocation,
  useKeyActions,
  useFileSteps,
  changesPath,
  useKeys,
  useViewLinks,
  type ViewTarget,
} from "../keys/KeysProvider";
import { otherTarget } from "../changes/landing";
import { useChanges } from "../changes/store";
import {
  badgeTexts,
  changesTexts,
  movedFromText,
  movedToText,
  noMoreHidden,
  pendingText,
} from "../changes/words";
import { hiddenChanged, movedModule, pageChanges } from "./changeBadges";
import { stepChange } from "./changeSteps";
import { RemovedBlock } from "./RemovedBlock";
import { copyText } from "../copy/clipboard";
import { lastFocus } from "../copy/lastFocus";
import { pushOrigin } from "../source/origin";
import { CopyButton } from "../copy/CopyButton";
import { FileStepButtons } from "../diff/FileStepButtons";
import { location as locationText } from "../copy/names";
import { declCopyText, declLine } from "./copyText";
import { loadingModulesText, useModules } from "../modules/store";
import { useModuleSide } from "../modules/otherModule";
import {
  moduleOrder,
  modulePlace,
  moduleStep,
  moduleStepTexts,
} from "../modules/order";
import { firstCodeLine } from "./source";
import { NotFound } from "../NotFound";
import { PageTitle } from "../PageTitle";
import { usePrefs } from "../prefs/store";
import { refsHref } from "../refs/urls";
import { onReselectAnchor } from "../reselectAnchor";
import { SearchBox } from "../search/SearchBox";
import { createDelay, focusInMain, focusLost } from "../ui/focus";
import { PageBody } from "./Body";
import { body, hiddenCount } from "./sections";
import {
  anchorKey,
  Anchors,
  openStates,
  type PageCtx,
  PageContext,
} from "./context";
import { readable, WarningNotice } from "./Decl";
import { type Links, LinksContext } from "./links";
import { linkFocus } from "./linkFocus";
import { pageIndex, type PageIndex } from "./pageIndex";
import { createPageRefetch } from "./pageRefetch";
import { createPageSource } from "./pageSource";
import { reasonBanner, reasonLine } from "./reasons";
import { DocView } from "./RichText";
import {
  anchorFromHash,
  anchorName,
  apiModuleUrl,
  refFromPathname,
  unescapeHaddock,
} from "./urls";

const noSource = "No source for this module.";

export function DocsView(): JSX.Element {
  const side = usePageSide();
  const location = useLocation();
  const ref = () => refFromPathname(location.pathname, side());
  return (
    <Show when={ref()} keyed fallback={<NotFound />}>
      {(r) => <DocsPage moduleRef={r} />}
    </Show>
  );
}

// One module, by its ref as typed in the URL (kept, D-182): a hash
// change doesn't refetch.
function DocsPage(props: { moduleRef: string }): JSX.Element {
  const side = usePageSide();
  // Read before the old page goes away.
  const fromMain = focusInMain();
  // The body: a partial page skips a refetch with the same bytes
  // (D-293). ModulePage takes it when it mounts; dropped right after
  // (it can be big).
  let bytes: Uint8Array | undefined;
  const takeBytes = () => bytes;
  const [res] = createResource(
    () => props.moduleRef,
    (r) =>
      getCbor(apiModuleUrl(side(), r), decodeModulePage, {
        raw: (b) => {
          bytes = b;
          return undefined;
        },
      }),
  );
  createEffect(
    on(
      () => res.state,
      () => {
        if (res.state === "ready" || res.state === "errored") bytes = undefined;
      },
    ),
  );
  const slow = createDelay(() => res.loading, 300);
  // Only the result for this ref, never a stale one.
  const result = () => (res.state === "ready" ? res() : undefined);
  const page = (): Page | undefined => {
    const r = result();
    return r?.kind === "ok" ? r.value : undefined;
  };
  useAnswerGeneration(() => page()?.generation);
  useGoneHome(
    () => result()?.kind === "not-found",
    () => props.moduleRef,
  );
  // Docs / Source in the header. The path from the tree until the page
  // comes.
  const modules = useModules();
  const diffLink = useDiffLink();
  const pagePath = () => {
    const p = page();
    return p === undefined
      ? modules.byRef().get(props.moduleRef)?.path
      : p.path;
  };
  useViewLinks({
    current: "docs",
    docs: () => docsHref(side(), props.moduleRef),
    source: () => {
      const path = pagePath();
      return path == null ? undefined : hrefFor(side(), path);
    },
    diff: () => {
      const path = pagePath();
      return path == null ? undefined : diffLink(side(), path);
    },
  });
  // ] and [: this side's changed modules, at their top (D-350).
  const stepRef = () =>
    modules.byRef().get(props.moduleRef)?.ref ?? props.moduleRef;
  useFileSteps(
    (dir) => {
      const t = modules.ok();
      if (t === undefined) {
        return modules.loading() ? loadingModulesText : moduleStepTexts.failed;
      }
      const s = side();
      return moduleStep(moduleOrder(t), stepRef(), dir, (r) => docsHref(s, r));
    },
    () => {
      const t = modules.ok();
      return t === undefined
        ? undefined
        : modulePlace(moduleOrder(t), stepRef());
    },
  );
  // b: the module on the other side (ModulePage adds the
  // declaration).
  useModuleSide(
    () => props.moduleRef,
    (s, r) => docsHref(s, r),
  );
  // A link in main took us here: put focus on the new heading, as the
  // old one is gone. Anchors may move it on (ModulePage).
  if (fromMain) {
    createEffect(
      on(result, () => {
        if (focusLost()) {
          document.querySelector<HTMLElement>("#main h1")?.focus();
        }
      }),
    );
  }
  return (
    <>
      {/* Out of the Switch: mounted once per page (D-350's refocus). */}
      <Show when={result()?.kind !== "not-found"}>
        <FileStepButtons />
      </Show>
      <Switch
        fallback={
          <>
            <PageTitle text={props.moduleRef} />
            <h1 class="docs-title" tabindex="-1">
              {props.moduleRef}
            </h1>
            <Show when={result()?.kind === "error"}>
              <p class="docs-error">Couldn't load this module.</p>
            </Show>
            <Show when={result() === undefined && slow()}>
              <p>Loading…</p>
            </Show>
          </>
        }
      >
        <Match when={result()?.kind === "not-found"}>
          <NotFound query={props.moduleRef} />
        </Match>
        <Match when={page()} keyed>
          {(p) =>
            p.parse.kind === "parsed" ? (
              <ModulePage
                page={p}
                parsed={p.parse}
                typedRef={props.moduleRef}
                takeBytes={takeBytes}
              />
            ) : (
              <TextOnlyPage page={p} parse={p.parse} />
            )
          }
        </Match>
      </Switch>
    </>
  );
}

// The file view URL of the module's source at a line, if it has one.
function useSourceHref(
  page: () => Page,
): () => ((line: number) => string) | undefined {
  const side = usePageSide();
  const base = useResolvedPath(() => "/");
  return () => {
    const path = page().path;
    return path === null
      ? undefined
      : (line: number) => withBase(base(), lineHref(side(), path, line));
  };
}

// Package, component and source file.
function Meta(props: { page: Page }): JSX.Element {
  const side = usePageSide();
  const base = useResolvedPath(() => "/");
  const pkg = () => {
    const p = props.page.package;
    if (p === null) return undefined;
    return p.version === null ? p.name : `${p.name} ${p.version}`;
  };
  const parts = createMemo((): JSX.Element[] => {
    const out: JSX.Element[] = [];
    const p = pkg();
    if (p !== undefined) out.push(p);
    if (props.page.component !== null) out.push(props.page.component);
    const path = props.page.path;
    if (path !== null) {
      out.push(
        <>
          <a href={withBase(base(), hrefFor(side(), path))}>{path}</a>
          <CopyButton text={() => path} label={`Copy path ${path}`} />
        </>,
      );
    }
    return out.flatMap((x, i) => (i === 0 ? [x] : [" · ", x]));
  });
  return (
    <Show when={parts().length > 0}>
      <p class="docs-meta">{parts()}</p>
    </Show>
  );
}

// Preprocessor warnings (#warning), as notices.
function CppWarnings(props: { warnings: string[] }): JSX.Element {
  return (
    <For each={props.warnings}>
      {(w) => (
        <div class="docs-notice">
          <p>Preprocessor: {w}</p>
        </div>
      )}
    </For>
  );
}

// A name for the "hidden by Exported only" notice (D-204): an
// instance or family instance reads like "instance Eq (Box a)"
// (readable, Decl.tsx); anything else just has a name.
function anchorLabel(
  d: AnyDecl | undefined,
  fallback: string,
  ix: PageIndex,
): string {
  if (d === undefined) return fallback;
  if ("kind" in d && (d.kind === "instance" || d.kind === "faminst")) {
    return readable(d, ix);
  }
  return d.name ?? fallback;
}

// "Exported only" (D-204): a checkbox, and how many top-level
// declarations it hides, while it's on (instances the rule also hides
// aren't counted here, D-204). The status is mounted (and in the
// accessibility tree) at all times; only its text changes (C4), so a
// screen reader never misses it.
function Toolbar(props: { hidden: number; note?: string }): JSX.Element {
  const prefs = usePrefs();
  const text = () =>
    prefs.exportedOnly() && props.hidden > 0
      ? `${props.hidden} declaration${props.hidden === 1 ? "" : "s"} hidden`
      : "";
  return (
    <div class="docs-toolbar">
      <label class="docs-toolbar-checkbox">
        <input
          type="checkbox"
          checked={prefs.exportedOnly()}
          onChange={(e) => prefs.setExportedOnly(e.currentTarget.checked)}
        />{" "}
        Exported only
      </label>
      <span class="docs-toolbar-status" aria-live="polite">
        {text()}
      </span>
      <Show when={props.note}>
        {(n) => <span class="docs-toolbar-note">{n()}</span>}
      </Show>
    </div>
  );
}

function TextOnlyPage(props: {
  page: Page;
  parse: TextOnlyModule;
}): JSX.Element {
  const source = useSourceHref(() => props.page);
  const line = () => reasonLine(props.parse.reason) ?? 1;
  const keys = useKeys();
  const session = useSession();
  // n / p: nothing to step through here.
  const noChange = () => session.mode === "diff" && badgeTexts.none;
  useKeyActions({
    copy: () => {
      const path = props.page.path;
      if (path === null) return noSource;
      void copyText(path, keys?.say);
      return true;
    },
    nextChange: noChange,
    prevChange: noChange,
  });
  useCopyLocation(() => props.page.path ?? { say: noSource });
  return (
    <>
      <PageTitle text={props.page.ref} />
      <h1 class="docs-title" tabindex="-1">
        {props.page.ref}
      </h1>
      <Meta page={props.page} />
      <div class="docs-notice docs-banner">
        <p>{reasonBanner(props.parse.reason)}</p>
        <Show when={source()}>
          {(href) => (
            <p>
              <a href={href()(line())}>View source</a>
            </p>
          )}
        </Show>
      </div>
      <CppWarnings warnings={props.parse.warnings} />
    </>
  );
}

function ModulePage(props: {
  page: Page;
  parsed: ParsedModule;
  typedRef: string;
  // The page's body, for the refetch. Call once, when mounting.
  takeBytes: () => Uint8Array | undefined;
}): JSX.Element {
  const side = usePageSide();
  const location = useLocation();
  const navigate = useNavigate();
  const prefs = usePrefs();
  const base = useResolvedPath(() => "/");
  const ix = createMemo(() => pageIndex(props.parsed));
  let root: HTMLDivElement | undefined;
  // Partial: asked again while indexing, only links change (D-293).
  // The page is keyed: these props never change.
  /* eslint-disable solid/reactivity */
  const live = props.page.partial
    ? createPageRefetch(
        props.typedRef,
        props.page,
        props.takeBytes(),
        linkFocus(() => root),
      )
    : undefined;
  /* eslint-enable solid/reactivity */
  // Links out of the module, for code tokens and doc names.
  const outerInfos = createMemo(() =>
    pageLinkInfos(
      side(),
      { ref: props.page.ref, typedRef: props.typedRef },
      live?.targets() ?? props.parsed.targets,
      base(),
    ),
  );
  const links: Links = {
    decl: (n) => {
      const id = ix().idOfHandle(n);
      return id === undefined
        ? undefined
        : withBase(base(), docsHref(side(), props.typedRef, id));
    },
    module: (ref, anchor) => withBase(base(), docsHref(side(), ref, anchor)),
    outer: (k) => untrack(outerInfos)[k - 1],
    live: live !== undefined,
    token: (t) => live?.token(t) ?? t,
    name: (n) => live?.name(n) ?? n,
  };
  const header = () => props.parsed.header;
  const name = () => header().name?.value ?? props.page.ref;
  const moduleName = () => header().name?.value ?? "Main";
  const ext = () => props.parsed.extensions;
  // Elements for anchors, by scope and handle (no DOM ids from
  // declaration ids).
  const anchors = new Anchors();
  const instancesOpen = openStates();
  const sourceHref = useSourceHref(() => props.page);
  // The page is keyed: these props never change.
  /* eslint-disable solid/reactivity */
  const source = createPageSource({
    ref: props.page.ref,
    typedRef: props.typedRef,
    path: props.page.path,
    generation: props.page.generation,
    base,
  });
  /* eslint-enable solid/reactivity */
  const b = createMemo(() => body(props.parsed, ix(), prefs.exportedOnly()));
  // Change badges (D-391), diff mode only. Reading the state starts the
  // shared fetch.
  const changes = useChanges();
  const modules = useModules();
  const changed = createMemo(() => {
    const st = changes.state();
    const s = side();
    if (st.kind !== "ready" || s === "tree") return undefined;
    const byRef = modules.byRef();
    return pageChanges(
      st.value.entries,
      s,
      props.page.ref,
      ix(),
      (r) => byRef.get(r)?.name ?? r,
    );
  });
  // The whole module moved: the other side's name.
  const moved = createMemo(() => {
    const st = changes.state();
    const s = side();
    if (st.kind !== "ready" || s === "tree") return undefined;
    const r = movedModule(st.value.notices, s, props.page.ref);
    if (r === undefined) return undefined;
    const name = modules.otherByRef()?.get(r)?.name ?? r;
    return s === "head" ? movedFromText(name) : movedToText(name);
  });
  const changesNote = (): string | undefined => {
    const st = changes.state();
    if (st.kind === "loading") return changesTexts.loading;
    if (st.kind === "pending") return pendingText(st.ready, st.total);
    if (st.kind === "failed") return badgeTexts.failed;
    return undefined;
  };
  // n / p (D-391).
  const changeStep = (dir: 1 | -1) => (): false | string | true => {
    const st = changes.state();
    switch (st.kind) {
      case "browse":
        return false;
      case "loading":
        return changesTexts.loading;
      case "pending":
        return pendingText(st.ready, st.total);
      case "failed":
        return badgeTexts.failed;
      case "ready":
        break;
    }
    const c = changed();
    const r = rootEl();
    if (c === undefined || r === undefined) return false;
    if (c.byHandle.size === 0 && c.removed.length === 0) return badgeTexts.none;
    const openList = (d: HTMLDetailsElement) => {
      const home = Number(d.dataset.home);
      if (!Number.isNaN(home)) instancesOpen(home)[1](true);
      d.open = true;
    };
    if (stepChange(r, dir, openList)) return true;
    const n = hiddenChanged(c.byHandle, ix(), prefs.exportedOnly());
    return n > 0 ? noMoreHidden(n) : changesTexts.noMore;
  };
  // Keys (D-298): the declaration with focus, else the first on screen.
  const rootEl = () => root;
  const keys = useKeys();
  const handleOf = (el: HTMLElement) =>
    ix().byHandle.get(Number(el.dataset.handle));
  useKeyActions({
    nextChange: changeStep(1),
    prevChange: changeStep(-1),
    firstLine: () => {
      const r = rootEl();
      return r !== undefined && goToEnd(topSections(r), "first");
    },
    lastLine: () => {
      const r = rootEl();
      return r !== undefined && goToEnd(topSections(r), "last");
    },
    copy: () => {
      const r = rootEl();
      const item = r === undefined ? undefined : currentItem(r);
      const d = item === undefined ? undefined : handleOf(item);
      const text =
        d === undefined ? undefined : declCopyText(d, ix(), moduleName());
      if (text === undefined) return "Nothing to copy here.";
      void copyText(text, keys?.say);
      return true;
    },
    next: () => {
      const r = rootEl();
      return r !== undefined && stepSection(r, 1);
    },
    prev: () => {
      const r = rootEl();
      return r !== undefined && stepSection(r, -1);
    },
    definition: () => {
      const a = document.activeElement;
      const r = rootEl();
      if (!(a instanceof HTMLAnchorElement) || r === undefined) {
        return "No link here.";
      }
      if (!r.contains(a)) return "No link here.";
      a.click();
      return true;
    },
    references: () => {
      const r = rootEl();
      const item = r === undefined ? undefined : currentItem(r);
      if (item === undefined) return "No declaration here.";
      const link = ownOf<HTMLElement>(item, "a.decl-refs, a.subdecl-refs")[0];
      if (link === undefined) return "No references for this one.";
      // Picked from the scroll, not focus: Back has nothing to keep.
      noSave = !item.contains(document.activeElement);
      try {
        link.click();
      } finally {
        noSave = false;
      }
      return true;
    },
    source: () => {
      const r = rootEl();
      const sec = r === undefined ? undefined : currentSection(r);
      if (sec === undefined) return "No declaration here.";
      const button = ownOf<HTMLElement>(sec, "button.decl-source-toggle")[0];
      if (button === undefined) return "No source for this one.";
      button.click();
      return true;
    },
  });
  // Copy location: the declaration with focus, else the file.
  const focus = lastFocus(rootEl, "li.subdecl, section.decl");
  // Before we leave by refs, source or 2: Back comes to the top-level
  // declaration (D-340). The focused one only, no guess from the
  // scroll.
  const declFocus = lastFocus(rootEl, "section.decl");
  // g r with no focus in a declaration: no entry.
  let noSave = false;
  const topSection = (el: Element): HTMLElement | undefined => {
    const r = rootEl();
    if (r === undefined) return undefined;
    let sec = el.closest<HTMLElement>("section.decl");
    for (;;) {
      const up = sec?.parentElement?.closest<HTMLElement>("section.decl");
      if (up == null || !r.contains(up)) break;
      sec = up;
    }
    return sec !== null && r.contains(sec) ? sec : undefined;
  };
  const saveDecl = (el: Element, to?: string): void => {
    if (noSave) return;
    const sec = topSection(el);
    if (sec === undefined) return;
    const id = ix().idOfHandle(Number(sec.dataset.handle));
    if (id === undefined) return;
    // The URL is at this declaration already, maybe at an item in it,
    // or spelt another way: keep that entry.
    const cur = anchorFromHash(location.hash);
    const d = typeof cur === "string" ? ix().byId.get(cur) : undefined;
    const curEl = d === undefined ? undefined : elementOf(d);
    const here = curEl !== undefined && topSection(curEl) === sec;
    pushOrigin("#" + encodeURIComponent(id), {}, to, here);
  };
  useCopyLocation(() => {
    const path = props.page.path;
    if (path === null) return { say: noSource };
    const item = focus.get();
    const d = item === undefined ? undefined : handleOf(item);
    return d === undefined ? path : locationText(path, declLine(d));
  });
  // The top-level declaration with focus, else the first on screen.
  // The one leave saves first (focus in the header: the last one).
  const declHere = (): AnyDecl | undefined => {
    const r = rootEl();
    const sec =
      declFocus.get() ?? (r === undefined ? undefined : currentSection(r));
    return sec === undefined
      ? undefined
      : ix().byHandle.get(Number(sec.dataset.handle));
  };
  const leaveDecl = () => {
    const sec = declFocus.get();
    if (sec !== undefined) saveDecl(sec);
  };
  // b: the same declaration on the other side (D-349). Missing there:
  // that page's notice.
  useModuleSide(
    () => props.typedRef,
    (s, r) => docsHref(s, r),
    (s, r) => {
      const d = declHere();
      const id = d === undefined ? undefined : ix().idOfHandle(d.n);
      return { href: docsHref(s, r, id ?? null) };
    },
    leaveDecl,
  );
  // 2: the source at the declaration with focus, else the first on
  // screen.
  const diffLink = useDiffLink();
  // 4: the diff at the line of the item with focus, else of the first
  // declaration on screen (D-391). None: the file's diff.
  const diffAt = () => {
    const path = props.page.path;
    const s = side();
    if (path === null || s === "tree") return undefined;
    const r = rootEl();
    const item =
      focus.get() ?? (r === undefined ? undefined : currentSection(r));
    const d = item === undefined ? undefined : handleOf(item);
    if (d === undefined) return undefined;
    const href = diffLink(s, path, { side: s, line: declLine(d) });
    return href === undefined ? undefined : { href, state: { codeJump: true } };
  };
  // 3: the entry of the item with focus (else the first declaration
  // on screen), or of the declaration around it. A Removed item: its
  // own. None: the top of Changes, with words once the answer is in.
  const removedItem = (): HTMLElement | undefined => {
    const li = document.activeElement?.closest<HTMLElement>(
      "li[data-change-hash]",
    );
    return li != null && rootEl()?.contains(li) === true ? li : undefined;
  };
  const changesAt = (): ViewTarget => {
    const r = rootEl();
    const li = removedItem();
    if (li !== undefined) {
      return { href: changesPath + (li.dataset.changeHash ?? "") };
    }
    let el: Element | null | undefined =
      focus.get() ?? (r === undefined ? undefined : currentSection(r));
    while (el != null && r?.contains(el) === true) {
      const d = el instanceof HTMLElement ? handleOf(el) : undefined;
      const b = d === undefined ? undefined : changed()?.byHandle.get(d.n);
      if (b !== undefined) return { href: changesPath + b.hash };
      el = el.parentElement?.closest("li.subdecl, section.decl");
    }
    // The file's line in Other changes, if any (D-429).
    const path = props.page.path;
    const other =
      path === null
        ? undefined
        : otherTarget(changes.state(), side(), path, true);
    if (other !== undefined) return other;
    return changed() === undefined
      ? { href: changesPath }
      : { href: changesPath, words: changesTexts.noChangeHere };
  };
  // The same declaration, by its id. At the top (the title on screen,
  // no declaration focused): the top.
  const here = (): ViewTarget => {
    const title = rootEl()?.querySelector("h1");
    if (
      declFocus.get() === undefined &&
      title != null &&
      title.getBoundingClientRect().bottom > 0
    ) {
      return { href: docsHref(side(), props.typedRef) };
    }
    const d = declHere();
    const id = d === undefined ? undefined : ix().idOfHandle(d.n);
    return { href: docsHref(side(), props.typedRef, id ?? null) };
  };
  // The way back from Changes (D-428): the item with focus, a nested
  // one too. A Removed item is not on this side: none, its entry's docs.
  const ownPlace = (): ViewTarget | null => {
    if (removedItem() !== undefined) return null;
    const item = focus.get();
    const d = item === undefined ? undefined : handleOf(item);
    const id = d === undefined ? undefined : ix().idOfHandle(d.n);
    return id === undefined
      ? here()
      : { href: docsHref(side(), props.typedRef, id) };
  };
  useViewLinks({
    current: "docs",
    docs: () => docsHref(side(), props.typedRef),
    source: () => {
      const path = props.page.path;
      return path === null ? undefined : hrefFor(side(), path);
    },
    diff: () => {
      const path = props.page.path;
      return path === null ? undefined : diffLink(side(), path);
    },
    at: (to) => {
      const path = props.page.path;
      if (to === "changes") return changesAt();
      if (to === "diff") return diffAt();
      if (to === "docs") return ownPlace();
      if (path === null) return undefined;
      const d = declHere();
      const line =
        d !== undefined && "source" in d ? firstCodeLine(d.source) : undefined;
      return line === undefined
        ? { href: hrefFor(side(), path) }
        : { href: lineHref(side(), path, line), state: { codeJump: true } };
    },
    leave: leaveDecl,
    // A reload (D-354).
    here,
  });
  const hidden = createMemo(() => hiddenCount(props.parsed));
  const ctx: PageCtx = {
    get ix() {
      return ix();
    },
    get moduleName() {
      return moduleName();
    },
    get sourceHref() {
      return sourceHref();
    },
    anchors,
    instancesOpen,
    get exportedOnly() {
      return prefs.exportedOnly();
    },
    get marks() {
      return b().mode !== "B";
    },
    refsHref: (d) => {
      const id = d.name === null ? undefined : ix().idOfHandle(d.n);
      return id === undefined || id.startsWith("inst:")
        ? undefined
        : withBase(base(), refsHref(side(), props.page.ref, id));
    },
    wantSource: source.want,
    highlight: source.highlight,
    changeOf: (n) => changed()?.byHandle.get(n),
    changeHref: (c) => withBase(base(), changesPath + c.hash),
  };
  // The element of a declaration. In an instance list if it or a
  // parent is an instance with a home (opened first); else in the main
  // flow. A nested one not drawn: the nearest parent that is.
  const elementOf = (d: AnyDecl): HTMLElement | undefined => {
    const i = ix();
    let home: AnyDecl | undefined;
    for (let x: AnyDecl | undefined = d; x !== undefined; x = i.parentOf(x)) {
      home = b().homes.get(x.n);
      if (home !== undefined) break;
    }
    if (home !== undefined) instancesOpen(home.n)[1](true);
    const near = (scope: string, from: AnyDecl) => {
      for (let x: AnyDecl | undefined = from; x; x = ix().parentOf(x)) {
        const el = anchors.get(anchorKey(scope, x.n));
        if (el !== undefined) return el;
      }
      return undefined;
    };
    return home === undefined
      ? near("", d)
      : (near(`${home.n}/`, d) ?? near("", home));
  };
  // An anchor this page has no declaration for, and one it has but
  // "exported only" hides (a different notice, D-204): kept apart so
  // toggling can clear one without the other.
  const [missing, setMissing] = createSignal<string>();
  const [hiddenAnchor, setHiddenAnchor] = createSignal<string>();
  // move: "focus" scrolls there and focuses it; "scroll" only scrolls
  // (a reload with focus outside main, D-354); "none" on a toggle
  // (recompute only, D-204): scrolling or moving focus away from what
  // the user was doing would be rude.
  const go = (hash: string, move: "focus" | "scroll" | "none") => {
    const a = anchorFromHash(hash);
    if (a === null) {
      setMissing(undefined);
      setHiddenAnchor(undefined);
      return;
    }
    if (typeof a !== "string") {
      setHiddenAnchor(undefined);
      setMissing(hash.slice(1));
      return;
    }
    const d = ix().byId.get(a);
    if (d !== undefined) {
      const el = elementOf(d);
      if (el === undefined) {
        // Known, but not drawn. Only call it "hidden by Exported
        // only" when that's on (C9): off, it's not why, so the
        // generic notice (D-183) is the honest one.
        if (prefs.exportedOnly()) {
          setMissing(undefined);
          setHiddenAnchor(a);
        } else {
          setHiddenAnchor(undefined);
          setMissing(a);
        }
        return;
      }
      setMissing(undefined);
      setHiddenAnchor(undefined);
      if (move !== "none") {
        el.scrollIntoView({ block: "start" });
        if (move === "focus") el.focus({ preventScroll: true });
      }
      return;
    }
    // Haddock's anchors (v:x, t:T), as in module links: our id
    // instead, in place (D-182).
    const m = /^([vt]):(.+)$/s.exec(a);
    if (m !== null) {
      const names = m[1] === "v" ? ix().byName.value : ix().byName.type;
      const raw = m[2] ?? "";
      // As written, else with Haddock's escapes decoded.
      const unescaped = unescapeHaddock(raw);
      const found =
        names.get(raw) ??
        (unescaped === undefined ? undefined : names.get(unescaped));
      if (found !== undefined) {
        navigate(docsHref(side(), props.typedRef, ix().idOf(found)), {
          replace: true,
          scroll: false,
        });
        return;
      }
    }
    setHiddenAnchor(undefined);
    setMissing(a);
  };
  // After the router: it scrolls to the top on a hash it has no
  // element for. A reload landing takes focus only if main had it
  // (D-354).
  let quiet = useQuietReload()(untrack(() => location.state));
  createEffect(
    on(
      () => location.hash,
      (hash) => {
        const move = quiet ? "scroll" : "focus";
        quiet = false;
        const frame = requestAnimationFrame(() => go(hash, move));
        onCleanup(() => cancelAnimationFrame(frame));
      },
    ),
  );
  // A search result (any SearchBox, header included) can be the
  // declaration already at the top of the URL: the router ignores a
  // link to its own URL, so nothing above would re-run `go`. Same
  // fix as `inPage` below, for a picker outside this page (C7).
  // eslint-disable-next-line solid/reactivity -- a window event, go() is always current
  onCleanup(onReselectAnchor((hash) => go(hash, "focus")));
  // Toggling "exported only" can show or hide the current anchor's
  // element: re-resolve, but never move focus or scroll (D-204).
  createEffect(
    on(
      () => prefs.exportedOnly(),
      () => {
        const frame = requestAnimationFrame(() => go(location.hash, "none"));
        onCleanup(() => cancelAnimationFrame(frame));
      },
      { defer: true },
    ),
  );
  // "Show all": turn the toggle off, then go to the anchor properly.
  // Not a reactive computation (it runs from a click), so no cleanup
  // to register; the frame outlives at most one render.
  const showAll = (hash: string) => {
    prefs.setExportedOnly(false);
    requestAnimationFrame(() => go(hash, "focus"));
  };
  // Links to this page. Two router quirks: it scrolls to the top on a
  // hash it has no element for (one frame, before go), and it ignores
  // a link to the URL it is at, so a second click on a link to the
  // current anchor would do nothing. A native listener runs before the
  // router's one on document: mark the link noscroll, and resolve the
  // anchor again ourselves when the URL won't change.
  const inPage = (event: MouseEvent): void => {
    if (event.button !== 0 || event.metaKey || event.ctrlKey) return;
    if (event.shiftKey || event.altKey) return;
    const a =
      event.target instanceof Element
        ? event.target.closest<HTMLAnchorElement>("a[href]")
        : null;
    if (a === null || a.target !== "") return;
    const url = new URL(a.href, window.location.href);
    if (url.origin !== window.location.origin) return;
    if (url.pathname !== window.location.pathname) {
      if (
        a.matches("a.decl-goto, a.decl-refs, a.subdecl-refs, a.decl-change")
      ) {
        saveDecl(a, url.href);
      }
      return;
    }
    a.setAttribute("noscroll", "");
    if (url.hash !== "" && url.hash === window.location.hash) {
      go(url.hash, "focus");
    }
  };
  return (
    <div class="docs-page" on:click={inPage} ref={(el) => (root = el)}>
      <LinksContext.Provider value={links}>
        <PageContext.Provider value={ctx}>
          <PageTitle
            text={
              name() === props.page.ref
                ? name()
                : `${name()} (${props.page.ref})`
            }
          />
          <div class="copy-host">
            <CopyButton
              text={moduleName}
              label={`Copy module name ${moduleName()}`}
            />
            <h1 class="docs-title" tabindex="-1">
              {name()}
            </h1>
          </div>
          <Show when={missing()} keyed>
            {(a) => (
              <div class="docs-notice decl-missing">
                <p>
                  No declaration <code>{a}</code> in this module, in this
                  snapshot.
                </p>
                <SearchBox initialQuery={anchorName(a)} placement="page" />
              </div>
            )}
          </Show>
          <Show when={hiddenAnchor()} keyed>
            {(a) => {
              const label = anchorLabel(ix().byId.get(a), a, ix());
              return (
                <div class="docs-notice decl-missing">
                  <p>
                    <code>{label}</code> is hidden by Exported only.
                  </p>
                  <button
                    type="button"
                    class="docs-button"
                    onClick={() => showAll(location.hash)}
                  >
                    Show all
                  </button>
                </div>
              );
            }}
          </Show>
          <Meta page={props.page} />
          <Show when={moved()}>
            {(m) => (
              <p class="docs-meta docs-moved">
                <a href={withBase(base(), changesPath)}>{m()}</a>
              </p>
            )}
          </Show>
          <Show when={header().warning}>
            {(w) => <WarningNotice warning={w()} />}
          </Show>
          <CppWarnings warnings={props.parsed.warnings} />
          <Show when={header().haddock}>
            {(h) => <DocView doc={h().doc} level={1} />}
          </Show>
          <p class="docs-meta">
            Language: {ext().language}
            {ext().fromPragmas.length === 0
              ? null
              : `, with ${ext().fromPragmas.join(", ")}`}
          </p>
          <details class="docs-extensions">
            <summary>All extensions in effect ({ext().enabled.length})</summary>
            <ul>
              <For each={ext().enabled}>{(e) => <li>{e}</li>}</For>
            </ul>
          </details>
          <Toolbar hidden={hidden()} note={changesNote()} />
          <PageBody
            parsed={props.parsed}
            body={b()}
            exportedOnly={prefs.exportedOnly()}
          />
          <RemovedBlock items={changed()?.removed ?? []} />
        </PageContext.Provider>
      </LinksContext.Provider>
    </div>
  );
}
