// The Changes view: /<token>/changes[#<ref>@<decl>] (SPEC §4.6,
// D-388). The declarations the diff touches, grouped by class, then
// module. Both sides on one page: no side in the URL.
import { A, useLocation, useNavigate, useResolvedPath } from "@solidjs/router";
import {
  createEffect,
  createMemo,
  createUniqueId,
  For,
  type JSX,
  Match,
  on,
  onCleanup,
  Show,
  Switch,
  untrack,
} from "solid-js";
import type { ChangeEntry, ChangesNotice, DeclRef } from "../api/changes";
import { docsHref } from "../api/module";
import { lastFocus } from "../copy/lastFocus";
import { notDiffMode } from "../diff/words";
import { Signature } from "../docs/Code";
import { type Links, LinksContext } from "../docs/links";
import { withBase } from "../files/paths";
import { stepSection } from "../keys/docsKeys";
import { plainClick } from "../keys/plainClick";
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
import { useSession } from "../session";
import { Reason } from "../ui/Reason";
import {
  closedGroups,
  entryFlags,
  entryOwnHash,
  entryLocation,
  entryTitle,
  type Flag,
  type Group,
  groupEntries,
  hasNoMarks,
  idName,
  type MainSide,
  mainRef,
  markSet,
  moduleRank,
  type ModuleSection,
  openByCount,
  parseEntryHash,
} from "./entries";
import { useChanges } from "./store";
import {
  changesTexts,
  groupTitles,
  moduleMovedText,
  noMarksNote,
  pendingText,
  renamesSkippedText,
  sharedKeysText,
  summaryText,
} from "./words";

const entrySel = "section.change-entry";

// Heads here have no links (SPEC §4.6: the view stays a summary).
const noLinks: Links = {
  decl: () => undefined,
  module: () => "",
  outer: () => undefined,
  live: false,
  token: (t) => t,
  name: (n) => n,
};

// Open its group, then focus it: next frame, as WebKit doesn't focus
// inside a just-opened details.
function focusEntry(el: HTMLElement): void {
  for (let d = el.closest("details"); d !== null;) {
    d.open = true;
    d = d.parentElement?.closest("details") ?? null;
  }
  requestAnimationFrame(() => {
    el.scrollIntoView({ block: "start" });
    el.focus({ preventScroll: true });
  });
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
  const changes = useChanges();
  const modules = useModules();
  const location = useLocation();
  let root: HTMLElement | undefined;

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
  const grouped = createMemo(() => {
    const r = ready();
    if (r === undefined) return undefined;
    const head = modules.ok();
    const base = modules.other();
    const rank = moduleRank(
      head === undefined ? undefined : moduleOrder(head),
      base === undefined ? undefined : moduleOrder(base),
    );
    return groupEntries(r.entries, r.notices, rank);
  });
  const moduleName = (ref: string, side: MainSide): string => {
    const head = modules.byRef().get(ref)?.name;
    const base = modules.otherByRef()?.get(ref)?.name;
    return (side === "base" ? (base ?? head) : (head ?? base)) ?? ref;
  };

  // Keys and header (D-379, D-388). Docs, Source and Diff of an entry
  // come with T10.
  const step = (dir: 1 | -1) => () =>
    (root !== undefined && stepSection(root, dir, entrySel)) ||
    changesTexts.noMore;
  useKeyActions({
    next: step(1),
    prev: step(-1),
    nextChange: step(1),
    prevChange: step(-1),
  });
  useViewLinks({
    current: "changes",
    docs: () => undefined,
    source: () => undefined,
    diff: () => undefined,
    changes: () => changesPath,
  });
  useFileSteps(() => changesTexts.notHere);
  useSideTarget(() => ({ kind: "both-off", why: changesTexts.bothSides }));
  const focus = lastFocus(() => root, entrySel);
  useCopyLocation(() => focus.get()?.dataset.location ?? { say: noLocation });

  // A hash names an entry: open its group and focus it.
  createEffect(
    on([grouped, () => location.hash], ([g, hash]) => {
      if (g === undefined || hash === "") return;
      const want = parseEntryHash(hash);
      const frame = requestAnimationFrame(() => {
        const el =
          want === undefined
            ? undefined
            : [...(root?.querySelectorAll<HTMLElement>(entrySel) ?? [])].find(
                (e) => e.dataset.ref === want.ref && e.dataset.id === want.id,
              );
        if (el === undefined) keys?.say(changesTexts.notFound);
        else focusEntry(el);
      });
      onCleanup(() => cancelAnimationFrame(frame));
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
                  {g().entries === 0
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
                      open={openByCount(g().entries)}
                      moduleName={moduleName}
                    />
                  )}
                </For>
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
}): JSX.Element {
  // Entries only: the groups add up to the summary.
  const count = () =>
    props.group.modules.reduce((n, m) => n + m.entries.length, 0);
  // Set once: then it's the reader's.
  const open = untrack(
    () => props.open && !closedGroups.has(props.group.change),
  );
  return (
    <details class="change-group" data-change={props.group.change} open={open}>
      <summary>
        <h2>
          {groupTitles[props.group.change]} ({count()})
        </h2>
      </summary>
      <For each={props.group.moved}>
        {(n) => <Notice notice={n} moduleName={props.moduleName} />}
      </For>
      <For each={props.group.modules}>
        {(m) => <ModuleView module={m} moduleName={props.moduleName} />}
      </For>
    </details>
  );
}

function ModuleView(props: {
  module: ModuleSection;
  moduleName: NameOf;
}): JSX.Element {
  const m = () => props.module;
  return (
    <section class="change-module">
      <h3>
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
      <For each={m().entries}>
        {(e) => <Entry entry={e} moduleName={props.moduleName} />}
      </For>
    </section>
  );
}

function Entry(props: { entry: ChangeEntry; moduleName: NameOf }): JSX.Element {
  const titleId = createUniqueId();
  const e = () => props.entry;
  const main = () => mainRef(e());
  const own = () => entryOwnHash(e());
  let section: HTMLElement | undefined;
  const navigate = useNavigate();
  const base = useResolvedPath(() => "/");
  const location = useLocation();
  const href = () => changesPath + (own() ?? "");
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
    if (r !== undefined && !here) navigate(href());
    else if (section !== undefined) focusEntry(section);
  };
  const flags = () => entryFlags(e(), props.moduleName);
  const twoHeads = () =>
    e().change === "signature" &&
    !hasNoMarks(e()) &&
    e().base?.code != null &&
    e().head?.code != null;
  return (
    <section
      class="change-entry"
      tabindex="-1"
      aria-labelledby={titleId}
      data-ref={main()?.modules[0]}
      data-id={main()?.id}
      data-location={entryLocation(e())}
      ref={(el) => (section = el)}
    >
      <div class="change-title-row">
        <h4 class="change-title" id={titleId}>
          {/* A permalink: Tab reaches every entry this way (D-45). */}
          {/* Plain: the router's <A> ignores the hash, so every title
              would be "current". */}
          <a href={withBase(base(), href())} on:click={onTitleClick}>
            {main() === undefined ? "" : entryTitle(main()!)}
          </a>
        </h4>
        <For each={flags()}>{(f) => <FlagView flag={f} />}</For>
      </div>
      <Show
        when={twoHeads()}
        fallback={
          <Show when={main()}>
            {(r) => <Head decl={r()} glyph={undefined} />}
          </Show>
        }
      >
        <Head decl={e().base!} glyph="before" />
        <Head decl={e().head!} glyph="after" />
      </Show>
      <Show when={hasNoMarks(e()) ? main() : undefined}>
        {(r) => <p class="change-note">{noMarksNote(r().kind)}</p>}
      </Show>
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

// One side's head. glyph: − before, + after; none for the only head.
function Head(props: {
  decl: DeclRef;
  glyph: "before" | "after" | undefined;
}): JSX.Element {
  const code = () => props.decl.code ?? [];
  const marks = () => markSet(props.decl);
  return (
    <Show when={code().length > 0}>
      <div
        class="change-head"
        classList={{
          "change-head-before": props.glyph === "before",
          "change-head-after": props.glyph === "after",
        }}
      >
        <span class="change-glyph" aria-hidden="true">
          {props.glyph === "before" ? "−" : props.glyph === "after" ? "+" : ""}
        </span>
        <Show when={props.glyph}>
          {(g) => (
            <span class="sr-only">
              {g() === "before" ? changesTexts.before : changesTexts.after}
            </span>
          )}
        </Show>
        <Signature code={code()} marks={marks()} />
      </div>
    </Show>
  );
}
