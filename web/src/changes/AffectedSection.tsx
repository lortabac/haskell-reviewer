// Affected (not modified): the last section of the Changes view (SPEC
// §4.6, D-393, D-394). Closed at first. The first open asks
// api/changes/affected; while the answer is partial it asks again on
// either side's indexing events, only while open. Not a j / k / n / p
// stop. Its headings stick as the groups' do (D-401).
import { A } from "@solidjs/router";
import {
  createComputed,
  createEffect,
  createSignal,
  createUniqueId,
  For,
  type JSX,
  Match,
  on,
  onCleanup,
  onMount,
  Show,
  Switch,
  untrack,
} from "solid-js";
import { createStore, reconcile } from "solid-js/store";
import { type Affected, affectedUrl, decodeAffected } from "../api/affected";
import { getJson, type Result } from "../api/client";
import { docsHref } from "../api/module";
import { useGeneration } from "../events/generation";
import { type Answered, createRefetchLoop } from "../events/refetchLoop";
import { lineHref } from "../files/paths";
import { Disclosure } from "../ui/Disclosure";
import { Reason } from "../ui/Reason";
import { keepClosedInView, trackHeight } from "../ui/stickyHeight";
import {
  groupUsers,
  type ShownUser,
  type UserModule,
  useText,
} from "./affected";
import { entryHash, entryTitle, type MainSide } from "./entries";
import { affectedCountText, affectedTexts, changesTexts } from "./words";

type Ready = Extract<Affected, { kind: "ready" }>;

type State =
  { kind: "loading" } | { kind: "failed" } | { kind: "ready"; value: Ready };

export interface AffectedProps {
  // Open at first (Back to the page).
  open: boolean;
  onToggle: (open: boolean) => void;
  rank: (ref: string) => number;
  moduleName: (ref: string, side: MainSide) => string;
  // An entry's hash: its URL, and a plain click on it.
  entryHref: (hash: string) => string;
  goEntry: (hash: string, ev: MouseEvent) => void;
  // A plain click on a user's docs or source link (D-403).
  onFollow: (key: string) => void;
  // Back to the page from a user's link: its key. onRestore gets its
  // row once drawn, or undefined if a complete answer lacks it. Once.
  restoreUser: string | undefined;
  onRestore: (el: HTMLElement | undefined) => void;
}

export function AffectedSection(props: AffectedProps): JSX.Element {
  const tipId = createUniqueId();
  const gen = useGeneration();
  const [open, setOpen] = createSignal(untrack(() => props.open));
  const [state, setState] = createSignal<State>({ kind: "loading" });
  const ready = () => {
    const s = state();
    return s.kind === "ready" ? s.value : undefined;
  };
  // The rows, by key: a new answer keeps the rows that stay (and the
  // focus in them), as refs' groups.
  const [rows, setRows] = createStore<{ modules: UserModule[] }>({
    modules: [],
  });
  createComputed(() => {
    const a = ready();
    const g = a === undefined ? [] : groupUsers(a.users, props.rank);
    setRows("modules", reconcile(g, { key: "key" }));
  });
  // Asking while open, until an answer is complete. Closed: no asking.
  const asking = () => open() && (ready()?.partial ?? true);
  const take = (r: Result<Affected>): Answered | undefined => {
    if (r.kind !== "ok") {
      if (untrack(state).kind !== "ready") setState({ kind: "failed" });
      return undefined;
    }
    const a = r.value;
    gen.seen(a.generation);
    // Changes not all indexed yet: ask again on the next events.
    if (a.kind === "pending")
      return { generation: a.generation, partial: true };
    setState({ kind: "ready", value: a });
    return { generation: a.generation, partial: a.partial };
  };
  let section: HTMLElement | undefined;
  let h2: HTMLElement | undefined;
  onMount(() => {
    if (section !== undefined && h2 !== undefined)
      onCleanup(trackHeight(h2, section, "--changes-sum-h"));
  });
  // Back to a followed user: wait for an answer that draws its row.
  let want = untrack(() => props.restoreUser);
  createEffect(
    on(ready, (a) => {
      if (want === undefined || a === undefined) return;
      // Next frame: the rows are drawn and a just-opened panel shows.
      const f = requestAnimationFrame(() => {
        const k = want;
        if (k === undefined) return;
        const el = [
          ...(section?.querySelectorAll<HTMLElement>("li.affected-user") ?? []),
        ].find((x) => x.dataset.key === k);
        if (el === undefined && a.partial) return;
        want = undefined;
        props.onRestore(el);
      });
      onCleanup(() => cancelAnimationFrame(f));
    }),
  );
  return (
    <section class="changes-affected" ref={(el) => (section = el)}>
      {/* The tip on the button: hover and keyboard focus show it, Esc
          hides it (ui/tips.ts). */}
      <Disclosure
        level={2}
        open={untrack(open)}
        headingRef={(el) => (h2 = el)}
        buttonAttrs={{
          "aria-describedby": tipId,
          "data-tip": affectedTexts.heuristicTip,
        }}
        title={
          <>
            {affectedTexts.title}{" "}
            <span class="change-flag changes-heuristic">
              {affectedTexts.heuristic}
            </span>
          </>
        }
        onToggle={(o) => {
          if (section !== undefined) keepClosedInView(section, o);
          // Asked again: say so, not the old failure.
          if (o && untrack(state).kind === "failed")
            setState({ kind: "loading" });
          setOpen(o);
          props.onToggle(o);
        }}
      >
        <Reason id={tipId} why={affectedTexts.heuristicTip} />
        <Show when={asking()}>
          <Fetcher take={take} />
        </Show>
        <Switch>
          <Match when={state().kind === "failed" && ready() === undefined}>
            <p>{affectedTexts.failed}</p>
          </Match>
          <Match when={ready()}>
            {(a) => (
              <>
                <p class="changes-affected-summary">
                  {a().total === 0
                    ? affectedTexts.none
                    : affectedCountText(a().users.length, a().total)}
                </p>
                <Show when={a().partial}>
                  <p class="refs-partial">
                    <span class="refs-badge">{affectedTexts.partial}</span>{" "}
                    {affectedTexts.stillIndexing}
                  </p>
                </Show>
                <For each={rows.modules}>
                  {(m) => <ModuleView module={m} page={props} />}
                </For>
              </>
            )}
          </Match>
          <Match when={true}>
            <p>{affectedTexts.loading}</p>
          </Match>
        </Switch>
      </Disclosure>
    </section>
  );
}

// Owns the loop: mounted while asking, so closing stops it.
function Fetcher(props: {
  take: (r: Result<Affected>) => Answered | undefined;
}): JSX.Element {
  const fetchNow = createRefetchLoop(
    (signal) => getJson(affectedUrl(), decodeAffected, { signal }),
    (r) => props.take(r),
    { sides: ["base", "head"] },
  );
  fetchNow();
  return null;
}

function ModuleView(props: {
  module: UserModule;
  page: AffectedProps;
}): JSX.Element {
  const m = () => props.module;
  // The heading sticks (D-401): its height places the users.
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
          {props.page.moduleName(m().ref, m().side)}
        </A>{" "}
        <Show when={m().path}>
          {(p) => <span class="change-path">{p()}</span>}
        </Show>
      </h3>
      <ul class="affected-users">
        <For each={m().users}>
          {(u) => <UserView user={u} page={props.page} />}
        </For>
      </ul>
    </section>
  );
}

function UserView(props: {
  user: ShownUser;
  page: AffectedProps;
}): JSX.Element {
  const u = () => props.user;
  const title = () => entryTitle(u());
  // The used names' modules are on the user's side; renamed and moved
  // ones end up on head.
  const headName = (ref: string) => props.page.moduleName(ref, "head");
  // A plain click leaves the page (the router's); others open a tab.
  const follow = (ev: MouseEvent) => {
    const other = ev.ctrlKey || ev.metaKey || ev.shiftKey || ev.altKey;
    if (ev.button === 0 && !other) props.page.onFollow(u().key);
  };
  return (
    <li class="affected-user" data-key={u().key} tabindex="-1">
      <p class="affected-title-row">
        <A
          class="affected-title"
          href={docsHref(u().side, u().modules[0] ?? "", u().id)}
          on:click={follow}
        >
          {title()}
        </A>
        <Show when={u().guess}>
          {" "}
          <span class="change-flag">{affectedTexts.guess}</span>
        </Show>
        <Show when={u().path}>
          {(p) => (
            <>
              {" "}
              <A
                class="change-link affected-source"
                href={lineHref(u().side, p(), u().line)}
                state={{ codeJump: true }}
                aria-label={`${changesTexts.source}: ${title()}`}
                on:click={follow}
              >
                {changesTexts.source}
              </A>
            </>
          )}
        </Show>
      </p>
      <p class="affected-uses">
        {affectedTexts.uses}{" "}
        <For each={u().uses}>
          {(x, i) => {
            // A row kept across answers: read the use each time.
            const hash = () => entryHash(x.entry.module, x.entry.id);
            return (
              <>
                {i() > 0 ? ", " : ""}
                <a
                  href={props.page.entryHref(hash())}
                  on:click={(ev) => props.page.goEntry(hash(), ev)}
                >
                  {useText(x, headName)}
                </a>
              </>
            );
          }}
        </For>
      </p>
    </li>
  );
}
