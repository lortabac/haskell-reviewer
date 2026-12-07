// The Changes answer (api/changes, D-386), fetched when first read and
// shared (the Changes view now, docs badges later). While the server
// says pending, it asks again on each side's indexing events (D-286
// pacing). A reload starts over (D-354). Browse mode: no fetch.
import {
  type Accessor,
  createContext,
  createEffect,
  createMemo,
  createSignal,
  type JSX,
  on,
  onCleanup,
  type ParentProps,
  untrack,
  useContext,
} from "solid-js";
import { getCbor } from "../api/client";
import { type Changes, changesUrl, decodeChanges } from "../api/changes";
import {
  useAnswerGeneration,
  useGeneration,
  useReloads,
} from "../events/generation";
import { IndexingContext } from "../events/indexing";
import { refetchStep } from "../events/partialRefetch";
import { useSession } from "../session";
import type { Side } from "../sides";

export type ChangesState =
  | { kind: "browse" }
  | { kind: "loading" }
  | { kind: "pending"; ready: number; total: number }
  | { kind: "ready"; value: Extract<Changes, { kind: "ready" }> }
  | { kind: "failed" };

export interface ChangesApi {
  // Reading it starts the first fetch.
  state: Accessor<ChangesState>;
}

const browse: ChangesApi = { state: () => ({ kind: "browse" }) };

// Browse mode unless a provider says otherwise (tests).
const ChangesContext = createContext<ChangesApi>(browse);

export function useChanges(): ChangesApi {
  return useContext(ChangesContext);
}

const diffSides = ["base", "head"] as const;

export function ChangesProvider(props: ParentProps): JSX.Element {
  const session = useSession();
  const indexing = useContext(IndexingContext);
  const reloads = useReloads();
  const [wanted, setWanted] = createSignal(false);
  const [state, setState] = createSignal<ChangesState>({ kind: "loading" });
  const [generation, setGeneration] = createSignal<number>();
  useAnswerGeneration(generation);
  // Bumped on each fetch: a late answer of an earlier one is dropped.
  let seq = 0;
  let ac: AbortController | undefined;
  let lastAt = 0;
  // Per side, the generation whose "done" was asked for already. A
  // side keeps its old generation's "done" event after a reload: that
  // one must not count for the new one.
  const doneAsked = new Map<Side, number>();
  const gen = useGeneration();
  // A side done now, at the newest generation: a fetch after this
  // counts as its "done" fetch.
  const markDone = (s: Side) => {
    const p = untrack(() => indexing.of(s));
    const newest = untrack(gen.current);
    if (p === undefined || p.ready + p.failed < p.total) return;
    if (newest !== undefined && p.generation < newest) return;
    doneAsked.set(s, p.generation);
  };
  const fetchNow = () => {
    for (const s of diffSides) markDone(s);
    ac?.abort();
    const mine = ++seq;
    const signal = (ac = new AbortController()).signal;
    lastAt = Date.now();
    void getCbor(changesUrl(), decodeChanges, { signal }).then((r) => {
      if (mine !== seq) return;
      if (r.kind !== "ok") {
        setState({ kind: "failed" });
        return;
      }
      const a = r.value;
      const g = untrack(generation);
      // From before a reload: the reload fetches again.
      if (g !== undefined && a.generation < g) return;
      setGeneration(a.generation);
      if (a.kind === "pending") {
        setState({ kind: "pending", ready: a.ready, total: a.total });
      } else setState({ kind: "ready", value: a });
    });
  };
  onCleanup(() => {
    seq++;
    ac?.abort();
  });
  // First read, and each reload after it.
  createEffect(
    on([wanted, reloads], ([w]) => {
      if (!w) return;
      doneAsked.clear();
      setState({ kind: "loading" });
      fetchNow();
    }),
  );
  // Pending: ask again on indexing events of either side (only on
  // events: a new pending answer alone asks nothing), at most once a
  // second, and once when each side is done (D-286, as
  // createRefetchLoop).
  const pending = createMemo(() => state().kind === "pending");
  const onEvent = (s: Side, doneOnly: boolean) => {
    const p = untrack(() => indexing.of(s));
    if (p === undefined || !untrack(pending)) return;
    const step = refetchStep(p, untrack(generation), lastAt, Date.now());
    if (step === "done" && doneAsked.get(s) !== p.generation) fetchNow();
    else if (step === "due" && !doneOnly) fetchNow();
  };
  for (const s of diffSides) {
    createEffect(
      on(
        () => indexing.of(s),
        () => onEvent(s, false),
        { defer: true },
      ),
    );
  }
  // Turning pending: a side may have finished while the fetch ran.
  createEffect(
    on(pending, (p) => {
      if (p) for (const s of diffSides) onEvent(s, true);
    }),
  );
  const api: ChangesApi = {
    state: () => {
      if (session.mode !== "diff") return { kind: "browse" };
      if (!untrack(wanted)) setWanted(true);
      return state();
    },
  };
  return (
    <ChangesContext.Provider value={api}>
      {props.children}
    </ChangesContext.Provider>
  );
}
