import { createSignal } from "solid-js";
import { render } from "solid-js/web";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import type { Indexing } from "../api/events";
import { cbor } from "../../test/fixtures";
import { diffSession } from "../../test/sessions";
import {
  createGenerationState,
  GenerationContext,
  type GenerationState,
} from "../events/generation";
import { IndexingContext, type IndexingState } from "../events/indexing";
import { SessionContext } from "../session";
import type { Side } from "../sides";
import { type ChangesState, ChangesProvider, useChanges } from "./store";

// Each fetch waits until the test answers it.
interface Call {
  answer: (status: number, body: unknown) => void;
}

let calls: Call[] = [];
let now = 10_000;
let dispose: (() => void) | undefined;

function stubFetch(): void {
  calls = [];
  vi.stubGlobal(
    "fetch",
    vi.fn(
      () =>
        new Promise<Response>((resolve) => {
          calls.push({
            answer: (status, body) =>
              resolve(
                new Response(new Uint8Array(cbor(body)), {
                  status,
                  headers: { "Content-Type": "application/cbor" },
                }),
              ),
          });
        }),
    ),
  );
}

const pending = (generation = 1, ready = 1) => ({
  generation,
  kind: "pending",
  ready,
  total: 10,
});
const ready = (generation = 1) => ({
  generation,
  kind: "ready",
  entries: [],
  notices: [],
  others: [],
});

function ix(side: Side, ready: number, generation = 1): Indexing {
  return { generation, side, total: 10, ready, failed: 0 };
}

function mount(gen: GenerationState = createGenerationState()) {
  const [base, setBase] = createSignal<Indexing>();
  const [head, setHead] = createSignal<Indexing>();
  const indexing: IndexingState = {
    of: (s) => (s === "base" ? base() : s === "head" ? head() : undefined),
    summed: () => undefined,
  };
  let state!: () => ChangesState;
  const Reader = () => {
    state = useChanges().state;
    return <>{state().kind}</>;
  };
  const root = document.createElement("div");
  dispose = render(
    () => (
      <SessionContext.Provider value={diffSession}>
        <GenerationContext.Provider value={gen}>
          <IndexingContext.Provider value={indexing}>
            <ChangesProvider>
              <Reader />
            </ChangesProvider>
          </IndexingContext.Provider>
        </GenerationContext.Provider>
      </SessionContext.Provider>
    ),
    root,
  );
  return { state: () => state(), setBase, setHead, gen };
}

// Answer fetch i and wait for the state to say so.
async function answer(i: number, body: unknown, status = 200): Promise<void> {
  calls[i]?.answer(status, body);
  await new Promise((r) => setTimeout(r, 0));
  await new Promise((r) => setTimeout(r, 0));
}

beforeEach(() => {
  now = 10_000;
  vi.spyOn(Date, "now").mockImplementation(() => now);
  stubFetch();
});

afterEach(() => {
  dispose?.();
  dispose = undefined;
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});

describe("ChangesProvider", () => {
  it("fetches on first read only", async () => {
    const m = mount();
    expect(calls).toHaveLength(1);
    await answer(0, ready());
    expect(m.state().kind).toBe("ready");
    expect(calls).toHaveLength(1);
  });

  it("pending: a new answer alone asks nothing; events do, throttled", async () => {
    const m = mount();
    m.setHead(ix("head", 1));
    // A slow first fetch: due again by time, but no new event.
    now += 5000;
    await answer(0, pending());
    expect(m.state()).toEqual({ kind: "pending", ready: 1, total: 10 });
    expect(calls).toHaveLength(1);
    // An event after 1 s: refetch.
    m.setHead(ix("head", 2));
    expect(calls).toHaveLength(2);
    await answer(1, pending(1, 2));
    // Within 1 s: no refetch.
    now += 500;
    m.setBase(ix("base", 3));
    expect(calls).toHaveLength(2);
    // Later, from the other side: refetch.
    now += 600;
    m.setBase(ix("base", 4));
    expect(calls).toHaveLength(3);
  });

  it("once per side at done, not throttled", async () => {
    const m = mount();
    await answer(0, pending());
    m.setHead(ix("head", 10));
    expect(calls).toHaveLength(2);
    await answer(1, pending());
    // Head done again: asked already.
    m.setHead(ix("head", 10));
    expect(calls).toHaveLength(2);
    m.setBase(ix("base", 10));
    expect(calls).toHaveLength(3);
    await answer(2, ready());
    expect(m.state().kind).toBe("ready");
  });

  it("a side done before a fetch started gets no extra fetch", async () => {
    const m = mount();
    // Done before the second fetch.
    m.setHead(ix("head", 10));
    await answer(0, pending());
    // Turning pending: head is done and not asked yet: one fetch.
    expect(calls).toHaveLength(2);
    await answer(1, pending());
    m.setHead(ix("head", 10));
    expect(calls).toHaveLength(2);
  });

  it("a late answer of an earlier fetch is dropped", async () => {
    const m = mount();
    await answer(0, pending());
    now += 2000;
    m.setHead(ix("head", 2));
    now += 2000;
    m.setHead(ix("head", 3));
    expect(calls).toHaveLength(3);
    await answer(2, pending(1, 3));
    await answer(1, ready());
    expect(m.state()).toEqual({ kind: "pending", ready: 3, total: 10 });
  });

  it("an answer of an older generation is dropped", async () => {
    const gen = createGenerationState();
    const m = mount(gen);
    await answer(0, pending(2));
    now += 2000;
    m.setHead(ix("head", 2, 2));
    await answer(1, ready(1));
    expect(m.state().kind).toBe("pending");
  });

  it("a reload: loading, then a new fetch", async () => {
    const gen = createGenerationState();
    const m = mount(gen);
    await answer(0, ready(1));
    gen.seen(2, true);
    expect(m.state().kind).toBe("loading");
    expect(calls).toHaveLength(2);
    await answer(1, ready(2));
    expect(m.state().kind).toBe("ready");
  });

  it("a reload: old done events don't count for the new generation", async () => {
    const gen = createGenerationState();
    const m = mount(gen);
    m.setBase(ix("base", 10, 1));
    m.setHead(ix("head", 10, 1));
    await answer(0, ready(1));
    // The POST api/reload answer.
    gen.seen(2, true);
    expect(calls).toHaveLength(2);
    await answer(1, pending(2, 0));
    expect(m.state().kind).toBe("pending");
    m.setBase(ix("base", 10, 2));
    expect(calls).toHaveLength(3);
    await answer(2, pending(2, 5));
    m.setHead(ix("head", 10, 2));
    expect(calls).toHaveLength(4);
  });

  it("a reload set off by one side: the other's old done doesn't count", async () => {
    const gen = createGenerationState();
    const m = mount(gen);
    m.setBase(ix("base", 10, 1));
    m.setHead(ix("head", 10, 1));
    await answer(0, ready(1));
    m.setHead(ix("head", 0, 2));
    gen.seen(2);
    expect(calls).toHaveLength(2);
    await answer(1, pending(2, 0));
    m.setHead(ix("head", 10, 2));
    expect(calls).toHaveLength(3);
    await answer(2, pending(2, 10));
    m.setBase(ix("base", 10, 2));
    expect(calls).toHaveLength(4);
  });

  it("failed stays failed until a reload, which recovers", async () => {
    const gen = createGenerationState();
    const m = mount(gen);
    await answer(0, "cannot compute changes", 500);
    expect(m.state().kind).toBe("failed");
    now += 5000;
    m.setHead(ix("head", 10));
    expect(calls).toHaveLength(1);
    gen.seen(2, true);
    expect(calls).toHaveLength(2);
    await answer(1, ready(2));
    expect(m.state().kind).toBe("ready");
  });
});
