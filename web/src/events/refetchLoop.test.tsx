import { createSignal } from "solid-js";
import { render } from "solid-js/web";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import type { Indexing } from "../api/events";
import type { Side } from "../sides";
import { IndexingContext, type IndexingState } from "./indexing";
import { type Answered, createRefetchLoop } from "./refetchLoop";

// Each get waits until the test answers it.
let pending: ((a: Answered) => void)[] = [];
let now = 10_000;
let dispose: (() => void) | undefined;

function ix(side: Side, ready: number, generation = 1): Indexing {
  return { generation, side, total: 10, ready, failed: 0 };
}

function mount(opts: { side?: () => Side; sides?: readonly Side[] }) {
  const [base, setBase] = createSignal<Indexing>();
  const [head, setHead] = createSignal<Indexing>();
  const indexing: IndexingState = {
    of: (s) => (s === "base" ? base() : s === "head" ? head() : undefined),
    summed: () => undefined,
  };
  const Loop = () => {
    const fetchNow = createRefetchLoop(
      () => new Promise<Answered>((r) => pending.push(r)),
      (a) => a,
      opts,
    );
    fetchNow();
    return null;
  };
  const root = document.createElement("div");
  dispose = render(
    () => (
      <IndexingContext.Provider value={indexing}>
        <Loop />
      </IndexingContext.Provider>
    ),
    root,
  );
  return { setBase, setHead };
}

async function answer(i: number, partial: boolean): Promise<void> {
  pending[i]?.({ generation: 1, partial });
  await new Promise((r) => setTimeout(r, 0));
}

beforeEach(() => {
  pending = [];
  now = 10_000;
  vi.spyOn(Date, "now").mockImplementation(() => now);
});

afterEach(() => {
  dispose?.();
  dispose = undefined;
  vi.restoreAllMocks();
});

describe("createRefetchLoop", () => {
  it("one side: base events don't count", async () => {
    const { setBase, setHead } = mount({ side: () => "head" });
    await answer(0, true);
    now += 2000;
    setBase(ix("base", 5));
    setBase(ix("base", 10));
    expect(pending).toHaveLength(1);
    setHead(ix("head", 5));
    expect(pending).toHaveLength(2);
  });

  it("two sides: an event of either asks again while partial", async () => {
    const { setBase, setHead } = mount({ sides: ["base", "head"] });
    await answer(0, true);
    now += 2000;
    setBase(ix("base", 5));
    expect(pending).toHaveLength(2);
    await answer(1, true);
    // Throttled: at most once a second.
    now += 100;
    setHead(ix("head", 5));
    expect(pending).toHaveLength(2);
    now += 2000;
    setHead(ix("head", 6));
    expect(pending).toHaveLength(3);
  });

  it("two sides: done only once both are done, then once", async () => {
    const { setBase, setHead } = mount({ sides: ["base", "head"] });
    await answer(0, true);
    setBase(ix("base", 10));
    // Head not known yet: not done.
    expect(pending).toHaveLength(1);
    setHead(ix("head", 10));
    expect(pending).toHaveLength(2);
    await answer(1, true);
    // Still partial, both done: asked already.
    setHead(ix("head", 10));
    expect(pending).toHaveLength(2);
  });

  it("two sides: a complete answer stops it", async () => {
    const { setBase, setHead } = mount({ sides: ["base", "head"] });
    await answer(0, false);
    now += 2000;
    setBase(ix("base", 5));
    setHead(ix("head", 10));
    expect(pending).toHaveLength(1);
  });
});
