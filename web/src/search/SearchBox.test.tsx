// The search box: server search (D-207), debounced, keyboard-usable
// (D-209), refreshed while partial (D-210). Most tests mount SearchBox
// directly behind a minimal Router (it needs no Prefs/Modules
// context); a few mount the whole app to check the NotFound page
// actually uses it (placement="page").
import { Route, Router } from "@solidjs/router";
import { type Accessor, createSignal } from "solid-js";
import { render } from "solid-js/web";
import { afterEach, describe, expect, it, vi } from "vitest";
import { cborFixture, fixture, stubFetch } from "../../test/fixtures";
import { singleIndexing } from "../../test/indexing";
import { mountAppAt, unmountApp } from "../../test/mount";
import type { Indexing } from "../api/events";
import type { Search } from "../api/search";
import { IndexingContext } from "../events/indexing";
import { SideContext } from "../session";
import type { Side } from "../sides";
import { SearchBox } from "./SearchBox";

let dispose: (() => void) | undefined;

function mount(
  props: { initialQuery?: string; placement: "header" | "page" },
  path = "/tok/x",
  side: Accessor<Side> = () => "tree",
): { root: HTMLElement; setIndexing: (i: Indexing | undefined) => void } {
  window.history.replaceState(null, "", path);
  const root = document.createElement("div");
  document.body.append(root);
  const [indexing, setIndexing] = createSignal<Indexing>();
  dispose = render(
    () => (
      <Router
        base="/tok"
        root={(p) => (
          <SideContext.Provider value={side}>
            <IndexingContext.Provider value={singleIndexing(indexing)}>
              <SearchBox {...props} />
              {p.children}
            </IndexingContext.Provider>
          </SideContext.Provider>
        )}
      >
        <Route path="*" component={() => <></>} />
      </Router>
    ),
    root,
  );
  return { root, setIndexing };
}

afterEach(() => {
  dispose?.();
  dispose = undefined;
  unmountApp();
  document.body.replaceChildren();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
  vi.useRealTimers();
});

function input(c: ParentNode): HTMLInputElement {
  const i = c.querySelector<HTMLInputElement>("input[role=combobox]");
  if (i === null) throw new Error("no input");
  return i;
}

function type(c: ParentNode, text: string): void {
  const i = input(c);
  i.value = text;
  i.dispatchEvent(new Event("input", { bubbles: true }));
}

function key(k: string): KeyboardEvent {
  return new KeyboardEvent("keydown", {
    key: k,
    bubbles: true,
    cancelable: true,
  });
}

// The name results only (not the "Search text for" row).
function options(c: ParentNode): HTMLAnchorElement[] {
  return [
    ...c.querySelectorAll<HTMLAnchorElement>(
      'a[role="option"][data-kind="name"]',
    ),
  ];
}

// Every option, of any kind.
function allOptions(c: ParentNode): HTMLAnchorElement[] {
  return [...c.querySelectorAll<HTMLAnchorElement>('a[role="option"]')];
}

function status(c: ParentNode): string {
  return c.querySelector(".search-status")?.textContent ?? "";
}

function jsonResponse(status: number, body: unknown): Response {
  return new Response(JSON.stringify(body), {
    status,
    headers: { "Content-Type": "application/json" },
  });
}

function urlOf(req: RequestInfo | URL): string {
  return typeof req === "string"
    ? req
    : req instanceof URL
      ? req.href
      : req.url;
}

// A fake search endpoint that always echoes the query it was asked
// (as the real one does), as a single module result named after it.
function echoModule(req: RequestInfo | URL): Promise<Response> {
  const u = urlOf(req);
  const q = decodeURIComponent(u.split("q=")[1] ?? "");
  return Promise.resolve(
    jsonResponse(200, {
      generation: 1,
      query: q,
      partial: false,
      matches: 1,
      results: [{ kind: "module", name: q, ref: q }],
    }),
  );
}

describe("SearchBox", () => {
  it("a combobox, closed at mount: no popup attributes, sr-only label in the header", () => {
    const { root } = mount({ placement: "header" });
    const i = input(root);
    expect(i.getAttribute("role")).toBe("combobox");
    expect(i.getAttribute("aria-autocomplete")).toBe("list");
    expect(i.getAttribute("aria-expanded")).toBe("false");
    expect(i.hasAttribute("aria-controls")).toBe(false);
    expect(i.hasAttribute("aria-activedescendant")).toBe(false);
    expect(i.maxLength).toBe(128);
    expect(i.closest("form")).toBeNull();
    const label = root.querySelector(`label[for="${i.id}"]`);
    expect(label?.textContent).toBe(
      "Search modules and names, file paths, or text in double quotes",
    );
    expect(label?.className).toContain("sr-only");
    expect(i.placeholder).toBe('Search, or "text"');
    const hint = document.getElementById(
      i.getAttribute("aria-describedby") ?? "",
    );
    expect(hint?.textContent).toContain(
      'Put text in double quotes, like "where"',
    );
    expect(hint?.className).toContain("sr-only");
  });

  it("the page placement shows a visible label and the list whenever there's text", () => {
    const { root } = mount({ placement: "page" });
    const label = root.querySelector("label");
    expect(label?.className ?? "").not.toContain("sr-only");
    expect(input(root).getAttribute("aria-expanded")).toBe("false");
  });

  describe("Escape with nothing left to do", () => {
    const withMain = () => {
      const m = document.createElement("main");
      m.id = "main";
      m.tabIndex = -1;
      document.body.append(m);
      return m;
    };
    it("header, empty, popup closed: focus goes to #main", () => {
      const m = withMain();
      const { root } = mount({ placement: "header" });
      input(root).focus();
      const e = key("Escape");
      input(root).dispatchEvent(e);
      expect(document.activeElement).toBe(m);
      expect(e.defaultPrevented).toBe(true);
    });

    it("an IME's Escape does nothing", () => {
      withMain();
      const { root } = mount({ placement: "header" });
      input(root).focus();
      input(root).dispatchEvent(
        new KeyboardEvent("keydown", {
          key: "Escape",
          isComposing: true,
          bubbles: true,
          cancelable: true,
        }),
      );
      expect(document.activeElement).toBe(input(root));
    });

    it("page placement: focus stays", () => {
      withMain();
      const { root } = mount({ placement: "page" });
      input(root).focus();
      input(root).dispatchEvent(key("Escape"));
      expect(document.activeElement).toBe(input(root));
    });
  });

  it("debounces: one fetch after 120 ms of quiet; empty never fetches", async () => {
    vi.useFakeTimers();
    const fetchMock = stubFetch({
      "/tok/api/search/tree?q=m": [
        200,
        { generation: 1, query: "m", partial: false, matches: 0, results: [] },
      ],
      "/tok/api/search/tree?q=ma": [
        200,
        { generation: 1, query: "ma", partial: false, matches: 0, results: [] },
      ],
      "/tok/api/search/tree?q=map": [200, fixture("search")],
    });
    const { root } = mount({ placement: "header" });
    const searchCalls = () =>
      fetchMock.mock.calls
        .map(([u]) =>
          typeof u === "string" ? u : u instanceof URL ? u.href : u.url,
        )
        .filter((u) => u.includes("api/search"));
    type(root, "m");
    await vi.advanceTimersByTimeAsync(50);
    type(root, "ma");
    await vi.advanceTimersByTimeAsync(50);
    type(root, "map");
    expect(searchCalls()).toEqual([]);
    await vi.advanceTimersByTimeAsync(120);
    expect(searchCalls()).toEqual(["/tok/api/search/tree?q=map"]);
    const search = fixture("search") as Search;
    expect(options(root)).toHaveLength(search.results.length);
    type(root, "");
    await vi.advanceTimersByTimeAsync(200);
    expect(searchCalls()).toEqual(["/tok/api/search/tree?q=map"]);
    expect(options(root)).toEqual([]);
  });

  it("a prefilled query (a page notice) fetches at once, no debounce", async () => {
    stubFetch({
      "/tok/api/search/tree?q=Nope": [
        200,
        {
          generation: 1,
          query: "Nope",
          partial: false,
          matches: 0,
          results: [],
        },
      ],
    });
    mount({ placement: "page", initialQuery: "Nope" });
    await vi.waitFor(() => {
      expect(status(document.body)).toBe("No results.");
    });
  });

  it("a stale answer (out of order) never overwrites a newer query's results", async () => {
    vi.useFakeTimers();
    const search = fixture("search") as Search;
    const fetchMock = vi.fn((req: RequestInfo | URL): Promise<Response> => {
      const url =
        typeof req === "string"
          ? req
          : req instanceof URL
            ? req.pathname
            : req.url;
      if (url.endsWith("q=ma")) {
        return new Promise((resolve) => {
          setTimeout(
            () =>
              resolve(
                jsonResponse(200, {
                  generation: 1,
                  query: "ma",
                  partial: false,
                  matches: 0,
                  results: [],
                }),
              ),
            1000,
          );
        });
      }
      if (url.endsWith("q=map"))
        return Promise.resolve(jsonResponse(200, search));
      return Promise.resolve(jsonResponse(404, "not found"));
    });
    vi.stubGlobal("fetch", fetchMock);
    const { root } = mount({ placement: "header" });
    type(root, "ma");
    await vi.advanceTimersByTimeAsync(120);
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(options(root)).toHaveLength(search.results.length);
    // The slow "ma" answer finally arrives: too late, dropped.
    await vi.advanceTimersByTimeAsync(1000);
    expect(options(root)).toHaveLength(search.results.length);
  });

  it("ArrowDown/Up move the active option, no wrap; Escape closes, then clears", async () => {
    vi.useFakeTimers();
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(i.getAttribute("aria-expanded")).toBe("true");
    expect(i.getAttribute("aria-controls")).not.toBeNull();
    const opts = options(root);
    expect(opts.length).toBeGreaterThan(2);

    i.dispatchEvent(key("ArrowDown"));
    expect(i.getAttribute("aria-activedescendant")).toBe(opts[0]?.id);
    i.dispatchEvent(key("ArrowDown"));
    expect(i.getAttribute("aria-activedescendant")).toBe(opts[1]?.id);
    i.dispatchEvent(key("ArrowUp"));
    expect(i.getAttribute("aria-activedescendant")).toBe(opts[0]?.id);
    // No wrap: one more Up clears the active option (back to the input).
    i.dispatchEvent(key("ArrowUp"));
    expect(i.hasAttribute("aria-activedescendant")).toBe(false);

    // Escape closes the popup but keeps the text.
    i.dispatchEvent(key("Escape"));
    expect(i.getAttribute("aria-expanded")).toBe("false");
    expect(i.value).toBe("map");
    // Escape again (already closed): clears the text.
    i.dispatchEvent(key("Escape"));
    expect(input(root).value).toBe("");
  });

  it("Enter with nothing active opens the first result, closes the popup, keeps the text", async () => {
    vi.useFakeTimers();
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    const search = fixture("search") as Search;
    const first = search.results[0];
    if (first === undefined || first.kind !== "decl") {
      throw new Error("expected a decl first");
    }
    i.dispatchEvent(key("Enter"));
    // navigate() (solid-router) commits asynchronously.
    await vi.advanceTimersByTimeAsync(0);
    expect(window.location.pathname).toBe(`/tok/docs/tree/${first.ref}`);
    expect(window.location.hash).toBe(`#${encodeURIComponent(first.anchor)}`);
    expect(i.getAttribute("aria-expanded")).toBe("false");
    expect(i.value).toBe("map");
  });

  it("a path with a line (D-376): file rows, Enter lands on the line", async () => {
    vi.useFakeTimers();
    stubFetch({
      "/tok/api/search/tree?q=data%2Fmap.hs%3A3": [200, fixture("search-path")],
    });
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "data/map.hs:3");
    await vi.advanceTimersByTimeAsync(120);
    const [first, second] = options(root);
    expect(first?.querySelector(".search-result-name")?.textContent).toBe(
      "Data/Map.hs",
    );
    expect(first?.querySelector(".search-result-kind")?.textContent).toBe(
      "file, line 3",
    );
    expect(first?.querySelector(".search-result-module")).toBeNull();
    expect(first?.getAttribute("href")).toBe("/tok/src/tree/Data/Map.hs#L3");
    // A click lands like Enter: the router reads the state attribute.
    expect(JSON.parse(second?.getAttribute("state") ?? "null")).toEqual({
      codeJump: true,
    });
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(0);
    expect(window.location.pathname).toBe("/tok/src/tree/Data/Map.hs");
    expect(window.location.hash).toBe("#L3");
    expect(window.history.state).toMatchObject({ codeJump: true });
  });

  it("a path with a line, on that very URL: Enter lands again", async () => {
    vi.useFakeTimers();
    stubFetch({
      "/tok/api/search/tree?q=data%2Fmap.hs%3A3": [200, fixture("search-path")],
    });
    const { root } = mount(
      { placement: "header" },
      "/tok/src/tree/Data/Map.hs#L3",
    );
    window.history.replaceState({ other: true }, "", window.location.href);
    const i = input(root);
    type(root, "data/map.hs:3");
    await vi.advanceTimersByTimeAsync(120);
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(0);
    expect(window.location.hash).toBe("#L3");
    expect(window.history.state).toMatchObject({ codeJump: true });
  });

  it("a path with no line: a plain link to the file, no landing state", async () => {
    vi.useFakeTimers();
    stubFetch({
      "/tok/api/search/tree?q=Map.hs": [
        200,
        {
          generation: 1,
          query: "Map.hs",
          partial: false,
          matches: 1,
          results: [{ kind: "file", path: "Data/Map.hs", line: null }],
        },
      ],
    });
    const { root } = mount({ placement: "header" });
    type(root, "Map.hs");
    await vi.advanceTimersByTimeAsync(120);
    const [a] = options(root);
    expect(a?.getAttribute("href")).toBe("/tok/src/tree/Data/Map.hs");
    expect(a?.hasAttribute("state")).toBe(false);
    expect(a?.querySelector(".search-result-kind")?.textContent).toBe("file");
  });

  it('caps at 50, "Showing 50 of N"', async () => {
    vi.useFakeTimers();
    const results = Array.from({ length: 50 }, (_, n) => ({
      kind: "module" as const,
      name: `M${n}`,
      ref: `M${n}`,
    }));
    stubFetch({
      "/tok/api/search/tree?q=m": [
        200,
        { generation: 1, query: "m", partial: false, matches: 60, results },
      ],
    });
    const { root } = mount({ placement: "page" });
    type(root, "m");
    await vi.advanceTimersByTimeAsync(120);
    expect(status(root)).toBe("Showing 50 of 60.");
    expect(options(root)).toHaveLength(50);
  });

  it("partial footer; refetch on indexing change is throttled (even the first one, C6), and always happens at done", async () => {
    vi.useFakeTimers();
    const partial = {
      generation: 1,
      query: "map",
      partial: true,
      matches: 1,
      results: [{ kind: "module", name: "Data.Map", ref: "Data.Map" }],
    };
    const full = fixture("search");
    let n = 0;
    const fetchMock = vi.fn(() => {
      n++;
      return Promise.resolve(jsonResponse(200, n < 3 ? partial : full));
    });
    vi.stubGlobal("fetch", fetchMock);
    const { root, setIndexing } = mount({ placement: "page" });
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(fetchMock).toHaveBeenCalledTimes(1);
    expect(root.querySelector(".search-partial")?.textContent).toContain(
      "Partial results, still indexing",
    );

    // Right after the search's own first answer: throttled (C6), even
    // though this is the very first indexing-triggered attempt (the
    // throttle used to start counting from 0, so this one always
    // fired at once).
    setIndexing({
      generation: 1,
      side: "tree",
      total: 10,
      ready: 5,
      failed: 0,
    });
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock).toHaveBeenCalledTimes(1);

    // Once the throttle window has passed: refetches.
    await vi.advanceTimersByTimeAsync(1000);
    setIndexing({
      generation: 1,
      side: "tree",
      total: 10,
      ready: 6,
      failed: 0,
    });
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock).toHaveBeenCalledTimes(2);

    // Right after that one: throttled again.
    setIndexing({
      generation: 1,
      side: "tree",
      total: 10,
      ready: 7,
      failed: 0,
    });
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock).toHaveBeenCalledTimes(2);

    // Done: always refetches, throttle or not.
    setIndexing({
      generation: 1,
      side: "tree",
      total: 10,
      ready: 10,
      failed: 0,
    });
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock).toHaveBeenCalledTimes(3);
    expect(root.querySelector(".search-partial")).toBeNull();
  });

  it("the status announces on a new query and on partial -> full, not every throttled refresh", async () => {
    vi.useFakeTimers();
    const partial = {
      generation: 1,
      query: "map",
      partial: true,
      matches: 1,
      results: [{ kind: "module", name: "Data.Map", ref: "Data.Map" }],
    };
    const full = {
      generation: 1,
      query: "map",
      partial: false,
      matches: 2,
      results: [
        { kind: "module", name: "Data.Map", ref: "Data.Map" },
        { kind: "module", name: "Data.IntMap", ref: "Data.IntMap" },
      ],
    };
    let n = 0;
    const fetchMock = vi.fn(() => {
      n++;
      return Promise.resolve(jsonResponse(200, n === 1 ? partial : full));
    });
    vi.stubGlobal("fetch", fetchMock);
    const { root, setIndexing } = mount({ placement: "page" });
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(status(root)).toBe("1 result. Partial: still indexing.");
    setIndexing({ generation: 1, side: "tree", total: 1, ready: 1, failed: 0 });
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock).toHaveBeenCalledTimes(2);
    expect(status(root)).toBe("2 results.");
  });

  it("keeps the active option across a partial refresh, by key not index", async () => {
    vi.useFakeTimers();
    const a = {
      kind: "module" as const,
      name: "Data.IntMap",
      ref: "Data.IntMap",
    };
    const b = { kind: "module" as const, name: "Data.Map", ref: "Data.Map" };
    let n = 0;
    const fetchMock = vi.fn(() => {
      n++;
      const results = n === 1 ? [a, b] : [b, a];
      return Promise.resolve(
        jsonResponse(200, {
          generation: 1,
          query: "map",
          partial: n === 1,
          matches: 2,
          results,
        }),
      );
    });
    vi.stubGlobal("fetch", fetchMock);
    const { root, setIndexing } = mount({ placement: "page" });
    const i = input(root);
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    i.dispatchEvent(key("ArrowDown"));
    i.dispatchEvent(key("ArrowDown"));
    expect(options(root)[1]?.textContent).toContain("Data.Map");
    expect(i.getAttribute("aria-activedescendant")).toBe(options(root)[1]?.id);

    setIndexing({ generation: 1, side: "tree", total: 2, ready: 2, failed: 0 });
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock).toHaveBeenCalledTimes(2);
    expect(options(root)[0]?.textContent).toContain("Data.Map");
    expect(i.getAttribute("aria-activedescendant")).toBe(options(root)[0]?.id);
  });
});

describe("SearchBox — review round 1 fixes", () => {
  it("C1: Enter right after typing waits for its own query's answer, not the previous one's", async () => {
    vi.useFakeTimers();
    vi.stubGlobal("fetch", vi.fn(echoModule));
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "Other");
    await vi.advanceTimersByTimeAsync(120);
    expect(options(root)).toHaveLength(1);
    // Type a different query and press Enter at once: the debounce
    // for "Perimeter" hasn't even started fetching yet, so "Other" is
    // still all that's on screen.
    type(root, "Perimeter");
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(130);
    expect(window.location.pathname).toBe("/tok/docs/tree/Perimeter");
  });

  it("C1: Enter while the new query's fetch is already in flight also waits for it", async () => {
    vi.useFakeTimers();
    let resolveSecond: ((r: Response) => void) | undefined;
    const fetchMock = vi.fn((req: RequestInfo | URL) => {
      const u = urlOf(req);
      if (u.includes("q=Other")) return echoModule(req);
      return new Promise<Response>((resolve) => {
        resolveSecond = resolve;
      }).then(() => echoModule(req));
    });
    vi.stubGlobal("fetch", fetchMock);
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "Other");
    await vi.advanceTimersByTimeAsync(120);
    expect(options(root)).toHaveLength(1);
    type(root, "Perimeter");
    await vi.advanceTimersByTimeAsync(120); // the fetch for "Perimeter" has started…
    i.dispatchEvent(key("Enter")); // …but hasn't resolved yet.
    await vi.advanceTimersByTimeAsync(0);
    expect(window.location.pathname).toBe("/tok/x"); // not yet
    resolveSecond?.(jsonResponse(200, {})); // the mock's .then(echoModule) ignores this value
    await vi.advanceTimersByTimeAsync(10);
    expect(window.location.pathname).toBe("/tok/docs/tree/Perimeter");
  });

  it("C1: typing again cancels the pending Enter; it never fires late", async () => {
    vi.useFakeTimers();
    vi.stubGlobal("fetch", vi.fn(echoModule));
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "Other");
    await vi.advanceTimersByTimeAsync(120);
    type(root, "Perimeter");
    i.dispatchEvent(key("Enter")); // pending on "Perimeter"
    type(root, "PerimeterX"); // changed their mind before it landed
    await vi.advanceTimersByTimeAsync(130);
    // Never silently opened "Perimeter": still here, showing its own
    // (also fresh) answer.
    expect(window.location.pathname).toBe("/tok/x");
    expect(options(root)).toHaveLength(1);
    expect(options(root)[0]?.textContent).toContain("PerimeterX");
  });

  it("C2: Enter does nothing while the header popup is closed", async () => {
    vi.useFakeTimers();
    vi.stubGlobal("fetch", vi.fn(echoModule));
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "Other");
    await vi.advanceTimersByTimeAsync(120);
    i.dispatchEvent(key("Escape")); // closes the popup, keeps the text
    expect(i.getAttribute("aria-expanded")).toBe("false");
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(130);
    expect(window.location.pathname).toBe("/tok/x");

    // Choosing closes the popup too; Enter again does nothing either.
    type(root, "Other");
    await vi.advanceTimersByTimeAsync(130);
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(0);
    expect(window.location.pathname).toBe("/tok/docs/tree/Other");
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(130);
    expect(window.location.pathname).toBe("/tok/docs/tree/Other"); // unchanged
  });

  it('C4: an error clears stale results and shows "Search failed."', async () => {
    vi.useFakeTimers();
    const fetchMock = vi.fn((req: RequestInfo | URL) =>
      urlOf(req).endsWith("q=map")
        ? Promise.resolve(jsonResponse(200, fixture("search")))
        : Promise.resolve(new Response("boom", { status: 500 })),
    );
    vi.stubGlobal("fetch", fetchMock);
    const { root } = mount({ placement: "page" });
    type(root, "map");
    await vi.advanceTimersByTimeAsync(130);
    expect(options(root).length).toBeGreaterThan(0);
    type(root, "mapz");
    await vi.advanceTimersByTimeAsync(130);
    expect(options(root)).toEqual([]);
    expect(status(root)).toBe("Search failed.");
  });

  it("C4: a too-long prefilled query is capped, not sent as-is (would 400)", async () => {
    const fetchMock = vi.fn(echoModule);
    vi.stubGlobal("fetch", fetchMock);
    const long = "x".repeat(200);
    mount({ placement: "page", initialQuery: long });
    await vi.waitFor(() => {
      expect(fetchMock).toHaveBeenCalled();
    });
    const u = urlOf(fetchMock.mock.calls[0]?.[0] as RequestInfo | URL);
    const sent = decodeURIComponent(u.split("q=")[1] ?? "");
    expect(sent).toHaveLength(128);
    expect(sent).toBe("x".repeat(128));
  });

  it("Escape on the page box clears the text (there's no popup to close first)", async () => {
    vi.useFakeTimers();
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "page" });
    const i = input(root);
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(options(root).length).toBeGreaterThan(0);
    i.dispatchEvent(key("Escape"));
    expect(input(root).value).toBe("");
    expect(options(root)).toEqual([]);
  });

  it("two boxes on one page get distinct ids (no clash)", () => {
    const root = document.createElement("div");
    document.body.append(root);
    window.history.replaceState(null, "", "/tok/x");
    dispose = render(
      () => (
        <Router
          base="/tok"
          root={() => (
            <>
              <SearchBox placement="header" />
              <SearchBox placement="page" />
            </>
          )}
        >
          <Route path="*" component={() => <></>} />
        </Router>
      ),
      root,
    );
    const inputs = [
      ...root.querySelectorAll<HTMLInputElement>("input[role=combobox]"),
    ];
    expect(inputs).toHaveLength(2);
    expect(inputs[0]?.id).not.toBe(inputs[1]?.id);
    expect(new Set(inputs.map((i) => i.id)).size).toBe(2);
  });

  it("focusout to outside the box closes the header popup", async () => {
    vi.useFakeTimers();
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(i.getAttribute("aria-expanded")).toBe("true");
    const outside = document.createElement("button");
    document.body.append(outside);
    i.dispatchEvent(
      new FocusEvent("focusout", { bubbles: true, relatedTarget: outside }),
    );
    expect(i.getAttribute("aria-expanded")).toBe("false");
  });

  it("a focusout to a result link inside the popup keeps it open", async () => {
    vi.useFakeTimers();
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    const a = options(root)[0];
    if (a === undefined) throw new Error("no option");
    i.dispatchEvent(
      new FocusEvent("focusout", { bubbles: true, relatedTarget: a }),
    );
    expect(i.getAttribute("aria-expanded")).toBe("true");
  });

  it("a route change closes the header popup", async () => {
    vi.useFakeTimers();
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "header" });
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(input(root).getAttribute("aria-expanded")).toBe("true");
    window.history.pushState(null, "", "/tok/elsewhere");
    window.dispatchEvent(new PopStateEvent("popstate"));
    await vi.advanceTimersByTimeAsync(0);
    expect(input(root).getAttribute("aria-expanded")).toBe("false");
  });

  it('labels: "field of T" and "private"', async () => {
    vi.useFakeTimers();
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "page" });
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    const search = fixture("search") as Search;
    const field = search.results.find(
      (r) => r.kind === "decl" && r.ns === "field",
    );
    const priv = search.results.find((r) => r.kind === "decl" && !r.exported);
    if (field === undefined || field.kind !== "decl" || field.parent === null) {
      throw new Error("fixture has no field result");
    }
    if (priv === undefined || priv.kind !== "decl") {
      throw new Error("fixture has no private result");
    }
    const fieldRow = options(root).find((a) =>
      a.textContent?.includes(field.name),
    );
    expect(fieldRow?.textContent).toContain(`field of ${field.parent}`);
    const privRow = options(root).find((a) =>
      a.textContent?.includes(priv.name),
    );
    expect(privRow?.textContent).toContain("private");
  });

  it("a name row: name, kind, private, then the module in a bdi", async () => {
    vi.useFakeTimers();
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "header" });
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    const rows = options(root).filter((a) =>
      a.querySelector(".search-result-private"),
    );
    expect(rows.length).toBeGreaterThan(0);
    const classes = [...(rows[0]?.children ?? [])].map((c) => c.className);
    expect(classes).toEqual([
      "search-result-name",
      "search-result-kind",
      "search-result-private",
      "search-result-module",
    ]);
    const m = rows[0]?.querySelector(".search-result-module");
    expect(m?.firstElementChild?.tagName).toBe("BDI");
    expect(m?.textContent).not.toBe("");
  });

  it("no module span on a module or a file result", async () => {
    vi.useFakeTimers();
    stubFetch({
      "/tok/api/search/tree?q=ab": [
        200,
        {
          generation: 1,
          query: "ab",
          partial: false,
          matches: 2,
          results: [
            { kind: "module", name: "Ab", ref: "Ab" },
            { kind: "file", path: "src/Ab.hs", line: null },
          ],
        },
      ],
    });
    const { root } = mount({ placement: "header" });
    type(root, "ab");
    await vi.advanceTimersByTimeAsync(120);
    expect(options(root).length).toBe(2);
    expect(root.querySelector(".search-result-module")).toBeNull();
  });

  it("data-tip is the full module only when it is cut, on name rows only", async () => {
    vi.useFakeTimers();
    let cut = true;
    vi.spyOn(HTMLElement.prototype, "scrollWidth", "get").mockImplementation(
      function (this: HTMLElement) {
        return cut && this.classList.contains("search-result-module") ? 200 : 0;
      },
    );
    vi.spyOn(HTMLElement.prototype, "clientWidth", "get").mockReturnValue(100);
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "header" });
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    const rows = options(root).filter((a) =>
      a.querySelector(".search-result-module"),
    );
    expect(rows.length).toBeGreaterThan(0);
    for (const a of rows) {
      expect(a.getAttribute("data-tip")).toBe(
        a.querySelector(".search-result-module")?.textContent,
      );
    }
    // The text row has none.
    const t = allOptions(root).find((a) => a.dataset.kind === "text");
    expect(t?.hasAttribute("data-tip")).toBe(false);
    // Not cut: no tip.
    cut = false;
    type(root, "mapp");
    stubFetch({ "/tok/api/search/tree?q=mapp": [200, fixture("search")] });
    await vi.advanceTimersByTimeAsync(120);
    for (const a of options(root)) {
      expect(a.hasAttribute("data-tip")).toBe(false);
    }
  });

  it("C7: choosing the result for the page already showing re-runs the anchor instead of doing nothing", async () => {
    vi.useFakeTimers();
    stubFetch({
      "/tok/api/search/tree?q=val%3Ax": [
        200,
        {
          generation: 1,
          query: "val:x",
          partial: false,
          matches: 1,
          results: [
            {
              kind: "decl",
              ns: "val",
              name: "x",
              parent: null,
              anchor: "val:x",
              module: "M",
              ref: "M",
              exported: true,
            },
          ],
        },
      ],
    });
    const seen: string[] = [];
    const onReselect = (e: Event): void => {
      seen.push((e as CustomEvent<string>).detail);
    };
    window.addEventListener("hr:reselect-anchor", onReselect);
    try {
      const { root } = mount(
        { placement: "header" },
        "/tok/docs/tree/M#val%3Ax",
      );
      type(root, "val:x");
      await vi.advanceTimersByTimeAsync(120);
      input(root).dispatchEvent(key("Enter"));
      await vi.advanceTimersByTimeAsync(0);
      // Still on the same URL: no navigation happened (the router
      // would ignore it anyway), but the reselect event fired so a
      // mounted view can scroll/focus the declaration again.
      expect(window.location.pathname).toBe("/tok/docs/tree/M");
      expect(window.location.hash).toBe("#val%3Ax");
      expect(seen).toEqual(["#val%3Ax"]);
    } finally {
      window.removeEventListener("hr:reselect-anchor", onReselect);
    }
  });

  it("C8: a mousedown on the popup (not a result) doesn't blur the input or close it", async () => {
    vi.useFakeTimers();
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "header" });
    const i = input(root);
    i.focus();
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    const popup = root.querySelector(".search-popup");
    if (popup === null) throw new Error("no popup");
    const cancelled = !popup.dispatchEvent(
      new MouseEvent("mousedown", { bubbles: true, cancelable: true }),
    );
    expect(cancelled).toBe(true); // preventDefault() was called
    expect(i.getAttribute("aria-expanded")).toBe("true");
  });

  it("C10: an older indexing-event generation is ignored; a newer one refetches at once", async () => {
    vi.useFakeTimers();
    const partial = {
      generation: 2,
      query: "map",
      partial: true,
      matches: 1,
      results: [{ kind: "module", name: "Data.Map", ref: "Data.Map" }],
    };
    const fetchMock = vi.fn(() => Promise.resolve(jsonResponse(200, partial)));
    vi.stubGlobal("fetch", fetchMock);
    const { root, setIndexing } = mount({ placement: "page" });
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(fetchMock).toHaveBeenCalledTimes(1);

    // Older than the answer's own snapshot: stale, ignored.
    setIndexing({
      generation: 1,
      side: "tree",
      total: 10,
      ready: 10,
      failed: 0,
    });
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock).toHaveBeenCalledTimes(1);

    // Newer (a Reload happened): our answer is for a gone snapshot,
    // so it refetches at once, throttle or not.
    setIndexing({
      generation: 3,
      side: "tree",
      total: 10,
      ready: 1,
      failed: 0,
    });
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock).toHaveBeenCalledTimes(2);
  });

  it('C10: the partial footer never shows a contradictory "(n of n)" right at done', async () => {
    vi.useFakeTimers();
    const partial = {
      generation: 1,
      query: "map",
      partial: true,
      matches: 1,
      results: [{ kind: "module", name: "Data.Map", ref: "Data.Map" }],
    };
    stubFetch({ "/tok/api/search/tree?q=map": [200, partial] });
    const { root, setIndexing } = mount({ placement: "page" });
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    setIndexing({
      generation: 1,
      side: "tree",
      total: 10,
      ready: 10,
      failed: 0,
    }); // done
    // Before the search's own refetch for "done" lands, the footer
    // (still showing, partial() hasn't flipped yet) must not claim
    // "(10 of 10)" next to "still indexing".
    expect(root.querySelector(".search-partial")?.textContent).toBe(
      "Partial results, still indexing.",
    );
  });

  it("C5: the header never shows an empty popup strip for an empty query", async () => {
    vi.useFakeTimers();
    stubFetch({ "/tok/api/search/tree?q=map": [200, fixture("search")] });
    const { root } = mount({ placement: "header" });
    const i = input(root);
    expect(root.querySelector(".search-popup")).toBeNull();
    i.focus();
    expect(root.querySelector(".search-popup")).toBeNull(); // focus alone, still empty
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(root.querySelector(".search-popup")).not.toBeNull();
    type(root, "");
    expect(root.querySelector(".search-popup")).toBeNull(); // cleared: closes at once
  });

  it("C5/C3: the header shows the live count inside the popup (sighted users, not just aria-live)", async () => {
    vi.useFakeTimers();
    stubFetch({
      "/tok/api/search/tree?q=zzzzqqq": [
        200,
        {
          generation: 1,
          query: "zzzzqqq",
          partial: false,
          matches: 0,
          results: [],
        },
      ],
    });
    const { root } = mount({ placement: "header" });
    type(root, "zzzzqqq");
    await vi.advanceTimersByTimeAsync(120);
    const popup = root.querySelector(".search-popup");
    expect(popup?.querySelector(".search-status")?.textContent).toBe(
      "No results.",
    );
  });
});

describe("SearchBox — review round 2 fixes", () => {
  // A fetch that resolves at once for anything except a query starting
  // with "Slow", which waits for release() — our own stand-in for
  // Probe2's slowFetch().
  function slowFetch(): {
    release: () => void;
    fetchMock: ReturnType<typeof vi.fn>;
  } {
    const pending: (() => void)[] = [];
    const fetchMock = vi.fn((req: RequestInfo | URL) => {
      const u = urlOf(req);
      if (u.includes("q=Slow")) {
        return new Promise<void>((resolve) => {
          pending.push(resolve);
        }).then(() => echoModule(req));
      }
      return echoModule(req);
    });
    vi.stubGlobal("fetch", fetchMock);
    return { release: () => pending.splice(0).forEach((f) => f()), fetchMock };
  }

  it("1: a pending Enter is cancelled by focus leaving the box, so a late answer never navigates", async () => {
    vi.useFakeTimers();
    const s = slowFetch();
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "Other");
    await vi.advanceTimersByTimeAsync(120);
    type(root, "Slow");
    i.dispatchEvent(key("Enter")); // pending: "Slow" hasn't answered yet
    await vi.advanceTimersByTimeAsync(10);
    const outside = document.createElement("button");
    document.body.append(outside);
    i.dispatchEvent(
      new FocusEvent("focusout", { bubbles: true, relatedTarget: outside }),
    );
    s.release();
    await vi.advanceTimersByTimeAsync(10);
    expect(window.location.pathname).toBe("/tok/x"); // never navigated
  });

  it("1: a pending Enter is cancelled by a route change (e.g. a sidebar link)", async () => {
    vi.useFakeTimers();
    const s = slowFetch();
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "Other");
    await vi.advanceTimersByTimeAsync(120);
    type(root, "Slow");
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(10);
    window.history.pushState(null, "", "/tok/elsewhere");
    window.dispatchEvent(new PopStateEvent("popstate"));
    await vi.advanceTimersByTimeAsync(0);
    s.release();
    await vi.advanceTimersByTimeAsync(10);
    expect(window.location.pathname).toBe("/tok/elsewhere"); // unchanged
  });

  it("1: a pending Enter is cancelled by clicking a different, already-visible result", async () => {
    vi.useFakeTimers();
    const s = slowFetch();
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "Other");
    await vi.advanceTimersByTimeAsync(120);
    type(root, "Slow");
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(10);
    // The stale "Other" option is still on screen (results haven't
    // been replaced yet): clicking it is a deliberate, different
    // choice.
    options(root)[0]?.click();
    await vi.advanceTimersByTimeAsync(0);
    expect(window.location.pathname).toBe("/tok/docs/tree/Other");
    s.release();
    await vi.advanceTimersByTimeAsync(10);
    expect(window.location.pathname).toBe("/tok/docs/tree/Other"); // unchanged
  });

  it("3: a stale error from an earlier query doesn't cancel a newer pending Enter", async () => {
    vi.useFakeTimers();
    let resolveGood: (() => void) | undefined;
    const fetchMock = vi.fn((req: RequestInfo | URL) => {
      const u = urlOf(req);
      if (u.includes("q=Err")) {
        return Promise.resolve(new Response("boom", { status: 500 }));
      }
      if (u.includes("q=Good")) {
        return new Promise<void>((resolve) => {
          resolveGood = resolve;
        }).then(() => echoModule(req));
      }
      return echoModule(req);
    });
    vi.stubGlobal("fetch", fetchMock);
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "Err");
    await vi.advanceTimersByTimeAsync(120);
    expect(status(root)).toBe("Search failed.");
    type(root, "Good");
    i.dispatchEvent(key("Enter")); // pending on "Good"; error() is
    // still "Err"'s (stale), but settledQuery() isn't "Good" yet.
    await vi.advanceTimersByTimeAsync(10);
    resolveGood?.();
    await vi.advanceTimersByTimeAsync(10);
    expect(window.location.pathname).toBe("/tok/docs/tree/Good");
  });

  it("6: no refetch while partial but the header popup is closed", async () => {
    vi.useFakeTimers();
    const partial = {
      generation: 1,
      query: "map",
      partial: true,
      matches: 1,
      results: [{ kind: "module", name: "Data.Map", ref: "Data.Map" }],
    };
    const fetchMock = vi.fn(() => Promise.resolve(jsonResponse(200, partial)));
    vi.stubGlobal("fetch", fetchMock);
    const { root, setIndexing } = mount({ placement: "header" });
    const i = input(root);
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(fetchMock).toHaveBeenCalledTimes(1);
    i.dispatchEvent(key("Escape")); // closes the popup, keeps the text
    expect(i.getAttribute("aria-expanded")).toBe("false");
    // "Done" normally bypasses the throttle, but nothing is shown.
    setIndexing({
      generation: 1,
      side: "tree",
      total: 10,
      ready: 10,
      failed: 0,
    });
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock).toHaveBeenCalledTimes(1);
  });

  it("6: reopening the popup refetches once if its answer is still partial", async () => {
    vi.useFakeTimers();
    const partial = {
      generation: 1,
      query: "map",
      partial: true,
      matches: 1,
      results: [{ kind: "module", name: "Data.Map", ref: "Data.Map" }],
    };
    const fetchMock = vi.fn(() => Promise.resolve(jsonResponse(200, partial)));
    vi.stubGlobal("fetch", fetchMock);
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    expect(fetchMock).toHaveBeenCalledTimes(1);
    i.dispatchEvent(key("Escape"));
    i.focus();
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock).toHaveBeenCalledTimes(2); // caught up once
  });

  it("6: reopening doesn't refetch when the shown answer is already full", async () => {
    vi.useFakeTimers();
    const fetchMock = stubFetch({
      "/tok/api/search/tree?q=map": [200, fixture("search")], // partial: false
    });
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "map");
    await vi.advanceTimersByTimeAsync(120);
    const before = fetchMock.mock.calls.length;
    i.dispatchEvent(key("Escape"));
    i.focus();
    await vi.advanceTimersByTimeAsync(10);
    expect(fetchMock.mock.calls.length).toBe(before);
  });
});

describe("DocsView decl-notice box really searches", () => {
  afterEach(() => {
    unmountApp();
    vi.unstubAllGlobals();
  });

  it("a missing anchor's notice box fetches and shows server results", async () => {
    stubFetch({
      "/tok/api/files/tree": [200, fixture("files")],
      "/tok/api/modules/tree": [200, fixture("modules")],
      "/tok/api/module/tree/Page": [200, cborFixture("module-page")],
      "/tok/api/search/tree?q=Nope": [
        200,
        {
          generation: 1,
          query: "Nope",
          partial: false,
          matches: 1,
          results: [{ kind: "module", name: "Other", ref: "Other" }],
        },
      ],
    });
    const main = mountAppAt("/tok/docs/tree/Page#type%3ANope").querySelector(
      "main",
    );
    if (main === null) throw new Error("no main");
    await vi.waitFor(() => {
      expect(main.querySelector(".decl-missing")).not.toBeNull();
    });
    await vi.waitFor(() => {
      expect(options(main)).toHaveLength(1);
    });
    expect(options(main)[0]?.textContent).toContain("Other");
  });
});

describe("NotFound page: uses the server search", () => {
  afterEach(() => {
    unmountApp();
    vi.unstubAllGlobals();
  });

  it("prefilled from the URL, server search, mouse-selects and navigates", async () => {
    stubFetch({
      "/tok/api/files/tree": [200, fixture("files")],
      "/tok/api/modules/tree": [200, fixture("modules")],
      "/tok/api/search/tree?q=No.Such": [
        200,
        {
          generation: 1,
          query: "No.Such",
          partial: false,
          matches: 0,
          results: [],
        },
      ],
      "/tok/api/search/tree?q=Shapes": [
        200,
        {
          generation: 1,
          query: "Shapes",
          partial: false,
          matches: 1,
          results: [{ kind: "module", name: "Shapes", ref: "Shapes" }],
        },
      ],
    });
    const main = mountAppAt("/tok/docs/tree/No.Such").querySelector("main");
    if (main === null) throw new Error("no main");
    await vi.waitFor(() => {
      expect(input(main).value).toBe("No.Such");
      expect(status(main)).toBe("No results.");
    });
    type(main, "Shapes");
    await vi.waitFor(() => {
      expect(options(main)).toHaveLength(1);
    });
    options(main)[0]?.click();
    await vi.waitFor(() => {
      expect(window.location.pathname).toBe("/tok/docs/tree/Shapes");
    });
  });
});

// Text search in the box (D-309).
describe("SearchBox — text in double quotes", () => {
  // Names: none. Text: the text-search fixture, for any q.
  function textFetch() {
    const mock = vi.fn((req: RequestInfo | URL): Promise<Response> => {
      const u = urlOf(req);
      const q = decodeURIComponent(
        (u.split("q=")[1] ?? "").split("&")[0] ?? "",
      );
      if (u.includes("/api/text-search/")) {
        const t = fixture("text-search") as Record<string, unknown>;
        return Promise.resolve(jsonResponse(200, { ...t, query: q }));
      }
      return Promise.resolve(
        jsonResponse(200, {
          generation: 1,
          query: q,
          partial: false,
          matches: 0,
          results: [],
        }),
      );
    });
    vi.stubGlobal("fetch", mock);
    const calls = (part: string) =>
      mock.mock.calls.map(([u]) => urlOf(u)).filter((u) => u.includes(part));
    return { calls };
  }

  it("name mode: the last option is \"Search text for '…'\"", async () => {
    vi.useFakeTimers();
    vi.stubGlobal("fetch", vi.fn(echoModule));
    const { root } = mount({ placement: "header" });
    type(root, "  Other ");
    // Not before its names land: a quick ArrowDown + Enter would take it.
    await vi.advanceTimersByTimeAsync(100);
    expect(allOptions(root)).toEqual([]);
    await vi.advanceTimersByTimeAsync(20);
    const all = allOptions(root);
    expect(all).toHaveLength(2);
    expect(all[1]?.dataset.kind).toBe("text");
    expect(all[1]?.textContent).toBe("Search text for 'Other'");
    expect(all[1]?.getAttribute("href")).toBe("/tok/search/tree?q=Other");
  });

  it("picking the text row fills the box with quotes and shows hits", async () => {
    vi.useFakeTimers();
    const { calls } = textFetch();
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "main");
    await vi.advanceTimersByTimeAsync(120);
    const row = allOptions(root)[0];
    expect(row?.dataset.kind).toBe("text");
    row?.click();
    expect(i.value).toBe('"main"');
    expect(i.getAttribute("aria-expanded")).toBe("true");
    // No debounce: the pick was not a keystroke.
    await vi.advanceTimersByTimeAsync(0);
    expect(calls("api/text-search")).toEqual([
      "/tok/api/text-search/tree?q=main&limit=8",
    ]);
    const kinds = allOptions(root).map((a) => a.dataset.kind);
    expect(kinds).toEqual([...Array<string>(7).fill("hit"), "all"]);
    expect(allOptions(root)[7]?.textContent).toBe("All results (7)");
    expect(status(root)).toBe("7 matching lines.");
    const hit = allOptions(root)[0];
    expect(hit?.textContent).toContain("app/Main.hs:1");
    expect(hit?.querySelector("mark")?.textContent).toBe("main");
  });

  it("no names: Enter takes the text row", async () => {
    vi.useFakeTimers();
    textFetch();
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "zzz");
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(130);
    expect(i.value).toBe('"zzz"');
    expect(window.location.pathname).toBe("/tok/x");
  });

  it('unclosed "fo: no request, one row; Enter closes the quote', async () => {
    vi.useFakeTimers();
    const { calls } = textFetch();
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, '"fo');
    await vi.advanceTimersByTimeAsync(500);
    expect(calls("/api/")).toEqual([]);
    const all = allOptions(root);
    expect(all).toHaveLength(1);
    expect(all[0]?.textContent).toBe("Search text for 'fo'");
    expect(status(root)).toBe("Close the quote to search text.");
    expect(root.querySelector(".search-live")?.textContent).toBe(
      "Close the quote to search text.",
    );
    i.dispatchEvent(key("Enter"));
    expect(i.value).toBe('"fo"');
    await vi.advanceTimersByTimeAsync(0);
    expect(calls("/api/")).toEqual(["/tok/api/text-search/tree?q=fo&limit=8"]);
  });

  it('closed "…": debounced; a lone quote or "" only shows a hint', async () => {
    vi.useFakeTimers();
    const { calls } = textFetch();
    const { root } = mount({ placement: "header" });
    for (const q of ['"', '""', ' "" ']) {
      type(root, q);
      await vi.advanceTimersByTimeAsync(200);
      expect(allOptions(root)).toEqual([]);
      expect(status(root)).toBe("Type text between the quotes.");
    }
    expect(calls("/api/")).toEqual([]);
    type(root, '"a "b" ');
    await vi.advanceTimersByTimeAsync(100);
    expect(calls("/api/")).toEqual([]);
    expect(status(root)).toBe("Searching…");
    await vi.advanceTimersByTimeAsync(20);
    expect(calls("/api/")).toEqual([
      "/tok/api/text-search/tree?q=a%20%22b&limit=8",
    ]);
  });

  it("Enter with nothing active opens the results page, without waiting", async () => {
    vi.useFakeTimers();
    textFetch();
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, '"a+b"');
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(0);
    expect(window.location.pathname).toBe("/tok/search/tree");
    expect(window.location.search).toBe("?q=a%2Bb");
    expect(i.getAttribute("aria-expanded")).toBe("false");
    expect(i.value).toBe('"a+b"');
  });

  it("a hit and the all-results row have no tip", async () => {
    vi.useFakeTimers();
    vi.spyOn(HTMLElement.prototype, "scrollWidth", "get").mockReturnValue(200);
    vi.spyOn(HTMLElement.prototype, "clientWidth", "get").mockReturnValue(100);
    textFetch();
    const { root } = mount({ placement: "header" });
    type(root, '"main"');
    await vi.advanceTimersByTimeAsync(120);
    const all = allOptions(root);
    expect(all.length).toBeGreaterThan(1);
    for (const a of all) expect(a.hasAttribute("data-tip")).toBe(false);
  });

  it("a hit: arrows then Enter land on its line, with the match in the state", async () => {
    vi.useFakeTimers();
    textFetch();
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, '"main"');
    await vi.advanceTimersByTimeAsync(120);
    i.dispatchEvent(key("ArrowDown"));
    expect(i.getAttribute("aria-activedescendant")).toBe(
      allOptions(root)[0]?.id,
    );
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(0);
    expect(window.location.pathname).toBe("/tok/src/tree/app/Main.hs");
    expect(window.location.hash).toBe("#L1");
    expect(window.history.state).toMatchObject({
      codeJump: true,
      cp: 14,
      len: 4,
    });
  });

  it("the hit link carries its landing state for a click", async () => {
    vi.useFakeTimers();
    textFetch();
    const { root } = mount({ placement: "header" });
    type(root, '"main"');
    await vi.advanceTimersByTimeAsync(120);
    const a = allOptions(root)[1];
    expect(a?.getAttribute("href")).toBe("/tok/src/tree/app/Main.hs#L4");
    expect(JSON.parse(a?.getAttribute("state") ?? "null")).toEqual({
      codeJump: true,
      cp: 1,
      len: 4,
    });
    const last = allOptions(root).at(-1);
    expect(last?.getAttribute("href")).toBe("/tok/search/tree?q=main");
  });

  it("the arrows go down to All results and stop there", async () => {
    vi.useFakeTimers();
    textFetch();
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, '"main"');
    await vi.advanceTimersByTimeAsync(120);
    for (let n = 0; n < 12; n++) i.dispatchEvent(key("ArrowDown"));
    const last = allOptions(root).at(-1);
    expect(i.getAttribute("aria-activedescendant")).toBe(last?.id);
    i.dispatchEvent(key("Enter"));
    await vi.advanceTimersByTimeAsync(0);
    expect(window.location.pathname + window.location.search).toBe(
      "/tok/search/tree?q=main",
    );
  });

  it("the page box: the hint is visible, the modes work there too", async () => {
    vi.useFakeTimers();
    const { calls } = textFetch();
    const { root } = mount({ placement: "page", initialQuery: '"main"' });
    const i = input(root);
    const hint = document.getElementById(
      i.getAttribute("aria-describedby") ?? "",
    );
    expect(hint?.className).toBe("search-hint");
    await vi.advanceTimersByTimeAsync(0);
    // Prefilled: at once.
    expect(calls("api/text-search")).toHaveLength(1);
    expect(allOptions(root).at(-1)?.dataset.kind).toBe("all");
  });
});

describe("SearchBox — text mode, review round 1", () => {
  // Names: one module named after q. Text: the fixture for q, or what
  // texts[q] says (a status, or a delay in ms before the answer).
  function fetchWith(
    texts: Record<
      string,
      { status?: number; delay?: number; stopped?: boolean }
    > = {},
  ) {
    const mock = vi.fn((req: RequestInfo | URL): Promise<Response> => {
      const u = urlOf(req);
      if (!u.includes("/api/text-search/")) return echoModule(req);
      const q = decodeURIComponent(
        (u.split("q=")[1] ?? "").split("&")[0] ?? "",
      );
      const o = texts[q] ?? {};
      const t = fixture("text-search") as Record<string, unknown>;
      const res =
        o.status !== undefined
          ? jsonResponse(o.status, "bad")
          : jsonResponse(200, { ...t, query: q, stopped: o.stopped ?? false });
      if (o.delay === undefined) return Promise.resolve(res);
      return new Promise((r) => setTimeout(() => r(res), o.delay));
    });
    vi.stubGlobal("fetch", mock);
    return () =>
      mock.mock.calls
        .map(([u]) => urlOf(u))
        .filter((u) => u.includes("/api/text-search/"));
  }
  const live = (c: ParentNode) =>
    c.querySelector(".search-live")?.textContent ?? "";

  it("a mode switch: each answer is announced, never a stale 'No results.'", async () => {
    vi.useFakeTimers();
    fetchWith();
    const { root } = mount({ placement: "header" });
    type(root, "Other");
    await vi.advanceTimersByTimeAsync(120);
    expect(live(root)).toBe("1 result.");
    type(root, '"Other"');
    expect(status(root)).toBe("Searching…");
    await vi.advanceTimersByTimeAsync(120);
    expect(live(root)).toBe("7 matching lines.");
    // Back to names: the name search had settled for "" meanwhile.
    type(root, "Other");
    expect(status(root)).toBe("Searching…");
    expect(live(root)).toBe("7 matching lines.");
    await vi.advanceTimersByTimeAsync(60);
    expect(live(root)).not.toBe("No results.");
    await vi.advanceTimersByTimeAsync(60);
    expect(status(root)).toBe("1 result.");
    expect(live(root)).toBe("1 result.");
  });

  it("name to name: the shown count stays until the new answer (D-209)", async () => {
    vi.useFakeTimers();
    fetchWith();
    const { root } = mount({ placement: "header" });
    type(root, "Other");
    await vi.advanceTimersByTimeAsync(120);
    expect(status(root)).toBe("1 result.");
    type(root, "Othe");
    expect(status(root)).toBe("1 result.");
    await vi.advanceTimersByTimeAsync(120);
    expect(live(root)).toBe("1 result.");
    expect(options(root)[0]?.textContent).toContain("Othe");
  });

  it("stopped: the status says the search is incomplete", async () => {
    vi.useFakeTimers();
    fetchWith({ main: { stopped: true } });
    const { root } = mount({ placement: "header" });
    type(root, '"main"');
    await vi.advanceTimersByTimeAsync(120);
    expect(status(root)).toBe(
      "7 matching lines. Search stopped early: incomplete.",
    );
    expect(live(root)).toBe(status(root));
  });

  it("an error is for its own text: a new text shows Searching…", async () => {
    vi.useFakeTimers();
    fetchWith({ bad: { status: 500 }, good: { delay: 500 } });
    const { root } = mount({ placement: "header" });
    type(root, '"bad"');
    await vi.advanceTimersByTimeAsync(120);
    expect(status(root)).toBe("Search failed.");
    expect(live(root)).toBe("Search failed.");
    expect(allOptions(root)).toEqual([]);
    type(root, '"good"');
    expect(status(root)).toBe("Searching…");
    await vi.advanceTimersByTimeAsync(200);
    expect(status(root)).toBe("Searching…");
    await vi.advanceTimersByTimeAsync(500);
    expect(status(root)).toBe("7 matching lines.");
  });

  it("a stale text answer (out of order) is dropped", async () => {
    vi.useFakeTimers();
    fetchWith({ ma: { delay: 1000 } });
    const { root } = mount({ placement: "header" });
    type(root, '"ma"');
    await vi.advanceTimersByTimeAsync(120);
    type(root, '"main"');
    await vi.advanceTimersByTimeAsync(120);
    expect(allOptions(root).at(-1)?.getAttribute("href")).toBe(
      "/tok/search/tree?q=main",
    );
    await vi.advanceTimersByTimeAsync(1000);
    expect(allOptions(root).at(-1)?.getAttribute("href")).toBe(
      "/tok/search/tree?q=main",
    );
    expect(status(root)).toBe("7 matching lines.");
  });

  it("too long between the quotes: a note, no request", async () => {
    vi.useFakeTimers();
    const calls = fetchWith();
    const { root } = mount({
      placement: "page",
      initialQuery: `"${"a".repeat(129)}"`,
    });
    const i = input(root);
    // Prefilled: capped to 128 code points, so the quote is open.
    expect(i.value).toHaveLength(128);
    type(root, `"${"a".repeat(129)}"`);
    await vi.advanceTimersByTimeAsync(200);
    expect(calls()).toEqual([]);
    expect(allOptions(root)).toEqual([]);
    expect(status(root)).toBe("Text too long: at most 128 characters.");
    expect(live(root)).toBe("Text too long: at most 128 characters.");
    type(root, `"${"a".repeat(128)}"`);
    await vi.advanceTimersByTimeAsync(120);
    expect(calls()).toHaveLength(1);
  });

  it("Enter before the names land, then the text row: text hits come at once", async () => {
    vi.useFakeTimers();
    // Names: none for zzz.
    const names = vi.fn((req: RequestInfo | URL) => {
      const u = urlOf(req);
      if (u.includes("/api/text-search/")) {
        const t = fixture("text-search") as Record<string, unknown>;
        return Promise.resolve(jsonResponse(200, { ...t, query: "zzz" }));
      }
      return Promise.resolve(
        jsonResponse(200, {
          generation: 1,
          query: "zzz",
          partial: false,
          matches: 0,
          results: [],
        }),
      );
    });
    vi.stubGlobal("fetch", names);
    const { root } = mount({ placement: "header" });
    const i = input(root);
    type(root, "zzz");
    i.dispatchEvent(key("Enter"));
    // The names land (Enter flushed the debounce), the text row is
    // taken from an effect: the text fetch must not wait 120 ms more.
    await vi.advanceTimersByTimeAsync(5);
    expect(i.value).toBe('"zzz"');
    const text = names.mock.calls
      .map(([u]) => urlOf(u))
      .filter((u) => u.includes("/api/text-search/"));
    expect(text).toEqual(["/tok/api/text-search/tree?q=zzz&limit=8"]);
    expect(allOptions(root).at(-1)?.dataset.kind).toBe("all");
  });

  it("the page box's search region has the input's label", () => {
    const { root } = mount({ placement: "page" });
    expect(
      root.querySelector("[role=search]")?.getAttribute("aria-label"),
    ).toBe("Search modules and names, file paths, or text in double quotes");
  });
});

describe("SearchBox — sides (G15, D-332)", () => {
  const fetched = (): string[] =>
    vi.mocked(fetch).mock.calls.map(([u]) => urlOf(u));

  it("asks the page's side; hits link to it; a side change asks again", async () => {
    vi.useFakeTimers();
    vi.stubGlobal("fetch", vi.fn(echoModule));
    const [side, setSide] = createSignal<Side>("head");
    // eslint-disable-next-line solid/reactivity -- read by the box
    const { root } = mount({ placement: "header" }, "/tok/x", side);
    type(root, "Map");
    await vi.advanceTimersByTimeAsync(120);
    expect(fetched()).toEqual(["/tok/api/search/head?q=Map"]);
    expect(options(root)[0]?.getAttribute("href")).toBe("/tok/docs/head/Map");
    expect(allOptions(root).at(-1)?.getAttribute("href")).toBe(
      "/tok/search/head?q=Map",
    );
    setSide("base");
    // At once, no debounce; nothing of head's answer meanwhile.
    expect(options(root)).toEqual([]);
    await vi.advanceTimersByTimeAsync(0);
    expect(fetched().at(-1)).toBe("/tok/api/search/base?q=Map");
    expect(options(root)[0]?.getAttribute("href")).toBe("/tok/docs/base/Map");
  });

  it("text hits keep the side", async () => {
    vi.useFakeTimers();
    vi.stubGlobal(
      "fetch",
      vi.fn((req: RequestInfo | URL) => {
        const u = urlOf(req);
        const q = decodeURIComponent(
          (u.split("q=")[1] ?? "").split("&")[0] ?? "",
        );
        const t = fixture("text-search") as Record<string, unknown>;
        return Promise.resolve(jsonResponse(200, { ...t, query: q }));
      }),
    );
    const { root } = mount({ placement: "header" }, "/tok/x", () => "base");
    type(root, '"main"');
    await vi.advanceTimersByTimeAsync(120);
    expect(fetched()).toEqual(["/tok/api/text-search/base?q=main&limit=8"]);
    const hrefs = allOptions(root).map((a) => a.getAttribute("href") ?? "");
    expect(hrefs.length).toBeGreaterThan(1);
    for (const h of hrefs) expect(h).toMatch(/^\/tok\/(src|search)\/base[/?]/);
  });

  it("a page with no side in diff mode searches head", async () => {
    vi.stubGlobal("fetch", vi.fn(echoModule));
    const root = mountAppAt("/tok", undefined, undefined, null, {
      mode: "diff",
      spec: "a..b",
      base: { label: "a", commit: "1" },
      head: { label: "b", commit: "2" },
      mergeBases: null,
    });
    type(root.querySelector(".frame-header") ?? root, "Map");
    await vi.waitFor(() => {
      expect(fetched()).toContain("/tok/api/search/head?q=Map");
    });
  });
});
