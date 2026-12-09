import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { cbor, stubFetch } from "../../test/fixtures";
import { fakeLayout } from "../../test/layout";
import { mountAppAt, unmountApp } from "../../test/mount";
import { diffSession } from "../../test/sessions";
import { defaultPrefs, type Prefs } from "../api/prefs";
import { checked, menuItem, pickView, viewButton } from "../../test/menu";
import { texts } from "./DiffView";
import { stepTexts } from "./words";

// 21 lines a side; line 11 differs. Rows: 10 equal, 1 removed, 1
// added, 10 equal.
const same = Array.from({ length: 10 }, (_, i) => `e${i + 1}`);
const after = Array.from({ length: 10 }, (_, i) => `e${i + 12}`);
const baseText = [...same, "xold foo", ...after].join("\n") + "\n";
const headText = [...same, "new bar", ...after].join("\n") + "\n";

function diffBody(over: Record<string, unknown> = {}) {
  return cbor({
    generation: 1,
    path: "src/A.hs",
    oldPath: null,
    status: "modified",
    similarity: null,
    note: null,
    ignoreWhitespace: false,
    base: { kind: "text" },
    head: { kind: "text" },
    diff: {
      kind: "lines",
      runs: [
        ["equal", 10],
        ["delete", 1],
        ["insert", 1],
        ["equal", 10],
      ],
      crlfLines: 0,
      bom: null,
    },
    ...over,
  });
}

const file = (text: string, generation = 1) =>
  cbor({ generation, filtered: false, kind: "text", text });

// Base's line 11: "old" (from column 1) links to its own line 1 (a
// local), "foo" to src/B.hs line 3.
const baseSource = cbor({
  generation: 1,
  path: "src/A.hs",
  ref: "A",
  tier: { kind: "syntactic", reason: "no-hie" },
  partial: false,
  filtered: false,
  highlight: "lexed",
  runs: [11, 2, 0, 5, 2, 2, 0, 6, 0, 9, 2, 1],
  regions: [],
  targets: [
    ["decl", "B", "src/B.hs", 3, "val:foo", [], 1, null, false],
    ["local", 1, 1],
  ],
  outline: [],
});

function open(
  url: string,
  routes: Record<string, [number, unknown]> = {},
  browse = false,
  prefs?: Prefs,
) {
  const fetch = stubFetch({
    "/tok/api/diff/src/A.hs": [200, diffBody()],
    "/tok/api/file/base/src/A.hs": [200, file(baseText)],
    "/tok/api/file/head/src/A.hs": [200, file(headText)],
    "/tok/api/source/base/src/A.hs": [200, baseSource],
    "/tok/api/prefs": [200, defaultPrefs],
    ...routes,
  });
  const root = mountAppAt(
    url,
    prefs,
    undefined,
    null,
    browse ? undefined : diffSession,
  );
  const main = root.querySelector("main");
  if (main === null) throw new Error("no main");
  return { main, fetch };
}

const urls = (fetch: ReturnType<typeof stubFetch>) =>
  fetch.mock.calls.map((c) => c[0] as string);

const grid = (main: HTMLElement) =>
  main.querySelector<HTMLElement>('[role="grid"]');

async function ready(main: HTMLElement): Promise<HTMLElement> {
  await vi.waitFor(() => expect(grid(main)).not.toBeNull());
  return grid(main)!;
}

const labels = (main: HTMLElement) =>
  [...main.querySelectorAll('[role="row"]')].map(
    (r) =>
      r.querySelector('[role="rowheader"]')?.getAttribute("aria-label") ??
      r.querySelector(".diff-gap-text")?.textContent,
  );

beforeEach(() => fakeLayout());

afterEach(() => {
  unmountApp();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

describe("DiffView", () => {
  it("browse mode: a note, no fetch", async () => {
    const { main, fetch } = open("/tok/diff/src/A.hs", {}, true);
    await vi.waitFor(() => expect(main.textContent).toContain(texts.notDiff));
    expect(urls(fetch).some((u) => u.startsWith("/tok/api/diff"))).toBe(false);
  });

  it("rows from the runs, with gaps and names (G23)", async () => {
    const { main } = open("/tok/diff/src/A.hs");
    const g = await ready(main);
    expect(g.getAttribute("aria-label")).toBe("Diff of src/A.hs");
    expect(g.getAttribute("aria-rowcount")).toBe("10");
    expect(labels(main)).toEqual([
      "7 lines hidden, 1 to 7",
      "line 8, unchanged",
      "line 9, unchanged",
      "line 10, unchanged",
      "removed line 11",
      "added line 11",
      "line 12, unchanged",
      "line 13, unchanged",
      "line 14, unchanged",
      "7 lines hidden, 15 to 21",
    ]);
    const cells = [...main.querySelectorAll(".diff-row .code-cell")].map(
      (c) => c.textContent,
    );
    expect(cells.slice(3, 5)).toEqual(["xold foo", "new bar"]);
    expect(
      [...main.querySelectorAll('[role="row"]')].map((r) =>
        r.getAttribute("aria-rowindex"),
      ),
    ).toEqual(["1", "2", "3", "4", "5", "6", "7", "8", "9", "10"]);
    // Numbers come from CSS.
    const removed = main.querySelector(".diff-delete .code-num");
    expect(removed?.getAttribute("data-b")).toBe("11");
    expect(removed?.getAttribute("data-h")).toBe("");
    expect(removed?.textContent).toBe("");
    // One Tab stop.
    expect(main.querySelectorAll('[role="grid"] [tabindex="0"]')).toHaveLength(
      1,
    );
  });

  it("links on a removed line go to base; same-file ones to the diff hash", async () => {
    const { main, fetch } = open("/tok/diff/src/A.hs");
    await ready(main);
    await vi.waitFor(() =>
      expect(main.querySelectorAll(".diff-delete a.code-link")).toHaveLength(2),
    );
    const hrefs = [...main.querySelectorAll(".diff-delete a.code-link")].map(
      (a) => a.getAttribute("href"),
    );
    expect(hrefs).toEqual([
      "/tok/diff/src/A.hs#base-L1",
      "/tok/src/base/src/B.hs#L3",
    ]);
    // Head has no highlight here: plain.
    expect(main.querySelector(".diff-insert a")).toBeNull();
    expect(urls(fetch)).toEqual(
      expect.arrayContaining([
        "/tok/api/source/base/src/A.hs",
        "/tok/api/source/head/src/A.hs",
      ]),
    );
  });

  it("a gap opens; whole file shows every row", async () => {
    const { main } = open("/tok/diff/src/A.hs");
    const g = await ready(main);
    const button = main.querySelector<HTMLButtonElement>(".diff-gap-button");
    expect(button?.textContent).toBe("Show 7");
    expect(button?.getAttribute("aria-label")).toBe("Show 7 lines, 1 to 7");
    button?.click();
    await vi.waitFor(() => expect(g.getAttribute("aria-rowcount")).toBe("16"));
    // Focus on the first line shown.
    expect(
      document.activeElement?.closest(".code-row")?.getAttribute("data-key"),
    ).toBe("0");
    expect(checked(main, texts.wholeFile)).toBe("false");
    pickView(main, texts.wholeFile);
    await vi.waitFor(() => expect(g.getAttribute("aria-rowcount")).toBe("22"));
    expect(checked(main, texts.wholeFile)).toBe("true");
    pickView(main, texts.wholeFile);
    // Back to what was open.
    await vi.waitFor(() => expect(g.getAttribute("aria-rowcount")).toBe("16"));
  });

  it("a hash on a hidden line opens its gap and marks the row", async () => {
    const { main } = open("/tok/diff/src/A.hs#head-L18");
    const g = await ready(main);
    await vi.waitFor(() =>
      expect(main.querySelector(".code-line-target")).not.toBeNull(),
    );
    const marked = main.querySelector(".code-line-target");
    expect(marked?.querySelector(".code-num")?.getAttribute("aria-label")).toBe(
      "line 18, unchanged",
    );
    // Rows 14..20 (lines 15..21) shown: the gap is gone.
    expect(g.getAttribute("aria-rowcount")).toBe("16");
    expect(
      main.querySelector('.diff-text > [role="status"]')?.textContent,
    ).toBe("Head line 18 marked.");
  });

  it("an equal row answers to the base hash too; past the end marks none", async () => {
    const { main } = open("/tok/diff/src/A.hs#base-L9");
    await ready(main);
    await vi.waitFor(() =>
      expect(
        main
          .querySelector(".code-line-target .code-num")
          ?.getAttribute("aria-label"),
      ).toBe("line 9, unchanged"),
    );
    unmountApp();
    const again = open("/tok/diff/src/A.hs#base-L99");
    await ready(again.main);
    expect(again.main.querySelector(".code-line-target")).toBeNull();
  });

  it("keys: rows, then the buttons of a gap", async () => {
    const { main } = open("/tok/diff/src/A.hs");
    const g = await ready(main);
    const stop = g.querySelector<HTMLElement>('[tabindex="0"]')!;
    stop.focus();
    expect(stop.classList.contains("diff-gap-cell")).toBe(true);
    const key = (k: string) =>
      document.activeElement?.dispatchEvent(
        new KeyboardEvent("keydown", { key: k, bubbles: true }),
      );
    key("ArrowRight");
    expect(document.activeElement?.textContent).toBe("Show 7");
    key("ArrowDown");
    expect(
      document.activeElement?.closest(".code-row")?.getAttribute("data-key"),
    ).toBe("7");
    key("End");
    expect(document.activeElement?.classList.contains("diff-gap-cell")).toBe(
      true,
    );
  });

  it("texts that don't fit the runs: a note", async () => {
    const warn = vi.spyOn(console, "warn").mockImplementation(() => {});
    const { main } = open("/tok/diff/src/A.hs", {
      "/tok/api/file/head/src/A.hs": [200, file(headText + "more\n")],
    });
    await vi.waitFor(() => expect(main.textContent).toContain(texts.mismatch));
    expect(warn).toHaveBeenCalledOnce();
    expect(grid(main)).toBeNull();
  });

  it("404 and 500", async () => {
    let { main } = open("/tok/diff/src/A.hs", {
      "/tok/api/diff/src/A.hs": [404, { error: "not found" }],
    });
    await vi.waitFor(() => expect(main.textContent).toContain(texts.notFound));
    unmountApp();
    ({ main } = open("/tok/diff/src/A.hs", {
      "/tok/api/diff/src/A.hs": [500, "boom"],
    }));
    await vi.waitFor(() => expect(main.textContent).toContain(texts.failed));
  });

  it("an added file: base is empty and not fetched", async () => {
    const { main, fetch } = open("/tok/diff/src/A.hs", {
      "/tok/api/diff/src/A.hs": [
        200,
        diffBody({
          status: "added",
          base: { kind: "absent" },
          diff: {
            kind: "lines",
            runs: [["insert", 21]],
            crlfLines: 0,
            bom: null,
          },
        }),
      ],
    });
    const g = await ready(main);
    expect(g.getAttribute("aria-rowcount")).toBe("21");
    expect(urls(fetch)).not.toContain("/tok/api/file/base/src/A.hs");
  });

  it("not text: the note says why", async () => {
    const { main } = open("/tok/diff/src/A.hs", {
      "/tok/api/diff/src/A.hs": [
        200,
        diffBody({
          base: { kind: "binary", size: 3 },
          head: { kind: "binary", size: 4 },
          diff: { kind: "not-text" },
        }),
      ],
    });
    await vi.waitFor(() =>
      expect(main.querySelector(".file-note")?.textContent).toBe(
        "Binary file changed (3 bytes → 4 bytes).",
      ),
    );
    expect(main.querySelector(".code-toolbar")).toBeNull();
  });

  it("ws=ignore asks for it; a ws change fetches the diff only", async () => {
    const { main, fetch } = open("/tok/diff/src/A.hs", {
      "/tok/api/diff/src/A.hs?ws=ignore": [
        200,
        diffBody({ ignoreWhitespace: true }),
      ],
    });
    await ready(main);
    const texts0 = urls(fetch).filter((u) =>
      u.startsWith("/tok/api/file/"),
    ).length;
    expect(texts0).toBe(2);
    window.history.pushState(null, "", "/tok/diff/src/A.hs?ws=ignore");
    window.dispatchEvent(new PopStateEvent("popstate"));
    await vi.waitFor(() =>
      expect(urls(fetch)).toContain("/tok/api/diff/src/A.hs?ws=ignore"),
    );
    await ready(main);
    expect(
      urls(fetch).filter((u) => u.startsWith("/tok/api/file/")).length,
    ).toBe(2);
  });

  it("↑ onto a gap lands on its cell, not a button", async () => {
    const { main } = open("/tok/diff/src/A.hs");
    const g = await ready(main);
    // "old" starts at column 1, like the gap's first button.
    await vi.waitFor(() =>
      expect(main.querySelector(".diff-delete a.code-link")).not.toBeNull(),
    );
    main.querySelector<HTMLElement>(".diff-delete a.code-link")!.focus();
    const key = (k: string) =>
      document.activeElement?.dispatchEvent(
        new KeyboardEvent("keydown", { key: k, bubbles: true }),
      );
    for (let i = 0; i < 4; i++) key("ArrowUp");
    expect(document.activeElement?.classList.contains("diff-gap-cell")).toBe(
      true,
    );
    // The goal column stays: back down, on the link at column 1.
    for (let i = 0; i < 4; i++) key("ArrowDown");
    expect(document.activeElement?.textContent).toBe("old");
    expect(g.contains(document.activeElement)).toBe(true);
  });

  it("head text from another snapshot than the diff: a note", async () => {
    const warn = vi.spyOn(console, "warn").mockImplementation(() => {});
    const { main } = open("/tok/diff/src/A.hs", {
      "/tok/api/file/head/src/A.hs": [200, file(headText, 2)],
    });
    await vi.waitFor(() => expect(main.textContent).toContain(texts.mismatch));
    expect(warn).toHaveBeenCalledOnce();
    expect(grid(main)).toBeNull();
  });

  it.each([
    [{ base: { kind: "absent" } }, texts.emptyAdded],
    [{ head: { kind: "absent" } }, texts.emptyRemoved],
    [{}, texts.empty],
  ])("no rows: a note, no toolbar (%j)", async (sides, note) => {
    const { main } = open("/tok/diff/src/A.hs", {
      "/tok/api/diff/src/A.hs": [
        200,
        diffBody({
          ...sides,
          diff: { kind: "lines", runs: [], crlfLines: 0, bom: null },
        }),
      ],
      "/tok/api/file/base/src/A.hs": [200, file("")],
      "/tok/api/file/head/src/A.hs": [200, file("")],
    });
    await vi.waitFor(() => expect(main.textContent).toContain(note));
    expect(main.querySelector(".code-toolbar")).toBeNull();
  });

  it("head text older than the diff: fetched again, then shown", async () => {
    let heads = 0;
    const routes: Record<string, [number, unknown]> = {
      "/tok/api/diff/src/A.hs": [200, diffBody({ generation: 2 })],
      "/tok/api/file/base/src/A.hs": [200, file(baseText)],
    };
    Object.defineProperty(routes, "/tok/api/file/head/src/A.hs", {
      enumerable: true,
      get: () => [200, file(headText, ++heads === 1 ? 1 : 2)],
    });
    stubFetch(routes);
    const root = mountAppAt(
      "/tok/diff/src/A.hs",
      undefined,
      undefined,
      null,
      diffSession,
    );
    const main = root.querySelector("main")!;
    const g = await ready(main);
    expect(heads).toBe(2);
    expect(g.getAttribute("aria-rowcount")).toBe("10");
    expect(main.textContent).not.toContain(texts.mismatch);
  });

  it("too slow: fetched once, again only on Try again", async () => {
    const { main, fetch } = open("/tok/diff/src/A.hs", {
      "/tok/api/diff/src/A.hs": [200, diffBody({ diff: { kind: "too-slow" } })],
    });
    await vi.waitFor(() =>
      expect(main.querySelector(".file-note")?.textContent).toBe(
        "This diff took over 2 s, so it isn't shown.",
      ),
    );
    const diffs = () =>
      urls(fetch).filter((u) => u === "/tok/api/diff/src/A.hs").length;
    await new Promise((r) => setTimeout(r, 50));
    expect(diffs()).toBe(1);
    const links = [...main.querySelectorAll(".diff-retry a")].map((a) =>
      a.getAttribute("href"),
    );
    expect(links).toEqual(["/tok/src/base/src/A.hs", "/tok/src/head/src/A.hs"]);
    const again = [...main.querySelectorAll("button")].find(
      (b) => b.textContent === texts.tryAgain,
    );
    again?.click();
    await vi.waitFor(() => expect(diffs()).toBe(2));
    // No text fetch for a diff with no lines.
    expect(urls(fetch).some((u) => u.startsWith("/tok/api/file/"))).toBe(false);
  });

  it("too slow, then rows with ws: focus stays on the View button", async () => {
    const { main } = open("/tok/diff/src/A.hs", {
      "/tok/api/diff/src/A.hs": [200, diffBody({ diff: { kind: "too-slow" } })],
      "/tok/api/diff/src/A.hs?ws=ignore": [
        200,
        diffBody({ ignoreWhitespace: true }),
      ],
    });
    const button = () => viewButton(main);
    await vi.waitFor(() => expect(button()).toBeDefined());
    const before = button();
    // No rows: no Find button.
    const find = () =>
      main.querySelector<HTMLButtonElement>(".code-find-button");
    expect(find()?.hidden).toBe(true);
    // No rows: only Ignore whitespace works.
    expect(menuItem(main, texts.wholeFile)?.getAttribute("aria-disabled")).toBe(
      "true",
    );
    expect(menuItem(main, "Unified")?.getAttribute("aria-disabled")).toBe(
      "true",
    );
    before?.focus();
    pickView(main, texts.ws);
    await ready(main);
    expect(button()).toBe(before);
    expect(document.activeElement).toBe(before);
    expect(find()?.hidden).toBe(false);
    // And back: the same button again.
    window.history.back();
    await vi.waitFor(() => expect(grid(main)).toBeNull());
    expect(button()).toBe(before);
    expect(document.activeElement).toBe(before);
    expect(find()?.hidden).toBe(true);
  });

  it("the ws toggle: a new entry, the hash kept", async () => {
    const { main, fetch } = open("/tok/diff/src/A.hs#head-L12", {
      "/tok/api/diff/src/A.hs?ws=ignore": [
        200,
        diffBody({ ignoreWhitespace: true }),
      ],
    });
    await ready(main);
    const button = () => viewButton(main);
    expect(checked(main, texts.ws)).toBe("false");
    const n = window.history.length;
    button()?.focus();
    pickView(main, texts.ws);
    await vi.waitFor(() =>
      expect(urls(fetch)).toContain("/tok/api/diff/src/A.hs?ws=ignore"),
    );
    const l = window.location;
    expect(l.pathname + l.search + l.hash).toBe(
      "/tok/diff/src/A.hs?ws=ignore#head-L12",
    );
    expect(window.history.length).toBe(n + 1);
    await ready(main);
    expect(checked(main, texts.ws)).toBe("true");
    // The same button: focus went back to it.
    expect(document.activeElement).toBe(button());
    await vi.waitFor(() =>
      expect(main.querySelector(".code-line-target")).not.toBeNull(),
    );
  });

  // Blocks at rows 0, 4 and 15; hunks at 0 and 15.
  const steps = {
    "/tok/api/diff/src/A.hs": [
      200,
      diffBody({
        diff: {
          kind: "lines",
          runs: [
            ["delete", 1],
            ["insert", 1],
            ["equal", 2],
            ["delete", 1],
            ["insert", 1],
            ["equal", 9],
            ["delete", 1],
            ["insert", 1],
            ["equal", 3],
          ],
          crlfLines: 0,
          bom: null,
        },
      }),
    ],
    "/tok/api/file/base/src/A.hs": [
      200,
      file(Array.from({ length: 17 }, (_, i) => `b${i + 1}\n`).join("")),
    ],
    "/tok/api/file/head/src/A.hs": [
      200,
      file(Array.from({ length: 17 }, (_, i) => `h${i + 1}\n`).join("")),
    ],
  } satisfies Record<string, [number, unknown]>;

  const press = (key: string, code = `Key${key.toUpperCase()}`) =>
    (document.activeElement ?? document.body).dispatchEvent(
      new KeyboardEvent("keydown", {
        key,
        code,
        bubbles: true,
        cancelable: true,
      }),
    );
  const focusedKey = () =>
    document.activeElement?.closest(".code-row")?.getAttribute("data-key");
  const status = () => document.querySelector(".keys-status")?.textContent;

  it("j / k: hunks; n / p: change blocks; no more at the ends", async () => {
    const { main } = open("/tok/diff/src/A.hs", steps);
    await ready(main);
    // From outside the grid: the cursor's own row counts.
    press("j");
    expect(focusedKey()).toBe("0");
    press("j");
    expect(focusedKey()).toBe("15");
    press("j");
    expect(focusedKey()).toBe("15");
    expect(status()).toBe(stepTexts.noMore);
    press("k");
    expect(focusedKey()).toBe("0");
    press("n");
    expect(focusedKey()).toBe("4");
    press("n");
    expect(focusedKey()).toBe("15");
    press("p");
    expect(focusedKey()).toBe("4");
    press("p");
    press("p");
    expect(focusedKey()).toBe("0");
    expect(status()?.trim()).toBe(stepTexts.noMore);
  });

  it("2 and 1: source and docs at the cursor's side and line; Back first", async () => {
    const { main } = open("/tok/diff/src/A.hs");
    const g = await ready(main);
    // The removed row: base's line 11.
    g.querySelector<HTMLElement>(
      '.code-row[data-key="10"] .code-cell',
    )?.click();
    const cell = g.querySelector<HTMLElement>(
      '.code-row[data-key="10"] .code-cell',
    );
    cell?.dispatchEvent(new MouseEvent("mouseup", { bubbles: true }));
    await vi.waitFor(() => expect(focusedKey()).toBe("10"));
    const push = vi.spyOn(window.history, "pushState");
    press("2", "Digit2");
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/src/base/src/A.hs#L11",
      ),
    );
    // The origin entry first, then the router's.
    expect(push.mock.calls[0]?.[0]).toEqual({ origin: { col: 0 } });
    expect(push.mock.calls[0]?.[2]).toBe("/tok/diff/src/A.hs#base-L11");
    unmountApp();
    const again = open("/tok/diff/src/A.hs#base-L11");
    await ready(again.main);
    await vi.waitFor(() =>
      expect(
        again.main.querySelector(".code-line-target")?.getAttribute("data-key"),
      ).toBe("10"),
    );
    // Wait for base's highlight: docs need its module.
    await vi.waitFor(() =>
      expect(
        again.main.querySelector(".diff-delete a.code-link"),
      ).not.toBeNull(),
    );
    press("1", "Digit1");
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/docs/base/A"),
    );
  });

  describe("3, the Changes entry at the cursor", () => {
    const ref = (id: string, lines: [number, number]) => ({
      modules: ["A"],
      path: "src/A.hs",
      id,
      kind: "value",
      lines,
      code: null,
      marks: [],
    });
    const plain = { docsAlso: false, moved: false, renamed: false, link: null };
    const answer = cbor({
      generation: 1,
      kind: "ready",
      notices: [],
      others: [],
      entries: [
        {
          ...plain,
          change: "removed",
          base: ref("val:gone", [11, 11]),
          head: null,
        },
        {
          ...plain,
          change: "added",
          base: null,
          head: ref("val:new", [11, 12]),
        },
      ],
    });
    const where = () => window.location.pathname + window.location.hash;
    const click = (g: HTMLElement, key: string) => {
      const cell = g.querySelector<HTMLElement>(
        `.code-row[data-key="${key}"] .code-cell`,
      );
      cell?.click();
      cell?.dispatchEvent(new MouseEvent("mouseup", { bubbles: true }));
    };

    it("a removed row: base's entry; an added row: head's", async () => {
      const { main } = open("/tok/diff/src/A.hs", {
        "/tok/api/changes": [200, answer],
      });
      const g = await ready(main);
      click(g, "10");
      await vi.waitFor(() => expect(focusedKey()).toBe("10"));
      press("3", "Digit3");
      await vi.waitFor(() => expect(where()).toBe("/tok/changes#A@val%3Agone"));
      window.history.back();
      await vi.waitFor(() =>
        expect(window.location.pathname).toBe("/tok/diff/src/A.hs"),
      );
      const again = await ready(main);
      click(again, "11");
      await vi.waitFor(() => expect(focusedKey()).toBe("11"));
      press("3", "Digit3");
      await vi.waitFor(() => expect(where()).toBe("/tok/changes#A@val%3Anew"));
    });

    it("an unchanged row: the top, with words", async () => {
      const { main } = open("/tok/diff/src/A.hs", {
        "/tok/api/changes": [200, answer],
      });
      const g = await ready(main);
      click(g, "8");
      await vi.waitFor(() => expect(focusedKey()).toBe("8"));
      press("3", "Digit3");
      await vi.waitFor(() => expect(where()).toBe("/tok/changes"));
      await vi.waitFor(() =>
        expect(
          document.querySelector(".keys-status")?.textContent?.trim(),
        ).toBe("No changed declaration here."),
      );
    });
  });

  it("Back to an origin: focus on the saved column, once links come", async () => {
    stubFetch({
      "/tok/api/diff/src/A.hs": [200, diffBody()],
      "/tok/api/file/base/src/A.hs": [200, file(baseText)],
      "/tok/api/file/head/src/A.hs": [200, file(headText)],
      "/tok/api/source/base/src/A.hs": [200, baseSource],
    });
    const root = mountAppAt(
      "/tok/diff/src/A.hs#base-L11",
      undefined,
      undefined,
      { origin: { col: 1 } },
      diffSession,
    );
    await vi.waitFor(() =>
      expect(document.activeElement?.textContent).toBe("old"),
    );
    expect(
      root.querySelector(".code-line-target")?.getAttribute("data-key"),
    ).toBe("10");
  });

  it("Back to an equal row by base's hash: lands again once head's links come", async () => {
    // Head's line 9 ("e9"): "9" links to line 1. Head's source comes
    // after base's.
    const headSource = cbor({
      generation: 1,
      path: "src/A.hs",
      ref: "A",
      tier: { kind: "syntactic", reason: "no-hie" },
      partial: false,
      filtered: false,
      highlight: "lexed",
      runs: [9, 2, 0, 3, 2, 1],
      regions: [],
      targets: [["local", 1, 1]],
      outline: [],
    });
    const fetch = stubFetch({
      "/tok/api/diff/src/A.hs": [200, diffBody()],
      "/tok/api/file/base/src/A.hs": [200, file(baseText)],
      "/tok/api/file/head/src/A.hs": [200, file(headText)],
      "/tok/api/source/base/src/A.hs": [200, baseSource],
      "/tok/api/source/head/src/A.hs": [200, headSource],
    });
    let release!: () => void;
    const gate = new Promise<void>((r) => (release = r));
    vi.stubGlobal("fetch", (u: string) =>
      u === "/tok/api/source/head/src/A.hs"
        ? gate.then(() => fetch(u))
        : fetch(u),
    );
    const root = mountAppAt(
      "/tok/diff/src/A.hs#base-L9",
      undefined,
      undefined,
      { origin: { col: 1 } },
      diffSession,
    );
    await vi.waitFor(() =>
      expect(root.querySelectorAll(".diff-delete a.code-link")).toHaveLength(2),
    );
    expect(
      document.activeElement?.closest(".code-row")?.getAttribute("data-key"),
    ).toBe("8");
    release();
    await vi.waitFor(() =>
      expect(document.activeElement?.textContent).toBe("9"),
    );
  });

  const button = (main: HTMLElement, text: string) =>
    [...main.querySelectorAll("button")].find((b) => b.textContent === text);

  it("1 on a removed line before base is lexed: no docs, not head's", async () => {
    const { main } = open("/tok/diff/src/A.hs", {
      "/tok/api/source/base/src/A.hs": [404, { error: "not found" }],
      "/tok/api/source/head/src/A.hs": [200, baseSource],
    });
    const g = await ready(main);
    await vi.waitFor(() =>
      expect(main.querySelector(".diff-insert a.code-link")).not.toBeNull(),
    );
    g.querySelector<HTMLElement>(
      '.code-row[data-key="10"] .code-cell',
    )?.focus();
    await vi.waitFor(() => expect(focusedKey()).toBe("10"));
    press("1", "Digit1");
    await vi.waitFor(() => expect(status()).toBe(texts.noDocs));
    expect(window.location.pathname).toBe("/tok/diff/src/A.hs");
  });

  it("change buttons: the cursor moves, focus stays, the row is said", async () => {
    const { main } = open("/tok/diff/src/A.hs", steps);
    await ready(main);
    const next = button(main, stepTexts.nextChange)!;
    const prev = button(main, stepTexts.prevChange)!;
    next.focus();
    next.click();
    expect(document.activeElement).toBe(next);
    expect(status()).toBe("removed line 1");
    next.click();
    expect(status()).toBe("removed line 4");
    next.click();
    next.click();
    expect(status()).toBe(stepTexts.noMore);
    prev.click();
    expect(status()).toBe("removed line 4");
    // The cursor is there: Tab into the grid lands on it.
    const stop = main.querySelector<HTMLElement>(
      '[role="grid"] [tabindex="0"]',
    );
    expect(stop?.closest(".code-row")?.getAttribute("data-key")).toBe("4");
  });

  it("j, then focus leaves the grid, j again: the next hunk", async () => {
    const { main } = open("/tok/diff/src/A.hs", steps);
    await ready(main);
    press("j");
    expect(focusedKey()).toBe("0");
    viewButton(main)!.focus();
    pickView(main, texts.wholeFile);
    press("j");
    expect(focusedKey()).toBe("15");
  });

  it("too slow with -w on: the View menu stays, to turn ws off", async () => {
    const { main } = open("/tok/diff/src/A.hs?ws=ignore", {
      "/tok/api/diff/src/A.hs?ws=ignore": [
        200,
        diffBody({ ignoreWhitespace: true, diff: { kind: "too-slow" } }),
      ],
    });
    await vi.waitFor(() => expect(checked(main, texts.ws)).toBe("true"));
    expect(menuItem(main, texts.wholeFile)?.getAttribute("aria-disabled")).toBe(
      "true",
    );
    expect(button(main, stepTexts.nextChange)).toBeUndefined();
  });

  it("Try again: still too slow is said; then the grid takes focus", async () => {
    let calls = 0;
    const routes: Record<string, [number, unknown]> = {
      "/tok/api/file/base/src/A.hs": [200, file(baseText)],
      "/tok/api/file/head/src/A.hs": [200, file(headText)],
    };
    Object.defineProperty(routes, "/tok/api/diff/src/A.hs", {
      enumerable: true,
      get: () => [
        200,
        ++calls <= 2 ? diffBody({ diff: { kind: "too-slow" } }) : diffBody(),
      ],
    });
    stubFetch(routes);
    const root = mountAppAt(
      "/tok/diff/src/A.hs",
      undefined,
      undefined,
      null,
      diffSession,
    );
    const main = root.querySelector("main")!;
    await vi.waitFor(() =>
      expect(button(main, texts.tryAgain)).not.toBeUndefined(),
    );
    button(main, texts.tryAgain)?.focus();
    button(main, texts.tryAgain)?.click();
    await vi.waitFor(() => expect(status()).toBe(texts.stillSlow));
    button(main, texts.tryAgain)?.click();
    const g = await ready(main);
    await vi.waitFor(() =>
      expect(g.contains(document.activeElement)).toBe(true),
    );
  });

  it("Back to a gap: the gap gets focus, still closed", async () => {
    stubFetch({
      "/tok/api/diff/src/A.hs": [200, diffBody()],
      "/tok/api/file/base/src/A.hs": [200, file(baseText)],
      "/tok/api/file/head/src/A.hs": [200, file(headText)],
    });
    const root = mountAppAt(
      "/tok/diff/src/A.hs#head-L1",
      undefined,
      undefined,
      { origin: { col: 0, gap: true } },
      diffSession,
    );
    const g = await ready(root.querySelector("main")!);
    await vi.waitFor(() =>
      expect(document.activeElement?.classList.contains("diff-gap-cell")).toBe(
        true,
      ),
    );
    expect(g.getAttribute("aria-rowcount")).toBe("10");
  });

  it("Try again, then no grid: a later grid takes no focus", async () => {
    vi.spyOn(console, "warn").mockImplementation(() => {});
    let calls = 0;
    // After Try again: runs that don't fit the texts (no grid).
    const bad = diffBody({
      diff: {
        kind: "lines",
        runs: [
          ["equal", 11],
          ["delete", 1],
          ["insert", 1],
          ["equal", 10],
        ],
        crlfLines: 0,
        bom: null,
      },
    });
    const routes: Record<string, [number, unknown]> = {
      "/tok/api/file/base/src/A.hs": [200, file(baseText)],
      "/tok/api/file/head/src/A.hs": [200, file(headText)],
      "/tok/api/diff/src/A.hs?ws=ignore": [
        200,
        diffBody({ ignoreWhitespace: true }),
      ],
    };
    Object.defineProperty(routes, "/tok/api/diff/src/A.hs", {
      enumerable: true,
      get: () => [
        200,
        ++calls === 1 ? diffBody({ diff: { kind: "too-slow" } }) : bad,
      ],
    });
    stubFetch(routes);
    const root = mountAppAt(
      "/tok/diff/src/A.hs",
      undefined,
      undefined,
      null,
      diffSession,
    );
    const main = root.querySelector("main")!;
    await vi.waitFor(() =>
      expect(button(main, texts.tryAgain)).not.toBeUndefined(),
    );
    button(main, texts.tryAgain)?.click();
    await vi.waitFor(() => expect(main.textContent).toContain(texts.mismatch));
    const copy = main.querySelector<HTMLButtonElement>(".copy-host button")!;
    copy.focus();
    window.history.pushState(null, "", "/tok/diff/src/A.hs?ws=ignore");
    window.dispatchEvent(new PopStateEvent("popstate"));
    await ready(main);
    await new Promise((r) => setTimeout(r, 50));
    expect(document.activeElement).toBe(copy);
  });

  describe("side by side (D-344)", () => {
    // The side of the focused cell, and its row's key.
    const at = () => {
      const c = document.activeElement?.closest<HTMLElement>(".code-cell");
      return {
        side: c?.dataset.side,
        key: c?.closest(".code-row")?.getAttribute("data-key"),
      };
    };
    const key = (k: string) =>
      document.activeElement?.dispatchEvent(
        new KeyboardEvent("keydown", { key: k, bubbles: true }),
      );
    const cellOf = (main: HTMLElement, k: number, side: string) =>
      main.querySelector<HTMLElement>(
        `.code-row[data-key="${k}"] .code-cell[data-side="${side}"]`,
      )!;

    it("four cells a row; removed and added lines paired", async () => {
      const { main } = open("/tok/diff/src/A.hs?layout=split");
      const g = await ready(main);
      // Gap, 3 equal, the pair, 3 equal, gap.
      expect(g.getAttribute("aria-rowcount")).toBe("9");
      expect(g.getAttribute("aria-colcount")).toBe("4");
      const pair = main.querySelector('.code-row[data-key="10"]')!;
      expect(
        [...pair.querySelectorAll(".code-num")].map((n) =>
          n.getAttribute("aria-label"),
        ),
      ).toEqual(["removed line 11", "added line 11"]);
      expect(
        [...pair.querySelectorAll(".code-cell")].map((c) => c.textContent),
      ).toEqual(["xold foo", "new bar"]);
      // The code cell points to its number.
      const base = cellOf(main, 10, "base");
      expect(base.getAttribute("aria-describedby")).toBe("diff-b-10");
      expect(main.querySelector("#diff-b-10")?.getAttribute("aria-label")).toBe(
        "removed line 11",
      );
      expect(
        main
          .querySelector('.code-row[data-key="9"] .code-num')
          ?.getAttribute("aria-label"),
      ).toBe("base line 10, unchanged");
      expect(
        main.querySelector(".diff-gap-cell")?.getAttribute("aria-colspan"),
      ).toBe("4");
      // Same-file links keep the layout.
      await vi.waitFor(() =>
        expect(base.querySelectorAll("a.code-link")).toHaveLength(2),
      );
      expect(
        [...base.querySelectorAll("a.code-link")].map((a) =>
          a.getAttribute("href"),
        ),
      ).toEqual([
        "/tok/diff/src/A.hs?layout=split#base-L1",
        "/tok/src/base/src/B.hs#L3",
      ]);
    });

    it("← and → cross sides at the ends; ↓ keeps the side", async () => {
      const { main } = open("/tok/diff/src/A.hs?layout=split");
      await ready(main);
      const base = cellOf(main, 10, "base");
      await vi.waitFor(() =>
        expect(base.querySelectorAll("a.code-link")).toHaveLength(2),
      );
      base.focus();
      key("ArrowRight");
      expect(document.activeElement?.textContent).toBe("old");
      key("ArrowRight");
      expect(document.activeElement?.textContent).toBe("foo");
      key("ArrowRight");
      expect(at()).toEqual({ side: "head", key: "10" });
      key("ArrowLeft");
      expect(at()).toEqual({ side: "base", key: "10" });
      expect(document.activeElement).toBe(base);
      key("ArrowDown");
      expect(at()).toEqual({ side: "base", key: "11" });
    });

    // .diff-text's width, and a way to change it (the observers run,
    // the measure comes in a frame).
    const fakeWidth = (initial: number) => {
      let width = initial;
      vi.spyOn(
        HTMLElement.prototype,
        "getBoundingClientRect",
      ).mockImplementation(function (this: HTMLElement) {
        if (this.classList.contains("diff-rem-probe"))
          return new DOMRect(0, 0, 16, 0);
        if (this.classList.contains("diff-text"))
          return new DOMRect(0, 0, width, 600);
        return Element.prototype.getBoundingClientRect.call(this);
      });
      const observers: ResizeObserverCallback[] = [];
      vi.stubGlobal(
        "ResizeObserver",
        class {
          constructor(cb: ResizeObserverCallback) {
            observers.push(cb);
          }
          observe(): void {}
          unobserve(): void {}
          disconnect(): void {}
        },
      );
      return (w: number) => {
        width = w;
        for (const cb of observers) cb([], {} as ResizeObserver);
      };
    };
    const frame = () => new Promise((r) => requestAnimationFrame(r));

    it("too narrow: unified and a note; wide again: split, focus kept", async () => {
      const resize = fakeWidth(1000);
      const { main } = open("/tok/diff/src/A.hs?layout=split");
      await ready(main);
      expect(main.querySelector(".diff-half")).not.toBeNull();
      cellOf(main, 10, "base").focus();
      resize(900);
      await vi.waitFor(() =>
        expect(main.textContent).toContain(texts.tooNarrow),
      );
      expect(main.querySelector(".diff-text .file-note")?.textContent).toBe(
        "Side by side needs a wider window: showing unified. Hiding the sidebar may help.",
      );
      expect(main.querySelector(".diff-half")).toBeNull();
      // The menu: the shown layout checked, side by side off (D-366).
      expect(checked(main, "Unified")).toBe("true");
      expect(checked(main, "Side by side")).toBe("false");
      const sbs = menuItem(main, "Side by side")!;
      expect(sbs.getAttribute("aria-disabled")).toBe("true");
      expect(sbs.textContent).toContain(texts.needsWider);
      // Unified row 10 is the removed line.
      await vi.waitFor(() => expect(at()).toEqual({ side: "base", key: "10" }));
      // Not back before 62rem.
      resize(980);
      await frame();
      await frame();
      expect(main.querySelector(".diff-half")).toBeNull();
      resize(1000);
      await vi.waitFor(() =>
        expect(main.querySelector(".diff-half")).not.toBeNull(),
      );
      expect(main.textContent).not.toContain(texts.tooNarrow);
      await vi.waitFor(() => expect(at()).toEqual({ side: "base", key: "10" }));
    });

    it("a switch takes no focus the grid didn't have", async () => {
      const resize = fakeWidth(1000);
      const { main } = open("/tok/diff/src/A.hs?layout=split");
      await ready(main);
      const whole = viewButton(main)!;
      whole.focus();
      resize(900);
      await vi.waitFor(() =>
        expect(main.querySelector(".diff-half")).toBeNull(),
      );
      await frame();
      expect(document.activeElement).toBe(whole);
    });

    it("a switch keeps the cursor row's place on screen", async () => {
      const lines = (p: string) =>
        file(Array.from({ length: 200 }, (_, i) => `${p}${i + 1}\n`).join(""));
      const resize = fakeWidth(900);
      const { main } = open("/tok/diff/src/A.hs?layout=split", {
        "/tok/api/diff/src/A.hs": [
          200,
          diffBody({
            diff: {
              kind: "lines",
              runs: [
                ["delete", 200],
                ["insert", 200],
              ],
              crlfLines: 0,
              bom: null,
            },
          }),
        ],
        "/tok/api/file/base/src/A.hs": [200, lines("b")],
        "/tok/api/file/head/src/A.hs": [200, lines("h")],
      });
      const g = await ready(main);
      // Unified: row 250 (head's line 51) 100 px under the top.
      expect(main.querySelector(".diff-half")).toBeNull();
      g.scrollTop = 250 * 21 - 100;
      g.dispatchEvent(new Event("scroll"));
      await vi.waitFor(() =>
        expect(main.querySelector('.code-row[data-key="250"]')).not.toBeNull(),
      );
      main
        .querySelector<HTMLElement>('.code-row[data-key="250"] .code-cell')!
        .focus();
      resize(1000);
      await vi.waitFor(() =>
        expect(main.querySelector(".diff-half")).not.toBeNull(),
      );
      // Split row 50 holds it: 100 px under the top again.
      expect(grid(main)!.scrollTop).toBe(50 * 21 - 100);
      await vi.waitFor(() => expect(at()).toEqual({ side: "head", key: "50" }));
    });

    it("Back: the hashed row's other half is a new entry", async () => {
      const { main } = open("/tok/diff/src/A.hs?layout=split#base-L9");
      await ready(main);
      await vi.waitFor(() =>
        expect(
          main.querySelector('.code-row[data-key="8"] .code-line-target'),
        ).not.toBeNull(),
      );
      cellOf(main, 8, "head").focus();
      const push = vi.spyOn(window.history, "pushState");
      press("2", "Digit2");
      await vi.waitFor(() =>
        expect(window.location.pathname + window.location.hash).toBe(
          "/tok/src/head/src/A.hs#L9",
        ),
      );
      expect(push.mock.calls[0]?.[2]).toBe(
        "/tok/diff/src/A.hs?layout=split#head-L9",
      );
    });

    it("n / p never stay on the cursor's split row", async () => {
      // Split rows: 0 (blocks' first pair), 1-2, 3 (second pair), ...
      const { main } = open("/tok/diff/src/A.hs?layout=split", steps);
      await ready(main);
      cellOf(main, 3, "head").focus();
      press("p");
      expect(at()).toEqual({ side: "base", key: "0" });
      cellOf(main, 3, "base").focus();
      press("n");
      expect(at()).toEqual({ side: "base", key: "13" });
      press("p");
      expect(at()).toEqual({ side: "base", key: "3" });
    });

    it("an added-first block: p from base leaves the row; lands on head", async () => {
      const { main } = open("/tok/diff/src/A.hs?layout=split", {
        "/tok/api/diff/src/A.hs": [
          200,
          diffBody({
            diff: {
              kind: "lines",
              runs: [
                ["insert", 1],
                ["delete", 1],
                ["equal", 2],
                ["insert", 1],
                ["delete", 1],
                ["equal", 3],
              ],
              crlfLines: 0,
              bom: null,
            },
          }),
        ],
        "/tok/api/file/base/src/A.hs": [
          200,
          file("b1\nb2\nb3\nb4\nb5\nb6\nb7\n"),
        ],
        "/tok/api/file/head/src/A.hs": [
          200,
          file("h1\nh2\nh3\nh4\nh5\nh6\nh7\n"),
        ],
      });
      await ready(main);
      cellOf(main, 3, "base").focus();
      press("p");
      expect(at()).toEqual({ side: "head", key: "0" });
      press("n");
      expect(at()).toEqual({ side: "head", key: "3" });
    });

    describe("layout pref (D-345)", () => {
      const splitPrefs: Prefs = { ...defaultPrefs, diffLayout: "split" };
      // The View menu's Layout group (D-366).
      const group = (main: HTMLElement) =>
        main.querySelector<HTMLElement>(
          '[role="menu"] [role="group"][aria-label="Layout"]',
        )!;
      const checkedLayouts = (main: HTMLElement) =>
        [...group(main).querySelectorAll('[role="menuitemradio"]')].map((b) => [
          b.firstChild?.textContent,
          b.getAttribute("aria-checked"),
        ]);
      const posts = (fetch: ReturnType<typeof stubFetch>) =>
        (fetch.mock.calls as unknown as [string, RequestInit?][])
          .filter((c) => c[1]?.method === "POST")
          .map((c) => JSON.parse(c[1]?.body as string) as unknown);
      const said = () =>
        (document.querySelector(".keys-status")?.textContent ?? "").replace(
          /\u00a0/g,
          "",
        );

      it("the group: Unified pressed with the default pref", async () => {
        const { main } = open("/tok/diff/src/A.hs");
        await ready(main);
        expect(checkedLayouts(main)).toEqual([
          ["Unified", "true"],
          ["Side by side", "false"],
        ]);
        expect(main.querySelector(".diff-half")).toBeNull();
      });

      it("the pref split: side by side, no URL needed", async () => {
        const { main } = open("/tok/diff/src/A.hs", {}, false, splitPrefs);
        await ready(main);
        expect(main.querySelector(".diff-half")).not.toBeNull();
        expect(checkedLayouts(main)).toEqual([
          ["Unified", "false"],
          ["Side by side", "true"],
        ]);
      });

      it("a click saves the pref and switches", async () => {
        const { main, fetch } = open("/tok/diff/src/A.hs");
        await ready(main);
        pickView(main, "Side by side");
        await vi.waitFor(() =>
          expect(main.querySelector(".diff-half")).not.toBeNull(),
        );
        expect(posts(fetch)).toEqual([{ diffLayout: "split" }]);
        expect(location.search).toBe("");
        pickView(main, "Unified");
        await vi.waitFor(() =>
          expect(main.querySelector(".diff-half")).toBeNull(),
        );
        expect(posts(fetch)).toEqual([
          { diffLayout: "split" },
          { diffLayout: "unified" },
        ]);
      });

      it("a click on a ?layout= page drops it: replace, other params kept", async () => {
        const { main, fetch } = open(
          "/tok/diff/src/A.hs?ws=ignore&layout=split",
          {
            "/tok/api/diff/src/A.hs?ws=ignore": [
              200,
              diffBody({ ignoreWhitespace: true }),
            ],
          },
          false,
          splitPrefs,
        );
        await ready(main);
        const before = history.length;
        pickView(main, "Unified");
        await vi.waitFor(() => expect(location.search).toBe("?ws=ignore"));
        expect(history.length).toBe(before);
        expect(posts(fetch)).toEqual([{ diffLayout: "unified" }]);
        await vi.waitFor(() =>
          expect(main.querySelector(".diff-half")).toBeNull(),
        );
      });

      it("?layout=unified over the pref split: unified, nothing saved", async () => {
        const { main, fetch } = open(
          "/tok/diff/src/A.hs?layout=unified",
          {},
          false,
          splitPrefs,
        );
        await ready(main);
        expect(main.querySelector(".diff-half")).toBeNull();
        expect(checkedLayouts(main)).toEqual([
          ["Unified", "true"],
          ["Side by side", "false"],
        ]);
        expect(posts(fetch)).toEqual([]);
      });

      it("u flips, saves and says it", async () => {
        const { main, fetch } = open("/tok/diff/src/A.hs");
        await ready(main);
        cellOf(main, 9, "head").focus();
        press("u");
        await vi.waitFor(() =>
          expect(main.querySelector(".diff-half")).not.toBeNull(),
        );
        expect(said()).toBe("Side by side.");
        expect(posts(fetch)).toEqual([{ diffLayout: "split" }]);
        press("u");
        await vi.waitFor(() =>
          expect(main.querySelector(".diff-half")).toBeNull(),
        );
        expect(said()).toBe("Unified.");
        expect(posts(fetch)).toEqual([
          { diffLayout: "split" },
          { diffLayout: "unified" },
        ]);
      });

      it("a click on a ?layout= page keeps the hash and doesn't scroll", async () => {
        const { main } = open(
          "/tok/diff/src/A.hs?layout=split#head-L9",
          {},
          false,
          splitPrefs,
        );
        await ready(main);
        await new Promise((r) => setTimeout(r, 100));
        const scrolled = vi.spyOn(window, "scrollTo");
        pickView(main, "Unified");
        await vi.waitFor(() => expect(location.search).toBe(""));
        expect(location.hash).toBe("#head-L9");
        expect(scrolled).not.toHaveBeenCalled();
      });

      it("u: no new history entry; held down (repeat) it does nothing", async () => {
        const { main, fetch } = open("/tok/diff/src/A.hs?layout=split");
        await ready(main);
        cellOf(main, 9, "head").focus();
        const held = (document.activeElement ?? document.body).dispatchEvent(
          new KeyboardEvent("keydown", {
            key: "u",
            code: "KeyU",
            repeat: true,
            bubbles: true,
            cancelable: true,
          }),
        );
        expect(held).toBe(true);
        await new Promise((r) => setTimeout(r, 100));
        expect(location.search).toBe("?layout=split");
        expect(posts(fetch)).toEqual([]);
        const before = history.length;
        press("u");
        await vi.waitFor(() => expect(location.search).toBe(""));
        expect(history.length).toBe(before);
        await vi.waitFor(() => expect(said()).toBe("Unified."));
      });

      it("u on a ?layout= page: flips the URL's layout, drops the param", async () => {
        // The pref is unified already: nothing to save.
        const { main, fetch } = open("/tok/diff/src/A.hs?layout=split");
        await ready(main);
        cellOf(main, 9, "head").focus();
        press("u");
        await vi.waitFor(() => expect(location.search).toBe(""));
        expect(posts(fetch)).toEqual([]);
        await vi.waitFor(() => expect(said()).toBe("Unified."));
      });

      it("u when too narrow: says why, changes nothing (D-366)", async () => {
        fakeWidth(900);
        const { main, fetch } = open("/tok/diff/src/A.hs");
        await ready(main);
        cellOf(main, 9, "head").focus();
        press("u");
        await vi.waitFor(() =>
          expect(said()).toBe("Side by side needs a wider window."),
        );
        expect(posts(fetch)).toEqual([]);
        expect(checkedLayouts(main)).toEqual([
          ["Unified", "true"],
          ["Side by side", "false"],
        ]);
        // The menu item says the same.
        pickView(main, "Side by side");
        await vi.waitFor(() => expect(said()).toBe(texts.needsWider));
        expect(posts(fetch)).toEqual([]);
        expect(main.querySelector(".diff-half")).toBeNull();
        // No note: side by side isn't wanted.
        expect(main.querySelector(".diff-text .file-note")).toBeNull();
      });

      it("the pref split, too narrow: unified checked, the pref kept", async () => {
        const resize = fakeWidth(900);
        const { main, fetch } = open(
          "/tok/diff/src/A.hs",
          {},
          false,
          splitPrefs,
        );
        await ready(main);
        await vi.waitFor(() =>
          expect(main.querySelector(".diff-text .file-note")).not.toBeNull(),
        );
        expect(checkedLayouts(main)).toEqual([
          ["Unified", "true"],
          ["Side by side", "false"],
        ]);
        expect(posts(fetch)).toEqual([]);
        // The checked item does nothing: the saved split stays.
        pickView(main, "Unified");
        await new Promise((r) => setTimeout(r, 50));
        expect(posts(fetch)).toEqual([]);
        expect(main.querySelector(".diff-text .file-note")).not.toBeNull();
        resize(1000);
        await vi.waitFor(() =>
          expect(main.querySelector(".diff-half")).not.toBeNull(),
        );
      });
    });
  });
});

describe("b, the other side (D-349)", () => {
  const press = (key: string, code = `Key${key.toUpperCase()}`) =>
    (document.activeElement ?? document.body).dispatchEvent(
      new KeyboardEvent("keydown", {
        key,
        code,
        bubbles: true,
        cancelable: true,
      }),
    );
  const status = () => document.querySelector(".keys-status")?.textContent;
  const at = () => {
    const c = document.activeElement?.closest<HTMLElement>(".code-cell");
    return {
      side: c?.dataset.side,
      key: c?.closest(".code-row")?.getAttribute("data-key"),
    };
  };
  const here = () => location.pathname + location.search + location.hash;
  const otherButton = (main: HTMLElement) =>
    [...main.querySelectorAll("button")].find((b) =>
      b.textContent?.startsWith("Other side"),
    );

  it("unified: a removed row to the added one; the hash follows, replaced", async () => {
    const { main } = open("/tok/diff/src/A.hs#base-L11");
    await ready(main);
    const n = history.length;
    press("b");
    await vi.waitFor(() => expect(here()).toBe("/tok/diff/src/A.hs#head-L11"));
    expect(history.length).toBe(n);
    expect(
      document.activeElement
        ?.closest(".code-row")
        ?.querySelector('[role="rowheader"]')
        ?.getAttribute("aria-label"),
    ).toBe("added line 11");
  });

  it("unified: an equal row is said, nothing moves", async () => {
    const { main } = open("/tok/diff/src/A.hs#head-L9");
    await ready(main);
    press("b");
    expect(status()).toBe("Same line on both sides: base 9, head 9.");
    expect(here()).toBe("/tok/diff/src/A.hs#head-L9");
  });

  it("no hash on the cursor: the URL stays", async () => {
    const { main } = open("/tok/diff/src/A.hs#head-L9");
    const g = await ready(main);
    g.querySelector<HTMLElement>(
      '.code-row[data-key="10"] .code-cell',
    )!.focus();
    press("b");
    expect(here()).toBe("/tok/diff/src/A.hs#head-L9");
    expect(
      document.activeElement?.closest(".code-row")?.getAttribute("data-key"),
    ).toBe("11");
  });

  it("split: the other cell, and back to the same link (goal column)", async () => {
    const { main } = open("/tok/diff/src/A.hs?layout=split#base-L11");
    await ready(main);
    const base = main.querySelector<HTMLElement>(
      '.code-row[data-key="10"] .code-cell[data-side="base"]',
    )!;
    await vi.waitFor(() =>
      expect(base.querySelectorAll("a.code-link")).toHaveLength(2),
    );
    base.focus();
    press("ArrowRight", "ArrowRight");
    expect(document.activeElement?.textContent).toBe("old");
    press("b");
    expect(at()).toEqual({ side: "head", key: "10" });
    await vi.waitFor(() =>
      expect(here()).toBe("/tok/diff/src/A.hs?layout=split#head-L11"),
    );
    press("b");
    expect(document.activeElement?.textContent).toBe("old");
    await vi.waitFor(() =>
      expect(here()).toBe("/tok/diff/src/A.hs?layout=split#base-L11"),
    );
  });

  // Head: e1 e2 a1 a2 e3 e4; base: e1 e2 e3 e4.
  const inserted = {
    "/tok/api/diff/src/A.hs": [
      200,
      diffBody({
        diff: {
          kind: "lines",
          runs: [
            ["equal", 2],
            ["insert", 2],
            ["equal", 2],
          ],
          crlfLines: 0,
          bom: null,
        },
      }),
    ],
    "/tok/api/file/base/src/A.hs": [200, file("e1\ne2\ne3\ne4\n")],
    "/tok/api/file/head/src/A.hs": [200, file("e1\ne2\na1\na2\ne3\ne4\n")],
  } satisfies Record<string, [number, unknown]>;

  it("split, an empty cell: the nearest equal line", async () => {
    const { main } = open("/tok/diff/src/A.hs?layout=split#head-L4", inserted);
    await ready(main);
    main
      .querySelector<HTMLElement>(
        '.code-row[data-key="3"] .code-cell[data-side="head"]',
      )!
      .focus();
    press("b");
    expect(at()).toEqual({ side: "base", key: "4" });
    await vi.waitFor(() =>
      expect(here()).toBe("/tok/diff/src/A.hs?layout=split#base-L3"),
    );
  });

  // Base: e1 e2 d1 d2 e3 e4; head: e1 e2 e3 e4.
  const removed = {
    "/tok/api/diff/src/A.hs": [
      200,
      diffBody({
        diff: {
          kind: "lines",
          runs: [
            ["equal", 2],
            ["delete", 2],
            ["equal", 2],
          ],
          crlfLines: 0,
          bom: null,
        },
      }),
    ],
    "/tok/api/file/base/src/A.hs": [200, file("e1\ne2\nd1\nd2\ne3\ne4\n")],
    "/tok/api/file/head/src/A.hs": [200, file("e1\ne2\ne3\ne4\n")],
  } satisfies Record<string, [number, unknown]>;

  it("split, from an empty cell to the marked line: no navigation; a later landing works", async () => {
    const { main } = open("/tok/diff/src/A.hs?layout=split#base-L4", removed);
    await ready(main);
    const cell = (k: number, side: string) =>
      main.querySelector<HTMLElement>(
        `.code-row[data-key="${k}"] .code-cell[data-side="${side}"]`,
      )!;
    cell(3, "head").focus();
    expect(at()).toEqual({ side: "head", key: "3" });
    const n = history.length;
    press("b");
    expect(at()).toEqual({ side: "base", key: "3" });
    expect(here()).toBe("/tok/diff/src/A.hs?layout=split#base-L4");
    expect(history.length).toBe(n);
    press("ArrowDown", "ArrowDown");
    expect(at()).toEqual({ side: "base", key: "4" });
    // Forward to an entry at the same hash, from a code link: it lands.
    history.pushState({ codeJump: true }, "", location.href);
    window.dispatchEvent(new PopStateEvent("popstate"));
    await vi.waitFor(() => expect(at()).toEqual({ side: "base", key: "3" }));
  });

  it("the button: focus stays, the cell is said after the hash change", async () => {
    const { main } = open("/tok/diff/src/A.hs?layout=split#base-L11");
    await ready(main);
    const b = otherButton(main)!;
    // The key is in the tip, not the label (D-365).
    expect(b.textContent).toBe("Other side");
    expect(b.dataset.tip).toBe("Key: b");
    expect(b.getAttribute("aria-keyshortcuts")).toBe("b");
    b.focus();
    b.click();
    expect(document.activeElement).toBe(b);
    await vi.waitFor(() =>
      expect(here()).toBe("/tok/diff/src/A.hs?layout=split#head-L11"),
    );
    await vi.waitFor(() => expect(status()).toBe("added line 11"));
  });

  it("the button keeps the goal column on a short line, like b", async () => {
    const short = [...same, "n", ...after].join("\n") + "\n";
    const { main } = open("/tok/diff/src/A.hs#base-L11", {
      "/tok/api/file/head/src/A.hs": [200, file(short)],
    });
    await ready(main);
    const cell = main.querySelector<HTMLElement>(
      '.code-row[data-key="10"] .code-cell',
    )!;
    await vi.waitFor(() =>
      expect(cell.querySelectorAll("a.code-link")).toHaveLength(2),
    );
    cell.focus();
    for (
      let i = 0;
      i < 5 && document.activeElement?.textContent !== "foo";
      i++
    ) {
      press("ArrowRight", "ArrowRight");
    }
    expect(document.activeElement?.textContent).toBe("foo");
    const b = otherButton(main)!;
    b.focus();
    b.click();
    await vi.waitFor(() => expect(here()).toBe("/tok/diff/src/A.hs#head-L11"));
    // Back with b: the goal is still at foo's column, not "n"'s end.
    press("b");
    await vi.waitFor(() => expect(here()).toBe("/tok/diff/src/A.hs#base-L11"));
    expect(document.activeElement?.textContent).toBe("foo");
  });

  it("diff page: base and head both off (D-363)", async () => {
    const { main } = open("/tok/diff/src/A.hs");
    await ready(main);
    const items = [...document.querySelectorAll(".side-group .side-item")];
    expect(items.map((e) => e.getAttribute("aria-disabled"))).toEqual([
      "true",
      "true",
    ]);
  });
});
