import { createSignal } from "solid-js";
import {
  afterEach,
  beforeEach,
  describe,
  expect,
  it,
  onTestFinished,
  vi,
} from "vitest";
import type { Indexing } from "../api/events";
import { cbor, cborFixture, fixture, stubFetch } from "../../test/fixtures";
import { fakeLayout } from "../../test/layout";
import { fallbackRowHeight as h } from "../source/virtual";
import { originOf } from "../source/origin";
import { noOutline, outlineLoading } from "../source/OutlineButton";
import { mountAppAt, unmountApp } from "../../test/mount";

// Mounts the app at /tok/src/tree/<path>, with the API answering
// status and body for that file. No module tree unless given. No
// highlighting (api/source 404) unless given.
async function open(
  path: string,
  status: number,
  body: unknown,
  modules: [number, unknown] = [404, "not found"],
  source: [number, unknown] = [404, "not found"],
): Promise<HTMLElement> {
  const fetch = stubFetch({
    "/tok/api/files/tree": [200, fixture("files")],
    "/tok/api/modules/tree": modules,
    [`/tok/api/file/tree/${path}`]: [status, body],
    [`/tok/api/source/tree/${path}`]: source,
  });
  const main = mountAppAt(`/tok/src/tree/${path}`).querySelector("main");
  if (main === null) throw new Error("no main");
  await vi.waitFor(() => {
    expect(fetch.mock.calls.map((c) => c[0] as string)).toEqual(
      expect.arrayContaining([
        "/tok/api/files/tree",
        "/tok/api/modules/tree",
        `/tok/api/file/tree/${path}`,
        `/tok/api/source/tree/${path}`,
      ]),
    );
    expect(main.querySelector("h1, p")).not.toBeNull();
  });
  // Let the resource settle.
  await vi.waitFor(() => {
    expect(main.textContent).not.toBe(path);
  });
  return main;
}

beforeEach(() => fakeLayout());

afterEach(() => {
  unmountApp();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
  document.title = "";
});

// The code of each mounted row.
const rows = (main: HTMLElement) =>
  [...main.querySelectorAll(".code-rows .code-cell")].map((c) => c.textContent);

describe("FileView", () => {
  it("shows text as text, with line numbers", async () => {
    const main = await open("app/Main.hs", 200, cborFixture("file-text"));
    expect(main.querySelector("h1")?.textContent).toBe("app/Main.hs");
    expect(document.title).toBe("app/Main.hs \u2014 haskell-reviewer");
    const grid = main.querySelector('[role="grid"]');
    expect(grid?.getAttribute("aria-label")).toBe("File contents");
    expect(grid?.getAttribute("aria-rowcount")).toBe("5");
    // CRLF: not part of the lines.
    expect(rows(main)).toEqual([
      "module Main (main) where",
      "",
      "-- <script>alert(1)</script>",
      "main :: IO ()",
      'main = putStrLn "h\u00e9llo, w\u00f6rld \u2192 \u2713"',
    ]);
    expect(
      [...main.querySelectorAll('[role="row"]')].map((r) =>
        r.getAttribute("aria-rowindex"),
      ),
    ).toEqual(["1", "2", "3", "4", "5"]);
    expect(
      [...main.querySelectorAll('[role="rowheader"]')].map((r) =>
        r.getAttribute("aria-label"),
      ),
    ).toEqual(["1", "2", "3", "4", "5"]);
    // Text only: no script element, and no node with the whole file.
    expect(document.querySelector("script")).toBeNull();
    expect(main.querySelector(".code-row .code-cell *")).toBeNull();
    expect(
      [...main.querySelectorAll(".code-cell")].some((c) =>
        c.textContent.includes("\n"),
      ),
    ).toBe(false);
    // One Tab stop: the first line.
    const stops = main.querySelectorAll('.code-cell[tabindex="0"]');
    expect(stops).toHaveLength(1);
    expect(stops[0]?.textContent).toBe("module Main (main) where");
  });

  it("an empty file", async () => {
    const main = await open(
      "empty.txt",
      200,
      cbor({ generation: 1, filtered: false, kind: "text", text: "" }),
    );
    expect(main.textContent).toContain("This file is empty.");
    expect(main.querySelector('[role="grid"]')).toBeNull();
  });

  it("decodes the path from the URL", async () => {
    const main = await open(
      "a%20b/%C3%A9%23.hs",
      200,
      cborFixture("file-text"),
    );
    expect(main.querySelector("h1")?.textContent).toBe("a b/é#.hs");
  });

  it("binary", async () => {
    const main = await open("assets/logo.png", 200, cborFixture("file-binary"));
    expect(main.textContent).toContain(
      "This file is not UTF-8 text, so it isn't shown (2,048 bytes).",
    );
    expect(main.querySelector("pre")).toBeNull();
  });

  it("too large", async () => {
    const main = await open("data/big.csv", 200, cborFixture("file-too-large"));
    expect(main.textContent).toContain(
      "This file is too large to show (5,242,880 bytes; the limit is 1 MiB).",
    );
  });

  it("symlink, resolved: links to the target file", async () => {
    const main = await open("docs/guide.md", 200, cborFixture("file-symlink"));
    expect(main.textContent).toContain("Symbolic link to ../shared/guide.md");
    const a = main.querySelector("a");
    expect(a?.getAttribute("href")).toBe("/tok/src/tree/shared/guide.md");
  });

  it("symlink, not resolved: no link", async () => {
    const main = await open(
      "docs/old.md",
      200,
      cbor({
        generation: 1,
        filtered: false,
        kind: "symlink",
        target: "/etc/passwd",
        resolved: null,
      }),
    );
    expect(main.textContent).toContain("Symbolic link to /etc/passwd");
    expect(main.querySelector("a")).toBeNull();
  });

  it("submodule", async () => {
    const main = await open("vendor/dep", 200, cborFixture("file-submodule"));
    expect(main.textContent).toContain(
      "Submodule at commit 0123456789abcdef0123456789abcdef01234567. Its files aren't shown.",
    );
  });

  it("nested repo", async () => {
    const main = await open(
      "vendor/nested",
      200,
      cbor({ generation: 1, filtered: false, kind: "submodule", commit: null }),
    );
    expect(main.textContent).toContain(
      "Nested git repository. Its files aren't shown.",
    );
  });

  it("filtered: one note, text and binary", async () => {
    const note = "Shown as on disk: a git filter applies";
    const text = await open(
      "data.bin",
      200,
      cbor({ generation: 1, filtered: true, kind: "text", text: "big\n" }),
    );
    expect(text.querySelectorAll(".file-note")).toHaveLength(1);
    expect(text.querySelector(".file-note")?.textContent).toContain(note);
    unmountApp();
    const bin = await open(
      "logo.png",
      200,
      cbor({ generation: 1, filtered: true, kind: "binary", size: 3 }),
    );
    expect(bin.querySelector(".file-note")?.textContent).toContain(note);
  });

  it("not local: says so (D-343)", async () => {
    const main = await open("big.bin", 200, cborFixture("file-not-local"));
    expect(main.textContent).toContain(
      "Not in the local repo (partial clone).",
    );
    expect(main.querySelector(".file-note")).toBeNull();
  });

  it("not filtered: no note", async () => {
    const main = await open("app/Main.hs", 200, cborFixture("file-text"));
    expect(main.querySelector(".file-note")).toBeNull();
    expect(main.textContent).not.toContain("git filter");
  });

  it("404: not found", async () => {
    const main = await open("gone.hs", 404, "not found");
    expect(main.querySelector("h1")?.textContent).toBe(
      "Not found in this snapshot",
    );
    expect(document.title).toBe("Not found — haskell-reviewer");
  });

  it.each([
    [
      "pkg/src/Lexer.x",
      "Generated from this file by alex: shown as text, not indexed.",
    ],
    [
      "pkg/test/Spec.hs",
      "Preprocessed by hspec-discover: shown as text, not indexed.",
    ],
  ])("banner for %s", async (path, text) => {
    const main = await open(path, 200, cborFixture("file-text"), [
      200,
      fixture("modules"),
    ]);
    await vi.waitFor(() => {
      expect(main.querySelector(".file-banner")?.textContent).toBe(text);
    });
    // Right under the heading.
    expect(main.querySelector(".file-head + .file-banner")).not.toBeNull();
  });

  it.each([
    ["a plain module", [200, fixture("modules")]],
    ["no module tree", [404, "not found"]],
  ] as [string, [number, unknown]][])("no banner: %s", async (_, modules) => {
    const main = await open(
      "pkg/src/Foo.hs",
      200,
      cborFixture("file-text"),
      modules,
    );
    await vi.waitFor(() => {
      expect(main.querySelector(".code-view")).not.toBeNull();
    });
    await new Promise((r) => setTimeout(r, 20));
    expect(main.querySelector(".file-banner")).toBeNull();
  });

  it("other errors", async () => {
    const main = await open("x.hs", 500, "cannot read file");
    expect(main.textContent).toContain("Couldn't load this file.");
  });

  it("bad payload", async () => {
    const main = await open("x.hs", 200, cbor({ kind: "text" }));
    expect(main.textContent).toContain("Couldn't load this file.");
  });

  it("JSON instead of CBOR", async () => {
    const main = await open("x.hs", 200, fixture("file-text"));
    expect(main.textContent).toContain("Couldn't load this file.");
  });
});

describe("FileView loading", () => {
  it("shows a loading text only after a delay", async () => {
    vi.stubGlobal(
      "fetch",
      vi.fn(() => new Promise<Response>(() => undefined)),
    );
    const main = mountAppAt("/tok/src/tree/a.hs").querySelector("main");
    expect(main?.textContent).toBe("a.hs");
    await vi.waitFor(() => {
      expect(main?.textContent).toBe("a.hsLoading…");
    });
  });
});

describe("FileView navigation", () => {
  // Waits for the main heading to say text.
  async function heading(main: HTMLElement, text: string) {
    await vi.waitFor(() => {
      expect(main.querySelector("h1")?.textContent).toBe(text);
    });
  }

  it("a sidebar link navigates under the token, focus stays", async () => {
    stubFetch({
      "/tok/api/files/tree": [200, fixture("files")],
      "/tok/api/file/tree/app/Main.hs": [200, cborFixture("file-text")],
    });
    const root = mountAppAt("/tok");
    const nav = root.querySelector("#frame-sidebar");
    const main = root.querySelector("main");
    if (nav === null || main === null) throw new Error("no frame");
    await vi.waitFor(() => {
      expect(nav.querySelector(".file-tree button")?.textContent).toBe("app");
    });
    nav.querySelector<HTMLElement>(".file-tree button")?.click();
    const link = nav.querySelector<HTMLElement>(".file-tree a");
    if (link === null) throw new Error("no link");
    link.focus();
    link.click();
    await heading(main, "app/Main.hs");
    expect(window.location.pathname).toBe("/tok/src/tree/app/Main.hs");
    await vi.waitFor(() => {
      expect(main.querySelector(".code-view")).not.toBeNull();
    });
    expect(document.activeElement).toBe(link);
  });

  it("a link in main moves focus to the new heading", async () => {
    stubFetch({
      "/tok/api/files/tree": [200, fixture("files")],
      "/tok/api/file/tree/docs/guide.md": [200, cborFixture("file-symlink")],
      "/tok/api/file/tree/shared/guide.md": [200, cborFixture("file-text")],
    });
    const main = mountAppAt("/tok/src/tree/docs/guide.md").querySelector(
      "main",
    );
    if (main === null) throw new Error("no main");
    await vi.waitFor(() => {
      expect(main.querySelector("a")).not.toBeNull();
    });
    const link = main.querySelector("a");
    link?.focus();
    link?.click();
    await heading(main, "shared/guide.md");
    const h1 = main.querySelector("h1");
    expect(h1?.getAttribute("tabindex")).toBe("-1");
    expect(document.activeElement).toBe(h1);
  });

  it("a late reply for the old file never shows", async () => {
    let late: ((r: Response) => void) | undefined;
    const json = (body: unknown) =>
      new Response(JSON.stringify(body), { status: 200 });
    const ok = (bytes: Uint8Array<ArrayBuffer>) =>
      new Response(bytes, { status: 200 });
    vi.stubGlobal(
      "fetch",
      vi.fn((url: string): Promise<Response> => {
        if (url === "/tok/api/files/tree") {
          return Promise.resolve(json(fixture("files")));
        }
        if (url === "/tok/api/file/tree/app/Main.hs") {
          return new Promise((resolve) => (late = resolve));
        }
        return Promise.resolve(
          ok(
            cbor({
              generation: 1,
              filtered: false,
              kind: "text",
              text: "new file\n",
            }),
          ),
        );
      }),
    );
    const root = mountAppAt("/tok/src/tree/app/Main.hs");
    const main = root.querySelector("main");
    if (main === null) throw new Error("no main");
    await vi.waitFor(() => {
      expect(late).toBeDefined();
      expect(
        root.querySelectorAll("nav .file-tree button").length,
      ).toBeGreaterThan(0);
    });
    // Go to another file, through the router.
    [...root.querySelectorAll<HTMLElement>("nav .file-tree button")]
      .find((b) => b.textContent === "shared")
      ?.click();
    root
      .querySelector<HTMLElement>('nav a[href="/tok/src/tree/shared/guide.md"]')
      ?.click();
    await vi.waitFor(() => {
      expect(rows(main)).toEqual(["new file"]);
    });
    late?.(ok(cborFixture("file-text")));
    await new Promise((r) => setTimeout(r, 50));
    expect(main.querySelector("h1")?.textContent).toBe("shared/guide.md");
    expect(rows(main)).toEqual(["new file"]);
  });
});

describe("FileView #L<n>", () => {
  let frames: FrameRequestCallback[] = [];

  beforeEach(() => {
    frames = [];
    vi.stubGlobal("requestAnimationFrame", (f: FrameRequestCallback) => {
      frames.push(f);
      return frames.length;
    });
    vi.stubGlobal("cancelAnimationFrame", () => undefined);
  });

  function flush(): void {
    const fs = frames;
    frames = [];
    for (const f of fs) f(0);
  }

  const marked = (main: HTMLElement) =>
    [...main.querySelectorAll(".code-row.code-line-target")].map((e) =>
      e.getAttribute("data-line"),
    );
  const status = (main: HTMLElement) =>
    main.querySelector('.file-text [role="status"]')?.textContent;
  const stop = (main: HTMLElement) =>
    main
      .querySelector('.code-cell[tabindex="0"]')
      ?.parentElement?.getAttribute("data-line");

  async function at(hash: string, text?: string): Promise<HTMLElement> {
    stubFetch({
      "/tok/api/files/tree": [200, fixture("files")],
      "/tok/api/file/tree/app/Main.hs": [
        200,
        text === undefined
          ? cborFixture("file-text")
          : cbor({ generation: 1, filtered: false, kind: "text", text }),
      ],
    });
    const main = mountAppAt(`/tok/src/tree/app/Main.hs${hash}`).querySelector(
      "main",
    );
    if (main === null) throw new Error("no main");
    await vi.waitFor(() => {
      expect(main.querySelector(".code-view")).not.toBeNull();
    });
    return main;
  }

  const scrollSpy = () =>
    vi
      .spyOn(HTMLElement.prototype, "scrollIntoView")
      .mockImplementation(() => undefined);

  it("marks the line, makes it the cursor, page scroll after a frame", async () => {
    const scroll = vi
      .spyOn(window, "scrollBy")
      .mockImplementation(() => undefined);
    const main = await at("#L3");
    expect(marked(main)).toEqual(["3"]);
    expect(stop(main)).toBe("3");
    expect(status(main)).toBe("Line 3 marked.");
    // The row is below the window (happy-dom: all rects at 0, so fake it).
    const row = main.querySelector(".code-row.code-line-target");
    if (row === null) throw new Error("no row");
    vi.spyOn(row, "getBoundingClientRect").mockReturnValue(
      new DOMRect(0, window.innerHeight + 50, 100, h),
    );
    expect(scroll).not.toHaveBeenCalled();
    flush();
    expect(scroll).toHaveBeenCalledWith(0, 50 + h);
    // No focus moved.
    expect(document.activeElement?.closest(".code-view")).toBeNull();
  });

  it("a line far down: mounted, and the view scrolls to it", async () => {
    const text = Array.from({ length: 20000 }, (_, i) => `l${i + 1}`).join(
      "\n",
    );
    const main = await at("#L12345", text);
    expect(marked(main)).toEqual(["12345"]);
    expect(stop(main)).toBe("12345");
    const view = main.querySelector<HTMLElement>(".code-view");
    if (view === null) throw new Error("no view");
    // Row 12345 is inside the 600 px box.
    const top = 12344 * h;
    await vi.waitFor(() => {
      flush();
      expect(view.scrollTop).toBeLessThanOrEqual(top);
      expect(view.scrollTop + 600).toBeGreaterThanOrEqual(top + h);
    });
  });

  it("a range; past the end is cut", async () => {
    const main = await at("#L2-L4");
    expect(marked(main)).toEqual(["2", "3", "4"]);
    expect(status(main)).toBe("Lines 2\u20134 marked.");
    unmountApp();
    const cut = await at("#L4-L99");
    expect(marked(cut)).toEqual(["4", "5"]);
    expect(status(cut)).toBe("Lines 4\u20135 marked.");
  });

  // #L0: no line 0; #L6 and #L9: the file has 5 lines.
  it.each(["#L0", "#L6", "#L9", "#L6-L8", "#L4-L2", "#junk"])(
    "%s: nothing marked",
    async (hash) => {
      const scroll = scrollSpy();
      const main = await at(hash);
      flush();
      expect(marked(main)).toEqual([]);
      expect(stop(main)).toBe("1");
      // Only the sidebar scrolls (to the current file), not the view.
      expect(
        scroll.mock.contexts.filter(
          (el) => el instanceof Element && el.closest(".code-view") !== null,
        ),
      ).toEqual([]);
      expect(status(main)).toBe("");
    },
  );

  it("a hash change moves the mark, no refetch", async () => {
    const main = await at("#L1");
    const fetch = vi.mocked(globalThis.fetch);
    const calls = fetch.mock.calls.length;
    go(main, "#L5");
    await vi.waitFor(() => {
      expect(marked(main)).toEqual(["5"]);
    });
    expect(stop(main)).toBe("5");
    expect(fetch.mock.calls.length).toBe(calls);
  });

  it("a hash change with focus on a line: focus moves to the mark", async () => {
    const text = Array.from({ length: 20000 }, (_, i) => `l${i + 1}`).join(
      "\n",
    );
    const main = await at("#L1", text);
    main
      .querySelector<HTMLElement>('.code-row[data-line="1"] .code-cell')
      ?.focus();
    go(main, "#L15000");
    await vi.waitFor(() => {
      expect(marked(main)).toEqual(["15000"]);
    });
    expect(
      document.activeElement?.closest(".code-row")?.getAttribute("data-line"),
    ).toBe("15000");
  });
});

// Follow a link to hash on this page, through the router.
function go(main: HTMLElement, hash: string): void {
  const a = document.createElement("a");
  a.href = `/tok/src/tree/app/Main.hs${hash}`;
  main.append(a);
  a.click();
}

describe("FileView highlighting", () => {
  const lexed = (over: Record<string, unknown> = {}) => ({
    generation: 1,
    path: "app/Main.hs",
    ref: "Main",
    tier: { kind: "syntactic", reason: "no-hie" },
    partial: false,
    filtered: false,
    highlight: "lexed",
    // module (keyword), Main (typeCon), line 3 excluded (a region run),
    // the string on line 5 (literal; non-ASCII inside).
    runs: [
      1, 1, 0, 7, 0, 0, 0, 8, 0, 12, 1, 0, 2, 1, 1, 1, 7, 0, 2, 17, 0, 35, 4, 0,
    ],
    regions: [1, 3, 3],
    targets: [],
    outline: [
      ["value", "val:main", "main", 4, 4, 5],
      ["instance", "inst:Show:T", "instance Show T", 5, 5, 5],
    ],
    ...over,
  });

  // Mounts app/Main.hs (file-text fixture); api/source answers when
  // answer() is called.
  async function openLate(status: number, body: unknown) {
    let answer: (() => void) | undefined;
    const routes = stubFetch({
      "/tok/api/files/tree": [200, fixture("files")],
      "/tok/api/file/tree/app/Main.hs": [200, cborFixture("file-text")],
    });
    const plain = routes.getMockImplementation()!;
    routes.mockImplementation((input) => {
      if (input === "/tok/api/source/tree/app/Main.hs") {
        return new Promise((resolve) => {
          answer = () =>
            resolve(
              new Response(new Uint8Array(cbor(body)), {
                status,
                headers: { "Content-Type": "application/cbor" },
              }),
            );
        });
      }
      return plain(input);
    });
    const main = mountAppAt("/tok/src/tree/app/Main.hs").querySelector("main");
    if (main === null) throw new Error("no main");
    await vi.waitFor(() => {
      expect(rows(main)).toHaveLength(5);
      expect(answer).toBeDefined();
    });
    return { main, answer: () => answer?.() };
  }

  const spans = (main: HTMLElement, n: number) =>
    [
      ...main.querySelectorAll(`.code-row[data-line="${n}"] .code-cell > span`),
    ].map((s) => [s.className, s.textContent]);
  const row = (main: HTMLElement, n: number) =>
    main.querySelector(`.code-row[data-line="${n}"]`);

  it("plain first, then highlighted, same text", async () => {
    const { main, answer } = await openLate(200, lexed());
    const text = rows(main);
    expect(main.querySelector(".code-cell span")).toBeNull();
    answer();
    await vi.waitFor(() => {
      expect(spans(main, 1)).toEqual([
        ["hl-keyword", "module"],
        ["hl-typeCon", "Main"],
      ]);
    });
    expect(spans(main, 5)).toEqual([["hl-literal", '"héllo, wörld → ✓"']]);
    expect(rows(main)).toEqual(text);
    // Excluded: a class, a label; the whole line greyed.
    expect(row(main, 3)?.classList.contains("code-excluded")).toBe(true);
    expect(
      row(main, 3)?.querySelector(".code-num")?.getAttribute("aria-label"),
    ).toBe("3, excluded by CPP");
    expect(spans(main, 3)).toEqual([
      ["hl-cppExcluded", "-- <script>alert(1)</script>"],
    ]);
    expect(document.querySelector("script")).toBeNull();
    // Outline markers: docs links, not Tab stops.
    const mark = row(main, 4)?.querySelector("a.code-outline-mark");
    expect(mark?.getAttribute("href")).toBe("/tok/docs/tree/Main#val%3Amain");
    expect(mark?.getAttribute("tabindex")).toBe("-1");
    expect(mark?.getAttribute("aria-label")).toBe("Docs: main");
    expect(
      row(main, 5)?.querySelector("a.code-outline-mark")?.getAttribute("title"),
    ).toBe("Docs: instance Show T");
  });

  // The toolbar's Outline button (D-420): off until the outline comes.
  const outlineButton = (main: HTMLElement) =>
    main.querySelector<HTMLButtonElement>(".code-toolbar .outline-button");

  it("the outline popup: docs and line links", async () => {
    const { main, answer } = await openLate(200, lexed());
    expect(outlineButton(main)?.getAttribute("aria-disabled")).toBe("true");
    // A Haskell file: not in yet, not "no outline".
    expect(outlineButton(main)?.dataset.tip).toBe(outlineLoading);
    expect(main.querySelector(".outline-popup li")).toBeNull();
    answer();
    await vi.waitFor(() => {
      expect(outlineButton(main)?.textContent).toBe("Outline (2) ▾");
    });
    expect(outlineButton(main)?.hasAttribute("aria-disabled")).toBe(false);
    const nav = main.querySelector('.outline-popup nav[aria-label="Outline"]');
    expect(
      [...(nav?.querySelectorAll("a") ?? [])].map((a) => [
        a.textContent,
        a.getAttribute("href"),
      ]),
    ).toEqual([
      ["main", "/tok/docs/tree/Main#val%3Amain"],
      ["line 4", "/tok/src/tree/app/Main.hs#L4"],
      ["instance Show T", "/tok/docs/tree/Main#inst%3AShow%3AT"],
      ["line 5", "/tok/src/tree/app/Main.hs#L5"],
    ]);
    // Nothing under the view any more.
    expect(main.querySelector(".code-wrap ~ *")).toBeNull();
  });

  it("a plain answer on a .hs: off, no outline (none will come)", async () => {
    const { main, answer } = await openLate(200, {
      generation: 1,
      path: "app/Main.hs",
      ref: null,
      tier: { kind: "syntactic", reason: "no-hie" },
      partial: false,
      filtered: false,
      highlight: "plain",
    });
    expect(outlineButton(main)?.dataset.tip).toBe(outlineLoading);
    answer();
    await vi.waitFor(() => {
      expect(outlineButton(main)?.dataset.tip).toBe(noOutline);
    });
    expect(outlineButton(main)?.getAttribute("aria-disabled")).toBe("true");
  });

  it("an empty outline: off, no outline", async () => {
    const { main, answer } = await openLate(200, lexed({ outline: [] }));
    answer();
    await vi.waitFor(() => {
      expect(outlineButton(main)?.dataset.tip).toBe(noOutline);
    });
    expect(outlineButton(main)?.getAttribute("aria-disabled")).toBe("true");
  });

  it("no ref: no docs links, line links stay", async () => {
    const { main, answer } = await openLate(200, lexed({ ref: null }));
    answer();
    await vi.waitFor(() => {
      expect(main.querySelector(".outline-popup li")).not.toBeNull();
    });
    expect(main.querySelector(".code-outline-mark")).toBeNull();
    expect(
      [...main.querySelectorAll(".outline-popup a")].map((a) => a.textContent),
    ).toEqual(["line 4", "line 5"]);
  });

  it.each([
    ["another generation", 200, lexed({ generation: 2 })],
    [
      "plain",
      200,
      {
        generation: 1,
        path: "app/Main.hs",
        ref: "Main",
        tier: { kind: "syntactic", reason: "no-hie" },
        partial: false,
        filtered: false,
        highlight: "plain",
      },
    ],
    ["not found", 404, { generation: 1, kind: "not-found", what: "file" }],
    ["a server error", 500, "cannot index module"],
    ["a bad body", 200, { generation: 1 }],
  ])("%s: stays plain, no message", async (_, status, body) => {
    const { main, answer } = await openLate(status, body);
    // The outline button's reason may change (a plain answer: none
    // will come); nothing else.
    const text = () =>
      main.textContent.replace(outlineLoading, "").replace(noOutline, "");
    const before = text();
    answer();
    await new Promise((r) => setTimeout(r, 20));
    expect(main.querySelector(".code-cell span")).toBeNull();
    expect(main.querySelector(".outline-popup li, .code-excluded")).toBeNull();
    expect(text()).toBe(before);
  });
});

describe("FileView links and refetch", () => {
  // app/Main.hs (file-text): "(main)" on line 1 uses main; main's
  // signature (line 4) and equation (line 5) are its definition;
  // putStrLn is external.
  const targets = [
    [
      "decl",
      "Main",
      "app/Main.hs",
      4,
      "val:main",
      [],
      1,
      "main :: IO ()",
      true,
    ],
    ["external", "Prelude", null, "only-open", 1, "putStrLn +module:Prelude"],
    [
      "decl",
      "Main",
      "app/Main.hs",
      4,
      "val:main",
      [],
      1,
      "main :: IO ()",
      false,
    ],
  ];
  const runs = [
    1, 1, 0, 7, 0, 0, 0, 8, 0, 12, 1, 0, 0, 14, 0, 18, 2, 3, 3, 1, 0, 5, 2, 1,
    1, 1, 0, 5, 2, 1, 0, 8, 0, 16, 2, 2,
  ];
  const lexed = (over: Record<string, unknown> = {}) => ({
    generation: 1,
    path: "app/Main.hs",
    ref: "Main",
    tier: { kind: "syntactic", reason: "no-hie" },
    partial: false,
    filtered: false,
    highlight: "lexed",
    runs,
    regions: [],
    targets,
    outline: [],
    ...over,
  });

  // Mounts app/Main.hs; api/source answers with the next of answers
  // (the last one again when they run out). now: Date.now.
  async function openWith(
    answers: [number, unknown][] | ((call: number) => Promise<Response>),
    indexing: () => Indexing | undefined = () => undefined,
    url = "/tok/src/tree/app/Main.hs",
  ) {
    const plain = stubFetch({
      "/tok/api/files/tree": [200, fixture("files")],
      "/tok/api/file/tree/app/Main.hs": [200, cborFixture("file-text")],
    }).getMockImplementation()!;
    let calls = 0;
    const signals: (AbortSignal | undefined)[] = [];
    const mock = vi.fn((input: RequestInfo | URL, init?: RequestInit) => {
      if (input !== "/tok/api/source/tree/app/Main.hs") return plain(input);
      signals.push(init?.signal ?? undefined);
      calls++;
      if (typeof answers === "function") return answers(calls);
      const [status, body] = answers[Math.min(calls - 1, answers.length - 1)]!;
      return Promise.resolve(
        new Response(new Uint8Array(cbor(body)), {
          status,
          headers: { "Content-Type": "application/cbor" },
        }),
      );
    });
    vi.stubGlobal("fetch", mock);
    const main = mountAppAt(url, undefined, indexing).querySelector("main");
    if (main === null) throw new Error("no main");
    await vi.waitFor(() => {
      expect(main.querySelector("a.code-link")).not.toBeNull();
    });
    return { main, calls: () => calls, signals };
  }

  const linkOn = (main: HTMLElement, n: number) => {
    const a = main.querySelector<HTMLAnchorElement>(
      `.code-row[data-line="${n}"] a.code-link`,
    );
    if (a === null) throw new Error(`no link on ${n}`);
    return a;
  };

  it("links: use to its line, definition to docs, external to Hoogle", async () => {
    const { main } = await openWith([[200, lexed()]]);
    const use = linkOn(main, 1);
    expect(use.textContent).toBe("main");
    expect(use.getAttribute("href")).toBe("/tok/src/tree/app/Main.hs#L4");
    expect(use.getAttribute("aria-label")).toBe(
      "main, defined in app/Main.hs line 4",
    );
    expect(linkOn(main, 4).getAttribute("href")).toBe(
      "/tok/docs/tree/Main#val%3Amain",
    );
    const ext = main.querySelectorAll<HTMLAnchorElement>(
      '.code-row[data-line="5"] a.code-link',
    )[1];
    expect(ext?.getAttribute("href")).toBe(
      "https://hoogle.haskell.org/?hoogle=putStrLn%20%2Bmodule%3APrelude",
    );
    expect(ext?.getAttribute("target")).toBe("_blank");
  });

  it("a same-file link: the cursor goes to the definition's name", async () => {
    const { main } = await openWith([[200, lexed()]]);
    const use = linkOn(main, 1);
    use.focus();
    use.click();
    await vi.waitFor(() => {
      expect(window.location.hash).toBe("#L4");
      expect(document.activeElement).toBe(linkOn(main, 4));
    });
  });

  it("a same-file link to the hash we're on: no navigation, the cursor moves", async () => {
    const { main } = await openWith(
      [[200, lexed()]],
      undefined,
      "/tok/src/tree/app/Main.hs#L4",
    );
    const use = linkOn(main, 1);
    use.focus();
    const click = new MouseEvent("click", {
      bubbles: true,
      cancelable: true,
      detail: 1,
    });
    use.dispatchEvent(click);
    expect(click.defaultPrevented).toBe(true);
    expect(window.location.hash).toBe("#L4");
    expect(document.activeElement).toBe(linkOn(main, 4));
  });

  it("Back comes to the line a link was followed from (D-339)", async () => {
    const { main } = await openWith([[200, lexed()]]);
    const def = linkOn(main, 4);
    def.focus();
    const len = window.history.length;
    def.click();
    await vi.waitFor(() => {
      expect(window.location.pathname).toBe("/tok/docs/tree/Main");
    });
    // The origin entry, then the docs page.
    expect(window.history.length).toBe(len + 2);
    window.history.back();
    await vi.waitFor(() => {
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/src/tree/app/Main.hs#L4",
      );
      expect(document.activeElement).toBe(linkOn(main, 4));
    });
  });

  it("a same-file link: Back comes to the line it was on", async () => {
    const { main } = await openWith(
      [[200, lexed()]],
      undefined,
      "/tok/src/tree/app/Main.hs#L5",
    );
    const use = linkOn(main, 1);
    use.focus();
    use.click();
    await vi.waitFor(() => {
      expect(window.location.hash).toBe("#L4");
    });
    window.history.back();
    await vi.waitFor(() => {
      expect(window.location.hash).toBe("#L1");
      expect(document.activeElement).toBe(linkOn(main, 1));
    });
    window.history.back();
    await vi.waitFor(() => {
      expect(window.location.hash).toBe("#L5");
    });
  });

  it("a ctrl-click or an external link: no history entry", async () => {
    const { main } = await openWith(
      [[200, lexed()]],
      undefined,
      "/tok/src/tree/app/Main.hs#L2",
    );
    const len = window.history.length;
    // Last of all: jsdom would follow them.
    const stop = (e: Event) => e.preventDefault();
    window.addEventListener("click", stop);
    onTestFinished(() => window.removeEventListener("click", stop));
    const def = linkOn(main, 4);
    def.focus();
    const ctrl = new MouseEvent("click", {
      bubbles: true,
      cancelable: true,
      ctrlKey: true,
    });
    def.dispatchEvent(ctrl);
    const ext = main.querySelectorAll<HTMLAnchorElement>(
      '.code-row[data-line="5"] a.code-link',
    )[1]!;
    ext.focus();
    ext.click();
    expect(window.history.length).toBe(len);
    expect(window.location.hash).toBe("#L2");
    expect(originOf(window.history.state)).toBeUndefined();
  });

  it("from line 1 with no hash: no entry, Back lands on line 1", async () => {
    const { main } = await openWith([[200, lexed()]]);
    const use = linkOn(main, 1);
    use.focus();
    const len = window.history.length;
    use.click();
    await vi.waitFor(() => {
      expect(window.location.hash).toBe("#L4");
    });
    expect(window.history.length).toBe(len + 1);
    window.history.back();
    await vi.waitFor(() => {
      expect(window.location.hash).toBe("");
      expect(document.activeElement).toBe(linkOn(main, 1));
    });
  });

  it("References to a declaration: Back comes to its line", async () => {
    const { main } = await openWith([[200, lexed()]]);
    const button = main.querySelector<HTMLButtonElement>(".code-refs-button")!;
    linkOn(main, 4).focus();
    await vi.waitFor(() =>
      expect(button.textContent).toBe("References to main"),
    );
    button.click();
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/refs/tree/Main"),
    );
    window.history.back();
    await vi.waitFor(() => {
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/src/tree/app/Main.hs#L4",
      );
      expect(document.activeElement).toBe(linkOn(main, 4));
    });
  });

  it("References: a declaration goes to its page; an outside name says why", async () => {
    const { main } = await openWith([[200, lexed()]]);
    const button = main.querySelector<HTMLButtonElement>(".code-refs-button")!;
    expect(button.textContent).toBe("References");
    const note = main.querySelector(".code-refs-note")!;
    button.click();
    expect(note.textContent).toBe("Put the cursor on a name first.");
    linkOn(main, 1).focus();
    await vi.waitFor(() =>
      expect(button.textContent).toBe("References to main"),
    );
    // The external putStrLn.
    main
      .querySelectorAll<HTMLAnchorElement>(
        '.code-row[data-line="5"] a.code-link',
      )[1]!
      .focus();
    await vi.waitFor(() => expect(button.textContent).toBe("References"));
    button.click();
    expect(note.textContent).toBe(
      "References need a name declared in this project.",
    );
    linkOn(main, 1).focus();
    await vi.waitFor(() =>
      expect(button.textContent).toBe("References to main"),
    );
    button.click();
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.search).toBe(
        "/tok/refs/tree/Main?decl=val%3Amain",
      ),
    );
  });

  describe("refetch while partial", () => {
    let now = 1000;
    beforeEach(() => {
      now = 1000;
      vi.spyOn(Date, "now").mockImplementation(() => now);
    });
    const at = (generation: number, ready: number): Indexing => ({
      generation,
      side: "tree",
      total: 2,
      ready,
      failed: 0,
    });
    const settle = () => new Promise((r) => setTimeout(r, 20));

    it("throttled, then due, then once at done; never for another snapshot", async () => {
      const [ix, setIx] = createSignal<Indexing>();
      // eslint-disable-next-line solid/reactivity -- read by the view
      const { calls } = await openWith([[200, lexed({ partial: true })]], ix);
      expect(calls()).toBe(1);
      now = 1500;
      setIx(at(1, 1));
      await settle();
      expect(calls()).toBe(1);
      now = 2100;
      setIx(at(1, 1));
      await vi.waitFor(() => expect(calls()).toBe(2));
      now = 2200;
      setIx(at(1, 2));
      await vi.waitFor(() => expect(calls()).toBe(3));
      setIx({ ...at(1, 2) });
      now = 9000;
      setIx(at(2, 1));
      await settle();
      expect(calls()).toBe(3);
    });

    it("a late answer of an earlier fetch is dropped; unmount aborts", async () => {
      const [ix, setIx] = createSignal<Indexing>();
      const body = (line: number) =>
        new Response(
          new Uint8Array(
            cbor(
              lexed({
                partial: true,
                targets: targets.map((t, i) =>
                  i === 2 ? [...t.slice(0, 3), line, ...t.slice(4)] : t,
                ),
              }),
            ),
          ),
          { status: 200, headers: { "Content-Type": "application/cbor" } },
        );
      let late: ((r: Response) => void) | undefined;
      // eslint-disable-next-line solid/reactivity -- read by the view
      const { main, calls, signals } = await openWith(
        (call) =>
          call === 2
            ? new Promise((done) => (late = done))
            : Promise.resolve(body(call === 1 ? 4 : 5)),
        ix,
      );
      now = 2000;
      setIx(at(1, 1));
      await vi.waitFor(() => expect(late).toBeDefined());
      now = 3100;
      setIx(at(1, 1));
      await vi.waitFor(() => {
        expect(calls()).toBe(3);
        expect(linkOn(main, 1).getAttribute("href")).toContain("#L5");
      });
      expect(signals[1]?.aborted).toBe(true);
      late?.(body(2));
      await settle();
      expect(linkOn(main, 1).getAttribute("href")).toContain("#L5");
      expect(signals[2]?.aborted).toBe(false);
      unmountApp();
      expect(signals[2]?.aborted).toBe(true);
    });

    it("not partial: no refetch", async () => {
      const [ix, setIx] = createSignal<Indexing>();
      // eslint-disable-next-line solid/reactivity -- read by the view
      const { calls } = await openWith([[200, lexed()]], ix);
      now = 5000;
      setIx(at(1, 1));
      await settle();
      expect(calls()).toBe(1);
    });

    it("a failed refetch keeps the last highlight; an equal one no redraw", async () => {
      const [ix, setIx] = createSignal<Indexing>();
      // eslint-disable-next-line solid/reactivity -- read by the view
      const { main, calls } = await openWith(
        [
          [200, lexed({ partial: true })],
          [500, "boom"],
          [200, lexed({ partial: true })],
          [200, lexed({ partial: true, targets: [...targets].reverse() })],
        ],
        ix,
      );
      const first = linkOn(main, 1);
      for (const [i, t] of [2000, 3100, 4200].entries()) {
        now = t;
        setIx(at(1, 1));
        await vi.waitFor(() => expect(calls()).toBe(i + 2));
        await settle();
        // Still there, the same node: no redraw.
        if (i < 2) expect(linkOn(main, 1)).toBe(first);
      }
      // A changed answer redraws.
      expect(linkOn(main, 1)).not.toBe(first);
      expect(first.isConnected).toBe(false);
    });
  });
});

// A text search link (D-310): state {codeJump, cp, len} marks the
// match as a find hit, and the cursor goes there.
describe("FileView landing mark", () => {
  class FakeHighlight extends Set<Range> {
    priority = 0;
  }
  let registry: Map<string, FakeHighlight>;
  beforeEach(() => {
    registry = new Map();
    vi.stubGlobal("Highlight", FakeHighlight);
    vi.stubGlobal("CSS", { highlights: registry });
  });
  const texts = (name: string) =>
    [...(registry.get(name) ?? [])].map((r) => r.toString());

  async function land(
    state: unknown,
    body: unknown = cborFixture("file-text"),
    line = 5,
  ): Promise<HTMLElement> {
    stubFetch({
      "/tok/api/files/tree": [200, fixture("files")],
      "/tok/api/file/tree/app/Main.hs": [200, body],
    });
    const main = mountAppAt(
      `/tok/src/tree/app/Main.hs#L${line}`,
      undefined,
      undefined,
      state,
    ).querySelector("main");
    if (main === null) throw new Error("no main");
    await vi.waitFor(() => {
      expect(main.querySelector(".code-row")).not.toBeNull();
    });
    return main;
  }

  it("marks the match, the line and the cursor", async () => {
    // Line 5: main = putStrLn "héllo, wörld → ✓"
    const main = await land({ codeJump: true, cp: 18, len: 5 });
    await vi.waitFor(() => {
      expect(texts("code-find-current")).toEqual(["héllo"]);
    });
    expect(
      main.querySelector(".code-find-line")?.getAttribute("data-line"),
    ).toBe("5");
    // No find bar opened, no query put in it.
    expect(main.querySelector(".find-bar input")).toBeNull();
  });

  it("Esc takes the mark away", async () => {
    await land({ codeJump: true, cp: 18, len: 5 });
    await vi.waitFor(() => {
      expect(texts("code-find-current")).toEqual(["héllo"]);
    });
    document.body.dispatchEvent(
      new KeyboardEvent("keydown", {
        key: "Escape",
        code: "Escape",
        bubbles: true,
      }),
    );
    await vi.waitFor(() => {
      expect(texts("code-find-current")).toEqual([]);
    });
  });

  it("a match past the line's end (the file changed): no mark", async () => {
    await land({ codeJump: true, cp: 30, len: 40 });
    await new Promise((r) => setTimeout(r, 50));
    expect(texts("code-find-current")).toEqual([]);
  });

  it("a refs link (no len): no mark", async () => {
    await land({ codeJump: true, cp: 8 });
    await new Promise((r) => setTimeout(r, 50));
    expect(texts("code-find-current")).toEqual([]);
  });
});

describe("FileView landing mark, more", () => {
  class FakeHighlight extends Set<Range> {
    priority = 0;
  }
  let registry: Map<string, FakeHighlight>;
  beforeEach(() => {
    registry = new Map();
    vi.stubGlobal("Highlight", FakeHighlight);
    vi.stubGlobal("CSS", { highlights: registry });
  });
  const texts = (name: string) =>
    [...(registry.get(name) ?? [])].map((r) => r.toString());

  async function mountAt(text: string, line: number, state: unknown) {
    stubFetch({
      "/tok/api/files/tree": [200, fixture("files")],
      "/tok/api/file/tree/app/Main.hs": [
        200,
        cbor({ generation: 1, filtered: false, kind: "text", text }),
      ],
    });
    const main = mountAppAt(
      `/tok/src/tree/app/Main.hs#L${line}`,
      undefined,
      undefined,
      state,
    ).querySelector("main");
    if (main === null) throw new Error("no main");
    await vi.waitFor(() => {
      expect(main.querySelector(".code-row")).not.toBeNull();
    });
    return main;
  }

  // A link the router follows, as the box and the results page make.
  function follow(href: string, state: unknown): void {
    const a = document.createElement("a");
    a.href = href;
    a.setAttribute("state", JSON.stringify(state));
    document.body.append(a);
    a.click();
    a.remove();
  }

  it("an astral character before the match: columns are code points", async () => {
    await mountAt("a\n𝑥𝑦 = héllo\n", 2, { codeJump: true, cp: 6, len: 5 });
    await vi.waitFor(() => {
      expect(texts("code-find-current")).toEqual(["héllo"]);
    });
  });

  it("a hit on the line already in the URL lands again", async () => {
    await mountAt("one two two\n", 1, { codeJump: true, cp: 5, len: 3 });
    await vi.waitFor(() => {
      expect(texts("code-find-current")).toEqual(["two"]);
    });
    const before = [...(registry.get("code-find-current") ?? [])][0];
    follow("/tok/src/tree/app/Main.hs#L1", { codeJump: true, cp: 1, len: 3 });
    await vi.waitFor(() => {
      expect(texts("code-find-current")).toEqual(["one"]);
    });
    expect([...(registry.get("code-find-current") ?? [])][0]).not.toBe(before);
  });

  it("a landing closes an open find bar", async () => {
    const main = await mountAt("one two\nthree\n", 2, null);
    const button = main.querySelector<HTMLButtonElement>(".code-find-button")!;
    button.click();
    await vi.waitFor(() => {
      expect(button.getAttribute("aria-expanded")).toBe("true");
    });
    follow("/tok/src/tree/app/Main.hs#L1", { codeJump: true, cp: 5, len: 3 });
    await vi.waitFor(() => {
      expect(texts("code-find-current")).toEqual(["two"]);
    });
    expect(button.getAttribute("aria-expanded")).toBe("false");
  });
});
