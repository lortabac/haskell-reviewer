import { readFileSync } from "node:fs";
import { join } from "node:path";
import { createRoot, createSignal } from "solid-js";
import { afterEach, describe, expect, it, vi } from "vitest";
import type { Indexing } from "../api/events";
import { defaultPrefs, type Prefs } from "../api/prefs";
import { changesFixture } from "../../test/changes";
import { cbor, stubFetch } from "../../test/fixtures";
import { mountAppAt, unmountApp } from "../../test/mount";
import { diffSession } from "../../test/sessions";
import {
  createGenerationState,
  type GenerationState,
} from "../events/generation";
import { sortTreePaths } from "../files/tree";
import { emptyUi, readUi, uiState } from "./uiState";
import { changesTexts } from "./words";

const entrySel = "section.change-entry";

const ready = () => cbor(changesFixture("semantic"));
const pending = cbor({ generation: 1, kind: "pending", ready: 12, total: 40 });

function open(
  url: string,
  answer: [number, unknown] = [200, ready()],
  opts: { browse?: boolean; indexing?: () => Indexing | undefined } = {},
) {
  const fetch = stubFetch({
    "/tok/api/changes": answer,
    "/tok/api/prefs": [200, defaultPrefs],
  });
  const root = mountAppAt(
    url,
    undefined,
    opts.indexing,
    null,
    opts.browse === true ? undefined : diffSession,
  );
  const main = root.querySelector("main");
  if (main === null) throw new Error("no main");
  return { root, main, fetch };
}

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

const entries = (main: HTMLElement) => [
  ...main.querySelectorAll<HTMLElement>("section.change-entry"),
];

// Open or not (D-408): the button in the section's heading says. Fails
// on a missing section or button.
const isOpen = (el: Element | null | undefined) => {
  const b = el?.querySelector(":scope > * > button[aria-expanded]");
  if (b == null) throw new Error("no section toggle");
  return b.getAttribute("aria-expanded") === "true";
};
// In a closed section (group, bundle): hidden.
const shownEntry = (e: Element) =>
  e.closest(".disclosure-panel[hidden]") === null;

const focusedTitle = () =>
  document.activeElement
    ?.closest("section.change-entry")
    ?.querySelector(".change-title")?.textContent;

async function loaded(main: HTMLElement) {
  await vi.waitFor(() => expect(entries(main).length).toBeGreaterThan(0));
}

afterEach(() => {
  unmountApp();
  vi.unstubAllGlobals();
});

describe("ChangesView", () => {
  it("browse mode: not in diff mode, no fetch", async () => {
    const { main, fetch } = open("/tok/changes", undefined, { browse: true });
    await vi.waitFor(() =>
      expect(main.textContent).toContain("Not in diff mode."),
    );
    expect(
      fetch.mock.calls.some((c) => (c[0] as string).includes("api/changes")),
    ).toBe(false);
  });

  it("groups, summary, heads with marks", async () => {
    const { main } = open("/tok/changes");
    await loaded(main);
    expect(main.querySelector("h1")?.textContent).toBe("Changes");
    expect(
      [...main.querySelectorAll("section.change-group > h2")].map(
        (h) => h.textContent,
      ),
    ).toEqual([
      "Signature changes (14)",
      "Added (18)",
      "Removed (3)",
      "Body changes (4)",
      "Docs changes (1)",
      "Moved or renamed only (2)",
      "Formatting only (2)",
    ]);
    const open_ = [...main.querySelectorAll("section.change-group")].map(
      isOpen,
    );
    expect(open_).toEqual([true, true, true, true, true, false, false]);
    expect(main.querySelector(".changes-summary")?.textContent).toMatch(
      "44 entries in 21 modules.",
    );
    const named = entries(main).find(
      (e) => e.querySelector(".change-title")?.textContent === "class Named",
    );
    expect(named).toBeDefined();
    const after = named!.querySelector(".change-row-after");
    expect(
      [...(after?.querySelectorAll("mark.head-mark") ?? [])].map(
        (m) => m.textContent,
      ),
    ).toEqual(["Show", "a", "=>"]);
    expect(named!.querySelector(".change-row-before")?.textContent).toBe(
      "−Before: class Named a where",
    );
    const inferred = main.querySelector<HTMLElement>(".change-inferred");
    expect(inferred?.dataset.tip).toBe("Paired by similarity: 87%");
    const tip = document.getElementById(
      inferred?.getAttribute("aria-describedby") ?? "",
    );
    expect(tip?.textContent).toBe("Paired by similarity: 87%");
  });

  it("pending, then ready on an indexing event", async () => {
    const [ix, setIx] = createSignal<Indexing>();
    const { main } = open("/tok/changes", [200, pending], { indexing: ix });
    await vi.waitFor(() =>
      expect(main.textContent).toContain("Loading changes… 12 of 40 modules"),
    );
    // No event yet: still pending.
    expect(entries(main)).toHaveLength(0);
    stubFetch({ "/tok/api/changes": [200, ready()] });
    setIx({ generation: 1, side: "head", total: 40, ready: 40, failed: 0 });
    await loaded(main);
  });

  it("a server error says so", async () => {
    const { main } = open("/tok/changes", [500, "cannot compute changes"]);
    await vi.waitFor(() =>
      expect(main.textContent).toContain(changesTexts.failed),
    );
  });

  it("j / k and n / p step entries; a closed group is skipped", async () => {
    const { main } = open("/tok/changes");
    await loaded(main);
    // No layout here: start from the first entry.
    entries(main)[0]!.focus();
    expect(focusedTitle()).toBe("class Named");
    press("j");
    expect(focusedTitle()).toBe("method area");
    press("k");
    expect(focusedTitle()).toBe("class Named");
    press("n");
    expect(focusedTitle()).toBe("method area");
    press("p");
    expect(focusedTitle()).toBe("class Named");
    // The last open entry (Moved and Formatting closed): then the lines
    // of Other changes (D-429), then no more.
    const visible = entries(main).filter(shownEntry);
    visible.at(-1)!.focus();
    const lines = [...main.querySelectorAll<HTMLElement>("li.change-other")];
    press("j");
    expect(document.activeElement).toBe(lines[0]);
    press("k");
    expect(document.activeElement).toBe(visible.at(-1));
    lines.at(-1)!.focus();
    press("j");
    expect(status()).toBe(changesTexts.noMore);
  });

  it("header: Changes current, sides off, ] says why, 4 has no diff", async () => {
    const { root, main } = open("/tok/changes");
    await loaded(main);
    const nav = root.querySelector('nav[aria-label="View"]')!;
    const cur = nav.querySelector('[aria-current="page"]');
    expect(cur?.textContent).toBe("Changes");
    expect(nav.textContent).toBe(
      "Docs (not available)Source (not available)ChangesDiff (not available)",
    );
    const sides = root.querySelectorAll('[data-slot="sides"] button');
    expect(sides).toHaveLength(2);
    press("b");
    expect(status()).toBe(changesTexts.bothSides);
    press("]", "BracketRight");
    expect(status()).toBe(changesTexts.notHere);
    press("4", "Digit4");
    expect(status()).toBe(changesTexts.pickEntry);
  });

  it("Copy location: the focused entry's main side", async () => {
    const writeText = vi.fn(() => Promise.resolve());
    vi.stubGlobal("navigator", { ...navigator, clipboard: { writeText } });
    const { root, main } = open("/tok/changes");
    await loaded(main);
    entries(main)[0]!.focus();
    root.querySelector<HTMLButtonElement>(".copy-location")!.click();
    await vi.waitFor(() =>
      expect(writeText).toHaveBeenCalledWith("sem/src/Class.hs:7"),
    );
  });

  it("a hash focuses its entry, opening its group", async () => {
    const { main } = open("/tok/changes#Fmt@val%3AfmtF");
    await loaded(main);
    await vi.waitFor(() => expect(focusedTitle()).toBe("fmtF"));
    const d = document.activeElement?.closest("section.change-group");
    expect(isOpen(d)).toBe(true);
  });

  it("each title is a permalink: Tab reaches it, a click focuses the entry", async () => {
    const { main } = open("/tok/changes");
    await loaded(main);
    const link = main.querySelector<HTMLAnchorElement>(
      "section.change-entry .change-title a",
    );
    expect(link?.getAttribute("href")).toBe("/tok/changes#Class@class%3ANamed");
    expect(link?.tabIndex).toBe(0);
    // Not "current": the hash differs.
    for (const a of main.querySelectorAll(".change-title a")) {
      expect(a.hasAttribute("aria-current")).toBe(false);
      expect(a.classList.contains("active")).toBe(false);
    }
    link!.click();
    await vi.waitFor(() => expect(focusedTitle()).toBe("class Named"));
    expect(window.location.hash).toBe("#Class@class%3ANamed");
  });

  it("a click on the entry the URL already names focuses it again", async () => {
    const { main } = open("/tok/changes#Fmt@val%3AfmtF");
    await loaded(main);
    await vi.waitFor(() => expect(focusedTitle()).toBe("fmtF"));
    main.querySelector<HTMLElement>("h1")!.focus();
    expect(focusedTitle()).toBeUndefined();
    const fmt = entries(main).find(
      (e) => e.querySelector(".change-title")?.textContent === "fmtF",
    );
    fmt!.querySelector<HTMLAnchorElement>(".change-title a")!.click();
    await vi.waitFor(() => expect(focusedTitle()).toBe("fmtF"));
    expect(window.location.hash).toBe("#Fmt@val%3AfmtF");
  });

  it("an unknown hash says so", async () => {
    const { main } = open("/tok/changes#Nope@val:x");
    await loaded(main);
    await vi.waitFor(() => expect(status()).toBe(changesTexts.notFound));
  });
});

describe("Changes item elsewhere (D-388)", () => {
  it("on Home in diff mode: live, and 3 goes to /changes", async () => {
    const { root } = open("/tok/");
    const link = await vi.waitFor(() => {
      const a = [...root.querySelectorAll('nav[aria-label="View"] a')].find(
        (x) => x.textContent === "Changes",
      );
      expect(a).toBeDefined();
      return a!;
    });
    expect(link.getAttribute("href")).toBe("/tok/changes");
    press("3", "Digit3");
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/changes"),
    );
  });

  it("browse mode: no Changes item, 3 says not in diff mode", async () => {
    const { root } = open("/tok/", undefined, { browse: true });
    await vi.waitFor(() =>
      expect(root.querySelector('nav[aria-label="View"]')).not.toBeNull(),
    );
    expect(
      root.querySelector('nav[aria-label="View"]')?.textContent,
    ).not.toContain("Changes");
    press("3", "Digit3");
    expect(status()).toBe("Not in diff mode.");
  });
});

// The semantic answer, changed by f.
function readyWith(f: (a: Record<string, unknown>) => void = () => {}) {
  const a = changesFixture("semantic");
  f(a);
  return cbor(a);
}

// A decl answer: bodyF's two lines, the second changed, with marks.
const bodyDecl = cbor({
  generation: 1,
  kind: "ready",
  ignoreWhitespace: false,
  base: {
    path: "sem/src/Body.hs",
    lines: [
      { kind: "code", line: 3, text: "bodyF :: Int -> Int", marks: [] },
      { kind: "code", line: 4, text: "bodyF x = x * 2", marks: [[15, 16]] },
    ],
  },
  head: {
    path: "sem/src/Body.hs",
    lines: [
      { kind: "code", line: 3, text: "bodyF :: Int -> Int", marks: [] },
      { kind: "code", line: 4, text: "bodyF x = x * 3", marks: [[15, 16]] },
    ],
  },
  diff: {
    kind: "lines",
    runs: [
      ["equal", 1],
      ["delete", 1],
      ["insert", 1],
    ],
  },
});

// Set by a test: the answer of api/diff-files, held until it resolves.
let diffFilesGate: Promise<unknown> | undefined;

// Like open, with a function for the routes stubFetch doesn't match.
function openWith(
  url: string,
  changes: Uint8Array | (() => Uint8Array),
  decl: (url: string) => [number, unknown] = () => [200, bodyDecl],
  generation?: GenerationState,
  state: unknown = null,
  prefs: Prefs = defaultPrefs,
) {
  const calls: string[] = [];
  const fetchMock = vi.fn((input: RequestInfo | URL): Promise<Response> => {
    const u =
      typeof input === "string"
        ? input
        : input instanceof URL
          ? input.pathname + input.search
          : input.url;
    calls.push(u);
    if (u === "/tok/api/diff-files" && diffFilesGate !== undefined) {
      return diffFilesGate.then(
        (b) =>
          new Response(JSON.stringify(b), {
            status: 200,
            headers: { "Content-Type": "application/json" },
          }),
      );
    }
    const [status, body] = u.startsWith("/tok/api/changes/decl?")
      ? decl(u)
      : u === "/tok/api/changes"
        ? [200, typeof changes === "function" ? changes() : changes]
        : u === "/tok/api/prefs"
          ? [200, defaultPrefs]
          : [404, "not found"];
    return Promise.resolve(
      body instanceof Uint8Array
        ? new Response(new Uint8Array(body), {
            status,
            headers: { "Content-Type": "application/cbor" },
          })
        : new Response(JSON.stringify(body), {
            status,
            headers: { "Content-Type": "application/json" },
          }),
    );
  });
  vi.stubGlobal("fetch", fetchMock);
  const root = mountAppAt(
    url,
    prefs,
    undefined,
    state,
    diffSession,
    generation,
  );
  const main = root.querySelector("main");
  if (main === null) throw new Error("no main");
  return { root, main, calls };
}

// config.toml has diff-follows-focus on (D-409).
const openOn = (
  url: string,
  changes: Uint8Array | (() => Uint8Array),
  decl?: (url: string) => [number, unknown],
  generation?: GenerationState,
  state: unknown = null,
) =>
  openWith(url, changes, decl, generation, state, {
    ...defaultPrefs,
    diffFollowsFocus: true,
  });

const entryOf = (main: HTMLElement, title: string) => {
  const e = entries(main).find(
    (x) => x.querySelector(".change-title")?.textContent === title,
  );
  if (e === undefined) throw new Error(`no entry ${title}`);
  return e;
};

describe("groups open at first (D-402)", () => {
  it("the reader's choice wins over the default", async () => {
    const { main } = openWith(
      "/tok/changes",
      readyWith(),
      undefined,
      undefined,
      uiState({ ...emptyUi, open: { signature: false, formatting: true } }),
    );
    await loaded(main);
    const open = (c: string) =>
      isOpen(main.querySelector(`section.change-group[data-change="${c}"]`));
    expect(open("signature")).toBe(false);
    expect(open("formatting")).toBe(true);
    expect(open("added")).toBe(true);
    expect(open("moved-or-renamed")).toBe(false);
  });
});

describe("Changes entries (D-389)", () => {
  it("s shows and hides the focused entry's diff, with marks", async () => {
    const { main, calls } = openWith("/tok/changes", readyWith());
    await loaded(main);
    main.querySelector<HTMLElement>("h1")!.focus();
    press("s");
    expect(status()).toBe(changesTexts.noEntry);
    const body = entryOf(main, "bodyF");
    body.focus();
    press("s");
    const toggle = body.querySelector<HTMLElement>(".change-diff-toggle")!;
    expect(toggle.getAttribute("aria-expanded")).toBe("true");
    await vi.waitFor(() =>
      expect(body.querySelectorAll("tr.dd-row")).toHaveLength(3),
    );
    expect(
      calls.some((c) =>
        c.startsWith(
          "/tok/api/changes/decl?side=head&module=Body&decl=val%3AbodyF&line=3",
        ),
      ),
    ).toBe(true);
    expect(
      [...body.querySelectorAll("mark.dd-mark")].map((m) => m.textContent),
    ).toEqual(["2", "3"]);
    expect(body.querySelector("caption")?.textContent).toBe("sem/src/Body.hs");
    const box = body.querySelector(".dd-box")!;
    expect(box.getAttribute("aria-label")).toBe("Diff of bodyF");
    expect(box.getAttribute("tabindex")).toBe("0");
    press("s");
    expect(toggle.getAttribute("aria-expanded")).toBe("false");
    expect(body.querySelector(".dd-box")).toBeNull();
  });

  it("a gone entry says reload; a long one links to the file diff, no fetch", async () => {
    const { main, calls } = openWith(
      "/tok/changes",
      readyWith((a) => {
        const es = a.entries as {
          head: { id: string; lines: number[] } | null;
        }[];
        const sig = es.find((e) => e.head?.id === "val:sigF");
        if (sig?.head) sig.head.lines = [1, 500];
      }),
      () => [404, { generation: 1, kind: "not-found", what: "entry" }],
    );
    await loaded(main);
    const body = entryOf(main, "bodyF");
    body.querySelector<HTMLElement>(".change-diff-toggle")!.click();
    await vi.waitFor(() =>
      expect(body.textContent).toContain(changesTexts.diffGone),
    );
    const sig = entryOf(main, "sigF");
    const before = calls.length;
    sig.querySelector<HTMLElement>(".change-diff-toggle")!.click();
    await vi.waitFor(() =>
      expect(sig.textContent).toContain("Too long to show here (500 lines)."),
    );
    expect(sig.querySelector(".dd-note a")?.getAttribute("href")).toBe(
      "/tok/diff/sem/src/Sig.hs#head-L1",
    );
    expect(calls.slice(before).some((c) => c.includes("changes/decl"))).toBe(
      false,
    );
  });

  it("Enter opens the source at the entry; Back focuses it again", async () => {
    const { main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    const body = entryOf(main, "bodyF");
    // The diff is open: Back keeps it.
    body.querySelector<HTMLElement>(".change-diff-toggle")!.click();
    body.focus();
    body.dispatchEvent(
      new KeyboardEvent("keydown", { key: "Enter", bubbles: true }),
    );
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/src/head/sem/src/Body.hs"),
    );
    expect(window.location.hash).toBe("#L3");
    window.history.back();
    await vi.waitFor(() => expect(focusedTitle()).toBe("bodyF"));
    const again = entryOf(main, "bodyF");
    expect(
      again.querySelector(".change-diff-toggle")?.getAttribute("aria-expanded"),
    ).toBe("true");
  });

  it("an old ?only=movements URL shows everything, and drops it (D-402)", async () => {
    const plain = openWith("/tok/changes", readyWith());
    await loaded(plain.main);
    const all = entries(plain.main).length;
    const summary = plain.main.querySelector(".changes-summary")?.textContent;
    unmountApp();
    const { main } = openWith(
      "/tok/changes?only=movements&x=1#Body@val%3AbodyF",
      readyWith(),
    );
    await loaded(main);
    await vi.waitFor(() => expect(focusedTitle()).toBe("bodyF"));
    expect(window.location.search).toBe("?x=1");
    expect(window.location.hash).toBe("#Body@val%3AbodyF");
    expect(entries(main)).toHaveLength(all);
    expect(main.querySelector(".changes-summary")?.textContent).toBe(summary);
    expect(main.textContent).not.toContain("Movements only");
  });

  it("Show as removed + added, then Pair again", async () => {
    const { main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    const body = entryOf(main, "newBody");
    body
      .querySelector<HTMLButtonElement>(
        `button.change-action:not(.change-diff-toggle)`,
      )!
      .click();
    await vi.waitFor(() => expect(status()).toBe(changesTexts.shownSplit));
    // Focus on the added half (a frame after the status); both halves in
    // their groups.
    await vi.waitFor(() => expect(focusedTitle()).toBe("newBody"));
    const added = document.activeElement!.closest("section.change-group");
    expect(added?.getAttribute("data-change")).toBe("added");
    const old = entryOf(main, "oldBody");
    expect(
      old.closest("section.change-group")?.getAttribute("data-change"),
    ).toBe("removed");
    expect(old.querySelector(".change-flag")?.textContent).toBe(
      "was paired with newBody",
    );
    const pair = [...old.querySelectorAll("button")].find(
      (b) => b.textContent === changesTexts.pairAgain,
    );
    pair!.click();
    await vi.waitFor(() => expect(status()).toBe(changesTexts.pairedAgain));
    await vi.waitFor(() =>
      expect(
        document
          .activeElement!.closest("section.change-group")
          ?.getAttribute("data-change"),
      ).toBe("body"),
    );
    expect(focusedTitle()).toBe("newBody");
    expect(
      entries(main).some(
        (e) => e.querySelector(".change-title")?.textContent === "oldBody",
      ),
    ).toBe(false);
  });

  it("a hash focuses once: focus moved away stays there", async () => {
    const { main } = openWith("/tok/changes#Fmt@val%3AfmtF", readyWith());
    await loaded(main);
    await vi.waitFor(() => expect(focusedTitle()).toBe("fmtF"));
    const h1 = main.querySelector<HTMLElement>("h1")!;
    h1.focus();
    // The list is drawn again (a split): the hash is not landed again.
    entryOf(main, "newBody")
      .querySelector<HTMLButtonElement>(
        "button.change-action:not(.change-diff-toggle)",
      )!
      .click();
    await vi.waitFor(() => expect(status()).toBe(changesTexts.shownSplit));
    await vi.waitFor(() => expect(focusedTitle()).toBe("newBody"));
    h1.focus();
    await new Promise((r) => requestAnimationFrame(r));
    await new Promise((r) => requestAnimationFrame(r));
    expect(document.activeElement).toBe(h1);
  });

  it("a hash landing never takes focus from the header", async () => {
    const [ix, setIx] = createSignal<Indexing>();
    let focuses = 0;
    const count = (ev: FocusEvent) => {
      if (ev.target instanceof Element && ev.target.matches(entrySel)) {
        focuses++;
      }
    };
    document.addEventListener("focusin", count);
    try {
      // Pending first: the hash waits for the list.
      const { root, main } = open(
        "/tok/changes#Fmt@val%3AfmtF",
        [200, pending],
        {
          indexing: ix,
        },
      );
      await vi.waitFor(() =>
        expect(main.textContent).toContain("Loading changes… 12 of 40 modules"),
      );
      const search = root.querySelector<HTMLElement>("header input");
      expect(search).not.toBeNull();
      search!.focus();
      // Now the list comes, while focus is in the header.
      stubFetch({ "/tok/api/changes": [200, ready()] });
      setIx({ generation: 1, side: "head", total: 40, ready: 40, failed: 0 });
      await loaded(main);
      await new Promise((r) => requestAnimationFrame(r));
      await new Promise((r) => requestAnimationFrame(r));
      expect(document.activeElement).toBe(search);
      expect(focuses).toBe(0);
    } finally {
      document.removeEventListener("focusin", count);
    }
  });

  it("Back focuses the entry that had focus when we left, not an old one", async () => {
    const { root, main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    // Leave from A by its Source link; Back focuses A.
    const a = entryOf(main, "bodyF");
    a.focus();
    a.querySelector<HTMLAnchorElement>("a.change-source")!.click();
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/src/head/sem/src/Body.hs"),
    );
    window.history.back();
    await vi.waitFor(() => expect(focusedTitle()).toBe("bodyF"));
    // Move to B, leave by the header (no click in the page), Back: B.
    const page = root.querySelector("main") as HTMLElement;
    entryOf(page, "fmtF").focus();
    expect(focusedTitle()).toBe("fmtF");
    // A link outside the page (as in the header): the router takes it.
    const logo = document.createElement("a");
    logo.href = "/tok/";
    root.querySelector("header")!.append(logo);
    logo.click();
    await vi.waitFor(() => expect(window.location.pathname).toBe("/tok/"));
    window.history.back();
    await vi.waitFor(() => expect(focusedTitle()).toBe("fmtF"));
  });

  it("Other changes: one line each, linking to the file diff", async () => {
    const { main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    const others = main.querySelector("section.changes-others")!;
    expect(others.querySelector("h2")?.textContent).toBe("Other changes (12)");
    const items = [...others.querySelectorAll("li")].map((l) => l.textContent);
    expect(items).toContain(
      "sem/src/Broken.hs: Not parsed on head: see the file diff",
    );
    expect(items).toContain("sem/src/Splice.hs: splice, line 7");
    expect(items).toContain(
      "flags:lib: Settings changed: 1 module, no declaration changed",
    );
    expect(items).toContain(" +added notes.txt");
    const splice = [...others.querySelectorAll("a")].find(
      (a) => a.textContent === "splice, line 7",
    );
    expect(splice?.getAttribute("href")).toBe(
      "/tok/diff/sem/src/Splice.hs#head-L7",
    );
    const settings = [...others.querySelectorAll("li")].find((l) =>
      l.textContent?.startsWith("flags:lib"),
    );
    expect(settings?.querySelector("a")).toBeNull();
    // File tree order of the paths, settings last (D-422).
    const lines = [...others.querySelectorAll("li")];
    expect(lines.at(-1)).toBe(settings);
    const paths = lines.flatMap((l) => {
      const p = l.querySelector(".change-other-path")?.textContent;
      return p == null ? [] : [p];
    });
    expect(paths).toEqual(sortTreePaths(paths));
  });

  it("diff-files arriving re-sorts Other changes, groups stay mounted", async () => {
    let release!: (b: unknown) => void;
    diffFilesGate = new Promise((r) => (release = r));
    try {
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      const paths = () =>
        [...main.querySelectorAll("a.change-other-path")].map(
          (a) => a.textContent,
        );
      expect(paths().at(-1)).not.toBe("sem/src/Broken.hs");
      const e = entryOf(main, "sigF");
      e.focus();
      const group = e.closest("section.change-group, section");
      expect(document.activeElement).toBe(e);
      const end = { label: "x", commit: null };
      release({
        generation: 1,
        base: end,
        head: end,
        files: [
          {
            path: "zzz.txt",
            oldPath: "sem/src/Broken.hs",
            status: "renamed",
            similarity: 90,
            note: null,
          },
        ],
        outside: null,
        renameLimitHit: false,
        truncated: false,
      });
      // Broken.hs now sits at zzz.txt's place: after the files.
      await vi.waitFor(() => expect(paths().at(-1)).toBe("sem/src/Broken.hs"));
      expect(entryOf(main, "sigF")).toBe(e);
      expect(e.isConnected).toBe(true);
      expect(group?.isConnected).toBe(true);
      expect(document.activeElement).toBe(e);
    } finally {
      diffFilesGate = undefined;
    }
  });

  describe("1, 2, 4 and y on an entry (T10)", () => {
    const nav = (root: HTMLElement) =>
      root.querySelector('nav[aria-label="View"]')!;
    // The items, in their groups (D-419).
    const item = (root: HTMLElement, label: string) =>
      [...nav(root).querySelectorAll(".view-group > *")].find((c) =>
        c.textContent?.startsWith(label),
      );

    it("1 goes to the focused entry's docs", async () => {
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      entryOf(main, "sigF").focus();
      press("1", "Digit1");
      await vi.waitFor(() =>
        expect(window.location.pathname + window.location.hash).toBe(
          "/tok/docs/head/Sig#val%3AsigF",
        ),
      );
    });

    it("2 and 4: the first line, on the main side", async () => {
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      entryOf(main, "sigF").focus();
      press("2", "Digit2");
      await vi.waitFor(() =>
        expect(window.location.pathname + window.location.hash).toBe(
          "/tok/src/head/sem/src/Sig.hs#L3",
        ),
      );
    });

    it("4: a removed entry goes to base", async () => {
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      entryOf(main, "removedT").focus();
      press("4", "Digit4");
      await vi.waitFor(() =>
        expect(window.location.pathname + window.location.hash).toBe(
          "/tok/diff/sem/src/Removed.hs#base-L6",
        ),
      );
    });

    it("no entry, not come from a file: words", async () => {
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      for (const k of ["1", "2", "4"]) {
        press(k, `Digit${k}`);
        expect(status()?.trim()).toBe(changesTexts.pickEntry);
      }
      press("y");
      expect(status()?.trim()).toBe(changesTexts.noEntry);
      expect(window.location.pathname).toBe("/tok/changes");
    });

    it("the header follows the focused entry, and keeps it with focus in the header", async () => {
      const { root, main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      expect(item(root, "Docs")?.tagName).toBe("SPAN");
      entryOf(main, "sigF").focus();
      await vi.waitFor(() => expect(item(root, "Docs")?.tagName).toBe("A"));
      expect(item(root, "Docs")?.getAttribute("href")).toBe(
        "/tok/docs/head/Sig#val%3AsigF",
      );
      expect(item(root, "Source")?.getAttribute("href")).toBe(
        "/tok/src/head/sem/src/Sig.hs#L3",
      );
      // Focus in the header: the entry still counts.
      (item(root, "Docs") as HTMLElement).focus();
      await Promise.resolve();
      expect(item(root, "Docs")?.tagName).toBe("A");
      // Focus nowhere: the last entry still (D-428).
      (document.activeElement as HTMLElement).blur();
      await Promise.resolve();
      expect(item(root, "Docs")?.tagName).toBe("A");
    });

    const from = (hash: string) =>
      uiState({
        ...emptyUi,
        from: {
          hash,
          source: { href: "/src/head/x.cabal#L7" },
          diff: { href: "/diff/x.cabal#head-L7" },
        },
      });
    const at = () => window.location.pathname + window.location.hash;

    it("no entry: back to where 3 came from (D-428)", async () => {
      const { root, main } = openWith(
        "/tok/changes",
        readyWith(),
        undefined,
        undefined,
        from(""),
      );
      await loaded(main);
      expect(item(root, "Docs")?.tagName).toBe("SPAN");
      expect(item(root, "Diff")?.getAttribute("href")).toBe(
        "/tok/diff/x.cabal#head-L7",
      );
      press("1", "Digit1");
      expect(status()?.trim()).toBe("No docs where you came from.");
      press("4", "Digit4");
      await vi.waitFor(() => expect(at()).toBe("/tok/diff/x.cabal#head-L7"));
    });

    it("a line of Other changes: 1, 2, 4, s, y; a hash lands on it", async () => {
      const { root, main } = openWith(
        "/tok/changes#file:sem%2Fsrc%2FSplice.hs",
        readyWith(),
      );
      await loaded(main);
      const line = (path: string) =>
        main.querySelector<HTMLElement>(`li.change-other[data-path="${path}"]`);
      await vi.waitFor(() =>
        expect(document.activeElement).toBe(line("sem/src/Splice.hs")),
      );
      const href = (v: string) => item(root, v)?.getAttribute("href");
      expect(href("Diff")).toBe("/tok/diff/sem/src/Splice.hs#head-L7");
      expect(href("Source")).toBe("/tok/src/head/sem/src/Splice.hs#L7");
      expect(href("Docs")).toBe("/tok/docs/head/Splice");
      press("s");
      expect(status()?.trim()).toBe(changesTexts.noLineDiff);
      line("notes.txt")!.focus();
      expect(href("Diff")).toBe("/tok/diff/notes.txt");
      press("1", "Digit1");
      expect(status()?.trim()).toBe("No docs for this line.");
      // A settings line has no file.
      [...main.querySelectorAll<HTMLElement>("li.change-other")]
        .at(-1)!
        .focus();
      press("4", "Digit4");
      expect(status()?.trim()).toBe("No diff for this line.");
      line("notes.txt")!.focus();
      press("Enter", "Enter");
      await vi.waitFor(() => expect(at()).toBe("/tok/diff/notes.txt"));
    });

    it("the entry 3 landed on: where 3 came from; another: its own", async () => {
      const { root, main } = openWith(
        "/tok/changes",
        readyWith(),
        undefined,
        undefined,
        from("#Sig@val%3AsigF"),
      );
      await loaded(main);
      const diff = () => item(root, "Diff")?.getAttribute("href");
      entryOf(main, "sigF").focus();
      expect(diff()).toBe("/tok/diff/x.cabal#head-L7");
      // Not there: the entry's.
      expect(item(root, "Docs")?.getAttribute("href")).toBe(
        "/tok/docs/head/Sig#val%3AsigF",
      );
      entryOf(main, "removedT").focus();
      expect(diff()).toBe("/tok/diff/sem/src/Removed.hs#base-L6");
      entryOf(main, "sigF").focus();
      expect(diff()).toBe("/tok/diff/x.cabal#head-L7");
    });

    it("the actions row: Docs, Source, Diff links and Copy", async () => {
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      const a = entryOf(main, "removedT");
      const hrefs = [...a.querySelectorAll(".change-actions a")].map((l) =>
        l.getAttribute("href"),
      );
      expect(hrefs).toEqual([
        "/tok/docs/base/Removed#val%3AremovedT",
        "/tok/src/base/sem/src/Removed.hs#L6",
        "/tok/diff/sem/src/Removed.hs#base-L6",
      ]);
      expect(
        a
          .querySelector(".change-actions .copy-button")
          ?.getAttribute("aria-label"),
      ).toBe("Copy Removed.removedT");
    });

    it("y copies the qualified name; an instance, its title", async () => {
      const writeText = vi.fn(() => Promise.resolve());
      vi.stubGlobal("navigator", { ...navigator, clipboard: { writeText } });
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      entryOf(main, "sigF").focus();
      press("y");
      await vi.waitFor(() =>
        expect(writeText).toHaveBeenCalledWith("Sig.sigF"),
      );
      entryOf(main, "instance Eq TS").focus();
      press("y");
      await vi.waitFor(() =>
        expect(writeText).toHaveBeenCalledWith("instance Eq TS"),
      );
    });

    it("the Copy button's name is the text it copies", async () => {
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      const label = (t: string) =>
        entryOf(main, t)
          .querySelector(".change-actions .copy-button")
          ?.getAttribute("aria-label");
      expect(label("instance Eq TS")).toBe("Copy instance Eq TS");
      expect(label("sigF")).toBe("Copy Sig.sigF");
    });

    it("the Copy button copies the same", async () => {
      const writeText = vi.fn(() => Promise.resolve());
      vi.stubGlobal("navigator", { ...navigator, clipboard: { writeText } });
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      entryOf(main, "sigF")
        .querySelector<HTMLButtonElement>(".change-actions .copy-button")!
        .click();
      await vi.waitFor(() =>
        expect(writeText).toHaveBeenCalledWith("Sig.sigF"),
      );
    });

    it("Back after 1 focuses the entry again", async () => {
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      entryOf(main, "sigF").focus();
      press("1", "Digit1");
      await vi.waitFor(() =>
        expect(window.location.pathname).toBe("/tok/docs/head/Sig"),
      );
      window.history.back();
      await vi.waitFor(() => expect(focusedTitle()).toBe("sigF"));
    });
  });
});

describe("Affected (not modified) (D-393)", () => {
  const affectedUrl = "/tok/api/changes/affected";
  // fixtures/repos/semantic-affected.api.json: the semantic repo's
  // answer, written by the Haskell tests.
  const semanticAffected = (): Record<string, unknown> =>
    JSON.parse(
      readFileSync(
        join(
          import.meta.dirname,
          "../../../fixtures/repos/semantic-affected.api.json",
        ),
        "utf-8",
      ),
    ) as Record<string, unknown>;

  type Answer = [number, unknown] | "never";

  function openAffected(
    url: string,
    affected: () => Answer,
    opts: {
      changes?: () => Uint8Array;
      indexing?: () => Indexing | undefined;
      generation?: GenerationState;
    } = {},
  ) {
    const calls: string[] = [];
    const fetchMock = vi.fn((input: RequestInfo | URL): Promise<Response> => {
      const u =
        typeof input === "string"
          ? input
          : input instanceof URL
            ? input.pathname + input.search
            : input.url;
      calls.push(u);
      const a: Answer =
        u === affectedUrl
          ? affected()
          : u === "/tok/api/changes"
            ? [200, (opts.changes ?? (() => readyWith()))()]
            : u === "/tok/api/prefs"
              ? [200, defaultPrefs]
              : [404, "not found"];
      if (a === "never") return new Promise<Response>(() => {});
      const [status, body] = a;
      return Promise.resolve(
        body instanceof Uint8Array
          ? new Response(new Uint8Array(body), {
              status,
              headers: { "Content-Type": "application/cbor" },
            })
          : new Response(JSON.stringify(body), {
              status,
              headers: { "Content-Type": "application/json" },
            }),
      );
    });
    vi.stubGlobal("fetch", fetchMock);
    const root = mountAppAt(
      url,
      undefined,
      opts.indexing,
      null,
      diffSession,
      opts.generation,
    );
    const main = root.querySelector("main");
    if (main === null) throw new Error("no main");
    const asked = () => calls.filter((c) => c === affectedUrl).length;
    return { root, main, asked };
  }

  const section = (main: HTMLElement) =>
    main.querySelector<HTMLElement>("section.changes-affected");

  // Open or close it: a click on its button.
  const toggle = (main: HTMLElement, open = true) => {
    const d = section(main)!;
    if (isOpen(d) !== open)
      d.querySelector<HTMLElement>(":scope > h2 > button")!.click();
  };

  const users = (main: HTMLElement) => [
    ...(section(main)?.querySelectorAll("li.affected-user") ?? []),
  ];

  const userOf = (main: HTMLElement, title: string) => {
    const u = users(main).find(
      (x) => x.querySelector(".affected-title")?.textContent === title,
    );
    if (u === undefined) throw new Error(`no user ${title}`);
    return u;
  };

  it("last, closed, no fetch; one fetch on open; the users", async () => {
    const { main, asked } = openAffected("/tok/changes", () => [
      200,
      semanticAffected(),
    ]);
    await loaded(main);
    const d = section(main)!;
    expect(isOpen(d)).toBe(false);
    // Last on the page, after Other changes.
    expect(main.querySelector(".changes")?.lastElementChild).toBe(d);
    // The pill is in the heading's button (D-408).
    expect(d.querySelector("h2")?.textContent).toBe(
      "Affected (not modified) heuristic",
    );
    await new Promise((r) => setTimeout(r, 0));
    expect(asked()).toBe(0);
    toggle(main);
    await vi.waitFor(() => expect(users(main)).toHaveLength(5));
    expect(asked()).toBe(1);
    expect(d.querySelector(".changes-affected-summary")?.textContent).toBe(
      "5 declarations use a changed one.",
    );
    expect(d.querySelector(".refs-partial")).toBeNull();
    expect(d.querySelector(".change-module h3")?.textContent).toBe(
      "Callers sem/src/Callers.hs",
    );
    expect(
      users(main).map((u) => u.querySelector(".affected-uses")?.textContent),
    ).toEqual([
      "uses sigF (signature changed)",
      "uses removedT (removed)",
      "uses oldName (renamed to newName)",
      "uses movedF (moved to MoveTo)",
      "uses area (signature changed)",
    ]);
    // No guess here.
    expect(d.querySelector(".affected-user .change-flag")).toBeNull();
    // Closed and open again: no new fetch (complete).
    toggle(main, false);
    toggle(main);
    await new Promise((r) => setTimeout(r, 0));
    expect(asked()).toBe(1);
  });

  it("the heuristic label and its tip", async () => {
    const { main } = openAffected("/tok/changes", () => "never");
    await loaded(main);
    const button = section(main)!.querySelector<HTMLElement>("h2 > button")!;
    const pill = button.querySelector<HTMLElement>(".changes-heuristic")!;
    expect(pill.textContent).toBe("heuristic");
    const tip = "Found by name, without a build: may miss or add some users.";
    // On the button: hover and keyboard focus show it.
    expect(button.dataset.tip).toBe(tip);
    const why = document.getElementById(
      button.getAttribute("aria-describedby") ?? "",
    );
    expect(why?.textContent).toBe(tip);
  });

  it("links: docs, source at the first use, the entry", async () => {
    const { main } = openAffected("/tok/changes", () => [
      200,
      semanticAffected(),
    ]);
    await loaded(main);
    toggle(main);
    await vi.waitFor(() => expect(users(main)).toHaveLength(5));
    const sig = userOf(main, "useSig");
    expect(sig.querySelector(".affected-title")?.getAttribute("href")).toBe(
      "/tok/docs/head/Callers#val%3AuseSig",
    );
    expect(sig.querySelector(".affected-source")?.getAttribute("href")).toBe(
      "/tok/src/head/sem/src/Callers.hs#L10",
    );
    // A base user: base's docs and source.
    const removed = userOf(main, "useRemoved");
    expect(
      removed.querySelector(".affected-source")?.getAttribute("href"),
    ).toBe("/tok/src/base/sem/src/Callers.hs#L13");
    expect(removed.querySelector(".affected-title")?.getAttribute("href")).toBe(
      "/tok/docs/base/Callers#val%3AuseRemoved",
    );
    const renamed = userOf(main, "useRenamed").querySelector<HTMLAnchorElement>(
      ".affected-uses a",
    )!;
    expect(renamed.getAttribute("href")).toBe(
      "/tok/changes#Rename@val%3AnewName",
    );
    const use = sig.querySelector<HTMLAnchorElement>(".affected-uses a")!;
    expect(use.getAttribute("href")).toBe("/tok/changes#Sig@val%3AsigF");
    use.click();
    await vi.waitFor(() => expect(focusedTitle()).toBe("sigF"));
    expect(window.location.hash).toBe("#Sig@val%3AsigF");
    // The same link again: focus goes back to the entry.
    use.focus();
    use.click();
    await vi.waitFor(() => expect(focusedTitle()).toBe("sigF"));
  });

  it("states: loading, failed, none, over the cap, a guess", async () => {
    const one = (semanticAffected().users as unknown[])[0] as Record<
      string,
      unknown
    >;
    let answer: Answer = "never";
    const { main } = openAffected("/tok/changes", () => answer);
    await loaded(main);
    toggle(main);
    await vi.waitFor(() =>
      expect(
        section(main)!.querySelector(
          ".changes-affected > .disclosure-panel > p",
        )?.textContent,
      ).toBe("Finding users…"),
    );
    unmountApp();
    answer = [500, "cannot find affected"];
    const failed = openAffected("/tok/changes", () => answer).main;
    await loaded(failed);
    toggle(failed);
    await vi.waitFor(() =>
      expect(section(failed)!.textContent).toContain(
        "Couldn't find the users.",
      ),
    );
    unmountApp();
    answer = [
      200,
      { generation: 1, kind: "ready", partial: false, total: 0, users: [] },
    ];
    const none = openAffected("/tok/changes", () => answer).main;
    await loaded(none);
    toggle(none);
    await vi.waitFor(() =>
      expect(section(none)!.textContent).toContain(
        "No unchanged declaration uses a changed one.",
      ),
    );
    unmountApp();
    answer = [
      200,
      {
        generation: 1,
        kind: "ready",
        partial: false,
        total: 1067,
        users: [{ ...one, guess: true }],
      },
    ];
    const capped = openAffected("/tok/changes", () => answer).main;
    await loaded(capped);
    toggle(capped);
    await vi.waitFor(() =>
      expect(
        section(capped)!.querySelector(".changes-affected-summary")
          ?.textContent,
      ).toBe("Showing 1 of 1,067."),
    );
    expect(
      section(capped)!.querySelector(".affected-user .change-flag")
        ?.textContent,
    ).toBe("guess");
  });

  it("partial: asks again on either side's events, stops once complete", async () => {
    const [ix, setIx] = createSignal<Indexing>();
    const partial = { ...semanticAffected(), partial: true };
    let answer: Answer = [200, partial];
    const now = vi.spyOn(Date, "now");
    let t = 100_000;
    now.mockImplementation(() => t);
    const { main, asked } = openAffected("/tok/changes", () => answer, {
      indexing: ix,
    });
    await loaded(main);
    toggle(main);
    await vi.waitFor(() =>
      expect(section(main)!.querySelector(".refs-partial")?.textContent).toBe(
        "partial Still indexing: more may show up.",
      ),
    );
    expect(asked()).toBe(1);
    t += 2000;
    setIx({ generation: 1, side: "base", total: 40, ready: 20, failed: 0 });
    await vi.waitFor(() => expect(asked()).toBe(2));
    t += 2000;
    answer = [200, semanticAffected()];
    setIx({ generation: 1, side: "head", total: 40, ready: 20, failed: 0 });
    await vi.waitFor(() => expect(asked()).toBe(3));
    await vi.waitFor(() =>
      expect(section(main)!.querySelector(".refs-partial")).toBeNull(),
    );
    t += 2000;
    setIx({ generation: 1, side: "head", total: 40, ready: 30, failed: 0 });
    setIx({ generation: 1, side: "base", total: 40, ready: 40, failed: 0 });
    await new Promise((r) => setTimeout(r, 0));
    expect(asked()).toBe(3);
  });

  it("closed while partial: no more asking", async () => {
    const [ix, setIx] = createSignal<Indexing>();
    const now = vi.spyOn(Date, "now");
    let t = 100_000;
    now.mockImplementation(() => t);
    const { main, asked } = openAffected(
      "/tok/changes",
      () => [200, { ...semanticAffected(), partial: true }],
      { indexing: ix },
    );
    await loaded(main);
    toggle(main);
    await vi.waitFor(() => expect(users(main)).toHaveLength(5));
    toggle(main, false);
    t += 2000;
    setIx({ generation: 1, side: "head", total: 40, ready: 20, failed: 0 });
    await new Promise((r) => setTimeout(r, 0));
    expect(asked()).toBe(1);
    // Open again: asks now.
    toggle(main);
    await vi.waitFor(() => expect(asked()).toBe(2));
  });

  it("hidden when no entry can have users", async () => {
    const { main } = openAffected("/tok/changes", () => [200, {}], {
      changes: () =>
        readyWith((a) => {
          a.entries = (
            a.entries as { change: string; moved: boolean; renamed: boolean }[]
          ).filter((e) => e.change === "body" && !e.moved && !e.renamed);
        }),
    });
    await loaded(main);
    expect(section(main)).toBeNull();
  });

  it("it is no j / k stop", async () => {
    const { main } = openAffected("/tok/changes", () => [
      200,
      semanticAffected(),
    ]);
    await loaded(main);
    toggle(main);
    await vi.waitFor(() => expect(users(main)).toHaveLength(5));
    // The last stop: Other changes' last line (D-429).
    [...main.querySelectorAll<HTMLElement>("li.change-other")].at(-1)!.focus();
    press("j");
    expect(status()).toBe(changesTexts.noMore);
  });

  it("Back opens it again and asks again", async () => {
    const { main, asked } = openAffected("/tok/changes", () => [
      200,
      semanticAffected(),
    ]);
    await loaded(main);
    toggle(main);
    await vi.waitFor(() => expect(users(main)).toHaveLength(5));
    userOf(main, "useSig")
      .querySelector<HTMLAnchorElement>(".affected-source")!
      .click();
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/src/head/sem/src/Callers.hs"),
    );
    window.history.back();
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/changes"),
    );
    const page = document.querySelector("main") as HTMLElement;
    await vi.waitFor(() => expect(users(page)).toHaveLength(5));
    expect(isOpen(section(page))).toBe(true);
    expect(asked()).toBe(2);
  });

  const userKey = (main: HTMLElement, title: string) =>
    (userOf(main, title) as HTMLElement).dataset.key;

  it.each([".affected-title", ".affected-source"])(
    "Back from a user's %s link focuses that user (D-403)",
    async (link) => {
      const { main } = openAffected("/tok/changes", () => [
        200,
        semanticAffected(),
      ]);
      await loaded(main);
      // An entry had focus before: the user wins.
      entryOf(main, "bodyF").focus();
      toggle(main);
      await vi.waitFor(() => expect(users(main)).toHaveLength(5));
      const key = userKey(main, "useSig");
      expect(key).toBeDefined();
      // A click focuses the link (or, in WebKit, the row).
      const a = userOf(main, "useSig").querySelector<HTMLAnchorElement>(link)!;
      a.focus();
      a.click();
      await vi.waitFor(() =>
        expect(window.location.pathname).not.toBe("/tok/changes"),
      );
      window.history.back();
      await vi.waitFor(() =>
        expect(window.location.pathname).toBe("/tok/changes"),
      );
      await vi.waitFor(() =>
        expect(
          (document.activeElement as HTMLElement | null)?.dataset.key,
        ).toBe(key),
      );
      expect(document.activeElement?.matches("li.affected-user")).toBe(true);
      // Once: the ui forgets it.
      expect(readUi(window.history.state)?.user).toBeUndefined();
    },
  );

  it("Back to a user: waits for its row; not with focus in the header", async () => {
    const [ix, setIx] = createSignal<Indexing>();
    const now = vi.spyOn(Date, "now");
    let t = 100_000;
    now.mockImplementation(() => t);
    let answer = semanticAffected();
    const { main, asked } = openAffected("/tok/changes", () => [200, answer], {
      indexing: ix,
    });
    await loaded(main);
    toggle(main);
    await vi.waitFor(() => expect(users(main)).toHaveLength(5));
    userOf(main, "useSig")
      .querySelector<HTMLAnchorElement>(".affected-title")!
      .click();
    await vi.waitFor(() =>
      expect(window.location.pathname).not.toBe("/tok/changes"),
    );
    // Back: a partial answer without the user.
    const full = semanticAffected();
    answer = {
      ...full,
      partial: true,
      users: (full.users as { id: string }[]).filter(
        (u) => u.id !== "val:useSig",
      ),
    };
    window.history.back();
    const page = () => document.querySelector("main") as HTMLElement;
    await vi.waitFor(() => expect(users(page())).toHaveLength(4));
    await new Promise((r) => setTimeout(r, 50));
    expect(document.activeElement?.matches("li.affected-user")).toBe(false);
    expect(readUi(window.history.state)?.user).toBeDefined();
    // Focus goes to the header; then the user shows: focus stays.
    const head = document.querySelector<HTMLElement>("header button")!;
    head.focus();
    answer = full;
    t += 2000;
    setIx({ generation: 1, side: "base", total: 40, ready: 20, failed: 0 });
    await vi.waitFor(() => expect(users(page())).toHaveLength(5));
    await vi.waitFor(() =>
      expect(readUi(window.history.state)?.user).toBeUndefined(),
    );
    expect(document.activeElement).toBe(head);
    expect(asked()).toBeGreaterThanOrEqual(3);
  });

  it("a reload keeps the ui: Affected open, a diff open, a split pair", async () => {
    const gen = createRoot(() => createGenerationState());
    let g = 1;
    const { main, asked } = openAffected(
      "/tok/changes",
      () => [200, { ...semanticAffected(), generation: g }],
      {
        changes: () => readyWith((a) => (a.generation = g)),
        generation: gen,
      },
    );
    await loaded(main);
    toggle(main);
    await vi.waitFor(() => expect(users(main)).toHaveLength(5));
    expect(asked()).toBe(1);
    entryOf(main, "bodyF")
      .querySelector<HTMLButtonElement>(".change-diff-toggle")!
      .click();
    entryOf(main, "newBody")
      .querySelector<HTMLButtonElement>(
        "button.change-action:not(.change-diff-toggle)",
      )!
      .click();
    await vi.waitFor(() => expect(entryOf(main, "oldBody")).toBeDefined());
    const old = main.querySelector(".changes");
    g = 2;
    gen.seen(2);
    await vi.waitFor(() => expect(asked()).toBe(2));
    const page = document.querySelector("main") as HTMLElement;
    // A new page, with the same ui.
    await vi.waitFor(() => expect(users(page)).toHaveLength(5));
    expect(page.querySelector(".changes")).not.toBe(old);
    expect(isOpen(section(page))).toBe(true);
    expect(
      entryOf(page, "bodyF")
        .querySelector(".change-diff-toggle")
        ?.getAttribute("aria-expanded"),
    ).toBe("true");
    expect(
      entryOf(page, "oldBody")
        .closest("section.change-group")
        ?.getAttribute("data-change"),
    ).toBe("removed");
  });

  it("a split pair: no new fetch, same section", async () => {
    const { main, asked } = openAffected("/tok/changes", () => [
      200,
      semanticAffected(),
    ]);
    await loaded(main);
    toggle(main);
    await vi.waitFor(() => expect(users(main)).toHaveLength(5));
    const before = section(main);
    const link = users(main)[0]!.querySelector("a")!;
    entryOf(main, "newBody")
      .querySelector<HTMLButtonElement>(
        "button.change-action:not(.change-diff-toggle)",
      )!
      .click();
    await vi.waitFor(() => expect(status()).toBe(changesTexts.shownSplit));
    expect(section(main)).toBe(before);
    expect(users(main)[0]!.querySelector("a")).toBe(link);
    expect(isOpen(section(main))).toBe(true);
    expect(asked()).toBe(1);
  });

  it("a new partial answer keeps the rows and the focus in them", async () => {
    const [ix, setIx] = createSignal<Indexing>();
    const now = vi.spyOn(Date, "now");
    let t = 100_000;
    now.mockImplementation(() => t);
    const { main, asked } = openAffected(
      "/tok/changes",
      () => [200, { ...semanticAffected(), partial: true }],
      { indexing: ix },
    );
    await loaded(main);
    toggle(main);
    await vi.waitFor(() => expect(users(main)).toHaveLength(5));
    const link = userOf(main, "useMoved").querySelector<HTMLAnchorElement>(
      ".affected-uses a",
    )!;
    link.focus();
    expect(document.activeElement).toBe(link);
    t += 2000;
    setIx({ generation: 1, side: "base", total: 40, ready: 20, failed: 0 });
    await vi.waitFor(() => expect(asked()).toBe(2));
    await new Promise((r) => setTimeout(r, 0));
    expect(document.activeElement).toBe(link);
    expect(link.isConnected).toBe(true);
  });
});

describe("Diff follows focus (D-404)", () => {
  const shownIn = (e: HTMLElement) =>
    e.querySelector(".change-diff-toggle")?.getAttribute("aria-expanded") ===
    "true";
  const visible = (main: HTMLElement) => entries(main).filter(shownEntry);
  // The first n entries in a row that have a diff (D-418: some don't).
  const withDiffs = (main: HTMLElement, n: number) => {
    const vs = visible(main);
    const has = (e: HTMLElement) =>
      e.querySelector(":scope > .change-actions > .change-diff-toggle") !==
      null;
    const at = vs.findIndex(
      (_, i) => i + n <= vs.length && vs.slice(i, i + n).every(has),
    );
    return vs.slice(at, at + n);
  };
  const decls = (calls: string[]) =>
    calls.filter((c) => c.startsWith("/tok/api/changes/decl?"));
  const expandedNow = () => readUi(window.history.state)?.expanded ?? [];
  const later = (ms: number) => new Promise((r) => setTimeout(r, ms));

  it("j opens the entry's diff after a moment and closes the last one", async () => {
    const { main } = openOn("/tok/changes", readyWith());
    await loaded(main);
    const [a, b, c] = withDiffs(main, 3);
    a!.focus();
    press("j");
    expect(document.activeElement).toBe(b);
    // Not at once: a held j opens only where it stops.
    expect(shownIn(b!)).toBe(false);
    await vi.waitFor(() =>
      expect(b!.querySelector(".decl-diff")).not.toBeNull(),
    );
    expect(shownIn(b!)).toBe(true);
    press("j");
    expect(document.activeElement).toBe(c);
    // The last one closes before the scroll.
    expect(shownIn(b!)).toBe(false);
    expect(b!.querySelector(".decl-diff")).toBeNull();
    await vi.waitFor(() => expect(shownIn(c!)).toBe(true));
    // Not the reader's own: not saved.
    expect(expandedNow()).toEqual([]);
  });

  it("a diff opened with s stays when j moves on", async () => {
    const { main } = openOn("/tok/changes", readyWith());
    await loaded(main);
    const [a, b] = withDiffs(main, 2);
    a!.focus();
    press("s");
    expect(shownIn(a!)).toBe(true);
    press("j");
    await vi.waitFor(() => expect(shownIn(b!)).toBe(true));
    expect(shownIn(a!)).toBe(true);
    press("k");
    expect(shownIn(b!)).toBe(false);
    expect(shownIn(a!)).toBe(true);
    expect(expandedNow()).toEqual([a!.dataset.key]);
  });

  it("s on a followed diff hides it; s again keeps it open", async () => {
    const { main } = openOn("/tok/changes", readyWith());
    await loaded(main);
    const [a, b, c] = withDiffs(main, 3);
    a!.focus();
    press("j");
    await vi.waitFor(() => expect(shownIn(b!)).toBe(true));
    press("s");
    expect(shownIn(b!)).toBe(false);
    expect(expandedNow()).toEqual([]);
    await later(200);
    expect(shownIn(b!)).toBe(false);
    press("s");
    expect(shownIn(b!)).toBe(true);
    expect(expandedNow()).toEqual([b!.dataset.key]);
    press("j");
    await vi.waitFor(() => expect(shownIn(c!)).toBe(true));
    expect(shownIn(b!)).toBe(true);
  });

  it("s before the diff opens makes it the reader's own", async () => {
    const { main } = openOn("/tok/changes", readyWith());
    await loaded(main);
    const [a, b] = withDiffs(main, 2);
    a!.focus();
    press("j");
    press("s");
    expect(shownIn(b!)).toBe(true);
    await later(200);
    press("s");
    // Hidden, and the timer doesn't bring it back.
    expect(shownIn(b!)).toBe(false);
    await later(200);
    expect(shownIn(b!)).toBe(false);
  });

  it("off by default: j and a hash landing open no diff, fetch no decl", async () => {
    const { main, calls } = openWith("/tok/changes", readyWith());
    await loaded(main);
    const [a, b] = withDiffs(main, 2);
    a!.focus();
    press("j");
    expect(document.activeElement).toBe(b);
    await later(300);
    expect(shownIn(b!)).toBe(false);
    unmountApp();
    const second = openWith("/tok/changes#Body@val%3AbodyF", readyWith());
    await loaded(second.main);
    await vi.waitFor(() => expect(focusedTitle()).toBe("bodyF"));
    await later(300);
    expect(shownIn(entryOf(second.main, "bodyF"))).toBe(false);
    expect(decls(calls)).toEqual([]);
    expect(decls(second.calls)).toEqual([]);
  });

  it("held j: one decl fetch, for the entry it stops on", async () => {
    const { main, calls } = openOn("/tok/changes", readyWith());
    await loaded(main);
    const all = withDiffs(main, 6);
    all[0]!.focus();
    for (let i = 0; i < 5; i++) press("j");
    expect(document.activeElement).toBe(all[5]);
    await vi.waitFor(() =>
      expect(all[5]!.querySelector(".decl-diff")).not.toBeNull(),
    );
    await later(200);
    expect(decls(calls)).toHaveLength(1);
  });

  it("k back to an entry: no second fetch", async () => {
    const { main, calls } = openOn("/tok/changes", readyWith());
    await loaded(main);
    const body = entryOf(main, "bodyF");
    const next = visible(main)[visible(main).indexOf(body) + 1]!;
    body.focus();
    press("k");
    press("j");
    await vi.waitFor(() =>
      expect(body.querySelectorAll("tr.dd-row")).toHaveLength(3),
    );
    press("j");
    expect(document.activeElement).toBe(next);
    await vi.waitFor(() => expect(shownIn(next)).toBe(true));
    press("k");
    await vi.waitFor(() =>
      expect(body.querySelectorAll("tr.dd-row")).toHaveLength(3),
    );
    const bodyUrl = (c: string) => c.includes("decl=val%3AbodyF");
    expect(decls(calls).filter(bodyUrl)).toHaveLength(1);
  });

  it("a hash landing opens the entry's diff", async () => {
    const { main } = openOn("/tok/changes#Body@val%3AbodyF", readyWith());
    await loaded(main);
    await vi.waitFor(() => expect(focusedTitle()).toBe("bodyF"));
    await vi.waitFor(() => expect(shownIn(entryOf(main, "bodyF"))).toBe(true));
    expect(expandedNow()).toEqual([]);
  });

  it("+ on a followed diff hides it; + again keeps it open", async () => {
    const { main } = openOn("/tok/changes", readyWith());
    await loaded(main);
    const [a, b] = withDiffs(main, 2);
    a!.focus();
    press("j");
    await vi.waitFor(() => expect(shownIn(b!)).toBe(true));
    const plus = b!.querySelector<HTMLElement>(".change-diff-toggle")!;
    plus.click();
    expect(shownIn(b!)).toBe(false);
    expect(expandedNow()).toEqual([]);
    plus.click();
    expect(shownIn(b!)).toBe(true);
    expect(expandedNow()).toEqual([b!.dataset.key]);
  });

  it("a click on the title the URL already names opens its diff", async () => {
    const { main } = openOn("/tok/changes#Fmt@val%3AfmtF", readyWith());
    await loaded(main);
    await vi.waitFor(() => expect(shownIn(entryOf(main, "fmtF"))).toBe(true));
    // Hidden by s: no longer followed.
    press("s");
    const fmt = entryOf(main, "fmtF");
    expect(shownIn(fmt)).toBe(false);
    main.querySelector<HTMLElement>("h1")!.focus();
    fmt.querySelector<HTMLAnchorElement>(".change-title a")!.click();
    await vi.waitFor(() => expect(focusedTitle()).toBe("fmtF"));
    await vi.waitFor(() => expect(shownIn(fmt)).toBe(true));
    expect(window.location.hash).toBe("#Fmt@val%3AfmtF");
  });

  it("a landing dropped before its frame opens no diff", async () => {
    // Frames run by hand, so the landing can be dropped between them.
    let frames = new Map<number, FrameRequestCallback>();
    let next = 1;
    vi.stubGlobal("requestAnimationFrame", (f: FrameRequestCallback) => {
      frames.set(next, f);
      return next++;
    });
    vi.stubGlobal("cancelAnimationFrame", (n: number) => frames.delete(n));
    const runFrames = () => {
      const now = frames;
      frames = new Map();
      for (const f of now.values()) f(0);
    };
    const { main } = openOn("/tok/changes#Body@val%3AbodyF", readyWith());
    await loaded(main);
    await later(50);
    // The hash effect's frame: it starts the landing (one more frame).
    runFrames();
    expect(focusedTitle()).toBeUndefined();
    // A new hash before the landing's frame: dropped.
    window.history.pushState(null, "", "/tok/changes#Nope@val:x");
    window.dispatchEvent(new PopStateEvent("popstate"));
    await later(20);
    for (let i = 0; i < 5; i++) runFrames();
    await later(200);
    expect(focusedTitle()).toBeUndefined();
    expect(shownIn(entryOf(main, "bodyF"))).toBe(false);
  });

  it("Back opens the diff of the entry it focuses again", async () => {
    const { main } = openOn("/tok/changes", readyWith());
    await loaded(main);
    const body = entryOf(main, "bodyF");
    body.focus();
    body.querySelector<HTMLAnchorElement>("a.change-source")!.click();
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/src/head/sem/src/Body.hs"),
    );
    window.history.back();
    await vi.waitFor(() => expect(focusedTitle()).toBe("bodyF"));
    await vi.waitFor(() => expect(shownIn(entryOf(main, "bodyF"))).toBe(true));
    expect(expandedNow()).toEqual([]);
  });
});

describe("instance bundles (D-405)", () => {
  const bundleOf = (main: HTMLElement, title: string) => {
    const b = entryOf(main, title);
    expect(b.classList.contains("change-bundle")).toBe(true);
    return b;
  };
  const visible = (main: HTMLElement) => entries(main).filter(shownEntry);
  const titleOf = (e: HTMLElement | undefined) =>
    e?.querySelector(".change-title")?.textContent;
  const expandedNow = () => readUi(window.history.state)?.expanded ?? [];
  const later = (ms: number) => new Promise((r) => setTimeout(r, ms));
  // Let the history write settle.
  const toggled = () => later(0);

  it("one closed section per type, after the type; counts unchanged", async () => {
    const { main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    const added = main.querySelector<HTMLElement>(
      'section.change-group[data-change="added"]',
    )!;
    expect(added.querySelector("h2")?.textContent).toBe("Added (18)");
    const mod = [...added.querySelectorAll(".change-module")].find((m) =>
      m.querySelector("h3")?.textContent?.startsWith("Bundle"),
    )!;
    const top = [
      ...mod.querySelectorAll<HTMLElement>(":scope > section.change-entry"),
    ];
    expect(top.map(titleOf)).toEqual([
      "type Fresh",
      "instances of Fresh (3)",
      "type Env",
      "type S",
      "type App",
      "instances of App (5)",
      "instances of Kept (2)",
    ]);
    // mtl-style: MonadReader Env App is about App, not Env.
    expect(top[5]!.querySelector(".change-bundle-labels")?.textContent).toBe(
      "Applicative, Functor, Monad, MonadReader Env App, MonadState S App",
    );
    expect(top[1]!.querySelector(".change-bundle-labels")?.textContent).toBe(
      "Eq, Ord, Show",
    );
    expect(isOpen(top[1])).toBe(false);
    // The members are plain entries inside.
    expect(
      [
        ...top[6]!.querySelectorAll(
          ":scope > .disclosure-panel > .change-entry .change-title",
        ),
      ].map((t) => t.textContent),
    ).toEqual(["instance Show Kept", "instance Eq Kept"]);
  });

  it("a closed bundle is one j stop; s opens it, then j walks in", async () => {
    const { main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    entryOf(main, "type App").focus();
    press("j");
    expect(titleOf(document.activeElement as HTMLElement)).toBe(
      "instances of App (5)",
    );
    press("j");
    expect(titleOf(document.activeElement as HTMLElement)).toBe(
      "instances of Kept (2)",
    );
    press("s");
    const kept = bundleOf(main, "instances of Kept (2)");
    expect(isOpen(kept)).toBe(true);
    await toggled();
    expect(expandedNow()).toContain(kept.dataset.key);
    press("j");
    expect(focusedTitle()).toBe("instance Show Kept");
    // s on a member: its own diff, not the bundle.
    press("s");
    expect(isOpen(kept)).toBe(true);
    expect(
      (document.activeElement as HTMLElement)
        .querySelector(".change-diff-toggle")
        ?.getAttribute("aria-expanded"),
    ).toBe("true");
  });

  it("s with focus on the bundle's button (Tab) opens and closes it", async () => {
    const { main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    const b = bundleOf(main, "instances of Fresh (3)");
    const button = b.querySelector<HTMLElement>(":scope > h4 > button")!;
    button.focus();
    expect(document.activeElement).toBe(button);
    press("s");
    expect(isOpen(b)).toBe(true);
    press("s");
    expect(isOpen(b)).toBe(false);
  });

  it("members' titles are h5: the bundle's is h4", async () => {
    const { main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    const b = bundleOf(main, "instances of Kept (2)");
    expect(
      b.querySelector(":scope > h4 > button > .change-title"),
    ).not.toBeNull();
    expect(
      [
        ...b.querySelectorAll(
          ":scope > .disclosure-panel > .change-entry .change-title",
        ),
      ].map((h) => h.tagName),
    ).toEqual(["H5", "H5"]);
  });

  it("Enter on a focused bundle opens and closes it", async () => {
    const { main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    const b = bundleOf(main, "instances of Fresh (3)");
    b.focus();
    const enter = () =>
      b.dispatchEvent(
        new KeyboardEvent("keydown", {
          key: "Enter",
          bubbles: true,
          cancelable: true,
        }),
      );
    enter();
    expect(isOpen(b)).toBe(true);
    enter();
    expect(isOpen(b)).toBe(false);
    expect(window.location.pathname).toBe("/tok/changes");
  });

  it("a hash to a member opens its bundle and focuses it", async () => {
    const { main } = openWith(
      "/tok/changes#Bundle@inst%3AEq%3AKept",
      readyWith(),
    );
    await loaded(main);
    await vi.waitFor(() => expect(focusedTitle()).toBe("instance Eq Kept"));
    const b = bundleOf(main, "instances of Kept (2)");
    expect(isOpen(b)).toBe(true);
    await vi.waitFor(() => expect(expandedNow()).toContain(b.dataset.key));
  });

  it("following focus never opens a bundle, and closes the last diff", async () => {
    const { main } = openOn("/tok/changes", readyWith());
    await loaded(main);
    const fresh = entryOf(main, "type Fresh");
    const vs = visible(main);
    vs[vs.indexOf(fresh) - 1]!.focus();
    press("j");
    expect(document.activeElement).toBe(fresh);
    await vi.waitFor(() =>
      expect(
        fresh
          .querySelector(".change-diff-toggle")
          ?.getAttribute("aria-expanded"),
      ).toBe("true"),
    );
    press("j");
    const b = bundleOf(main, "instances of Fresh (3)");
    expect(document.activeElement).toBe(b);
    expect(
      fresh.querySelector(".change-diff-toggle")?.getAttribute("aria-expanded"),
    ).toBe("false");
    await later(200);
    expect(isOpen(b)).toBe(false);
    expect(b.querySelector(".decl-diff")).toBeNull();
  });

  it("1 and y on a bundle use its first member", async () => {
    const writeText = vi.fn(() => Promise.resolve());
    vi.stubGlobal("navigator", { ...navigator, clipboard: { writeText } });
    const { main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    const b = bundleOf(main, "instances of Kept (2)");
    expect(b.dataset.location).toMatch(/^sem\/src\/Bundle\.hs:\d+/);
    b.focus();
    press("y");
    await vi.waitFor(() =>
      expect(writeText).toHaveBeenCalledWith("instance Show Kept"),
    );
    press("1", "Digit1");
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/docs/head/Bundle#inst%3AShow%3AKept",
      ),
    );
  });

  it("Back keeps a bundle open and focuses it again", async () => {
    const { main } = openWith("/tok/changes", readyWith());
    await loaded(main);
    const b = bundleOf(main, "instances of Kept (2)");
    b.focus();
    press("s");
    await toggled();
    press("1", "Digit1");
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/docs/head/Bundle"),
    );
    window.history.back();
    await vi.waitFor(() =>
      expect(titleOf(document.activeElement as HTMLElement)).toBe(
        "instances of Kept (2)",
      ),
    );
    expect(isOpen(bundleOf(main, "instances of Kept (2)"))).toBe(true);
  });

  it("a landing on a closed bundle opens its group, not the bundle", async () => {
    // Its key, from a first draw.
    const first = openWith("/tok/changes", readyWith());
    await loaded(first.main);
    const key = bundleOf(first.main, "instances of Kept (2)").dataset.key;
    unmountApp();
    // Back with the focus on it, its group closed (D-408, D-405).
    const { main } = openWith(
      "/tok/changes",
      readyWith(),
      undefined,
      undefined,
      uiState({ ...emptyUi, open: { added: false }, focus: key }),
    );
    await loaded(main);
    await vi.waitFor(() =>
      expect(titleOf(document.activeElement as HTMLElement)).toBe(
        "instances of Kept (2)",
      ),
    );
    const b = bundleOf(main, "instances of Kept (2)");
    expect(isOpen(b.closest("section.change-group"))).toBe(true);
    expect(isOpen(b)).toBe(false);
    expect(readUi(window.history.state)?.open.added).toBe(true);
  });
});

describe("heads in lines (D-418)", () => {
  // Rough wire tokens: words split by spaces, a space token between
  // (none before a comma).
  const words = new Set(["data", "type", "deriving", "where", "class"]);
  const puns = new Set(["{", "}", ",", "=", "::", "|", "(", ")"]);
  const toks = (s: string) =>
    s.split(" ").flatMap((w, i) => {
      const t = words.has(w)
        ? ["kw", w]
        : puns.has(w)
          ? ["pun", w]
          : /^[A-Z]/.test(w)
            ? ["con", w]
            : ["var", w];
      return i === 0 || w === "," ? [t] : [["sp", " "], t];
    });
  const record = (n: number, f: (i: number) => string) =>
    `data Big = Big { ${Array.from({ length: n }, (_, i) => `f${i + 1} :: ${f(i + 1)}`).join(" , ")} }`;
  const decl = (code: unknown[][], marks: number[] = []) => ({
    modules: ["Body"],
    path: "sem/src/Body.hs",
    id: "type:Big",
    kind: "type",
    lines: [10, 30],
    code,
    marks,
  });
  // A signature change of Big, f7's type changed.
  const big = (docsAlso = false) => {
    const base = toks(record(20, (i) => (i === 7 ? "Int" : "Int")));
    const head = toks(record(20, (i) => (i === 7 ? "Bool" : "Int")));
    const at = head.findIndex((t, i) => t[1] === "Bool" && i > 0);
    return {
      change: "signature",
      docsAlso,
      moved: false,
      renamed: false,
      link: { kind: "by-key" },
      base: decl(base, [at]),
      head: decl(head, [at]),
    };
  };
  const withEntry = (e: unknown) =>
    readyWith((a) => {
      (a.entries as unknown[]).push(e);
    });
  const rows = (e: HTMLElement) => [
    ...e.querySelectorAll<HTMLElement>(".change-row"),
  ];
  const text = (r: HTMLElement) =>
    r.querySelector(".sig")?.textContent ?? undefined;

  it("a signature change: changed lines, context, ⋯ n lines", async () => {
    const { main } = open("/tok/changes", [200, withEntry(big())]);
    await loaded(main);
    const e = entryOf(main, "type Big");
    expect(rows(e).map(text)).toEqual([
      "data Big = Big",
      "f6 :: Int,",
      "f7 :: Int,",
      "f7 :: Bool,",
      "f8 :: Int,",
    ]);
    expect(e.querySelector(".change-row-before")?.textContent).toBe(
      "−Before: f7 :: Int,",
    );
    expect(e.querySelector(".change-row-after")?.textContent).toBe(
      "+After: f7 :: Bool,",
    );
    const elisions = [...e.querySelectorAll<HTMLElement>(".change-elide")];
    expect(elisions.map((b) => b.textContent)).toEqual([
      "Show ⋯ 5 lines",
      "Show ⋯ 13 lines",
    ]);
    expect(elisions[0]?.dataset.tip).toBe("Show the 5 lines left out");
    elisions[0]!.click();
    await vi.waitFor(() =>
      expect(text(document.activeElement as HTMLElement)).toBe("{ f1 :: Int,"),
    );
    expect(rows(e)).toHaveLength(10);
    expect(e.querySelectorAll(".change-elide")).toHaveLength(1);
    // Focus stays in the entry: keys still work there.
    expect(document.activeElement?.closest(entrySel)).toBe(e);
  });

  it("no + and no diff when the head shows it all; s says so", async () => {
    const { main } = open("/tok/changes", [200, withEntry(big())]);
    await loaded(main);
    const e = entryOf(main, "type Big");
    expect(e.querySelector(".change-diff-toggle")).toBeNull();
    expect(e.dataset.noDiff).toBe("");
    e.focus();
    press("s");
    expect(status()).toBe(changesTexts.noDiff);
    expect(e.querySelector(".decl-diff")).toBeNull();
  });

  it("docs also changed: the + stays", async () => {
    const { main } = open("/tok/changes", [200, withEntry(big(true))]);
    await loaded(main);
    const e = entryOf(main, "type Big");
    expect(e.querySelector(".change-diff-toggle")).not.toBeNull();
    expect(e.dataset.noDiff).toBeUndefined();
  });

  it("an added head over 15 lines: 12, then Show all", async () => {
    const added = {
      change: "added",
      docsAlso: false,
      moved: false,
      renamed: false,
      link: null,
      base: null,
      head: decl(toks(record(20, () => "Int"))),
    };
    const { main } = open("/tok/changes", [200, withEntry(added)]);
    await loaded(main);
    const e = entryOf(main, "type Big");
    expect(rows(e)).toHaveLength(12);
    const all = e.querySelector<HTMLElement>(".change-show-all")!;
    expect(all.textContent).toBe("Show all 22 lines");
    all.click();
    await vi.waitFor(() =>
      expect(text(document.activeElement as HTMLElement)).toBe("f12 :: Int,"),
    );
    expect(rows(e)).toHaveLength(22);
    expect(e.querySelector(".change-show-all")).toBeNull();
  });

  it("a synonym keeps the flowed heads", async () => {
    const syn = (w: string) => ({
      ...decl(toks(`type Syn = Maybe ${w}`), [6]),
      id: "type:Syn",
    });
    const e0 = {
      change: "signature",
      docsAlso: false,
      moved: false,
      renamed: false,
      link: { kind: "by-key" },
      base: syn("Int"),
      head: syn("Bool"),
    };
    const { main } = open("/tok/changes", [200, withEntry(e0)]);
    await loaded(main);
    const e = entryOf(main, "type Syn");
    expect(e.querySelector(".change-head-before")?.textContent).toBe(
      "−Before: type Syn = Maybe Int",
    );
    expect(e.querySelector(".change-head-after")).not.toBeNull();
    expect(e.querySelector(".change-row")).toBeNull();
  });

  it("diff follows focus skips an entry with no diff", async () => {
    const { main, calls } = openOn("/tok/changes", readyWith());
    await loaded(main);
    const vs = entries(main).filter(shownEntry);
    const none = vs.findIndex(
      (x, i) =>
        i > 0 &&
        x.dataset.noDiff !== undefined &&
        vs[i - 1]!.querySelector(".change-diff-toggle") !== null,
    );
    const prev = vs[none - 1]!;
    const target = vs[none]!;
    prev.focus();
    press("s");
    press("s");
    // Followed, not the reader's own: k then j.
    press("j");
    expect(document.activeElement).toBe(target);
    await new Promise((r) => setTimeout(r, 200));
    expect(target.querySelector(".decl-diff")).toBeNull();
    press("k");
    await vi.waitFor(() =>
      expect(prev.querySelector(".decl-diff")).not.toBeNull(),
    );
    press("j");
    expect(document.activeElement).toBe(target);
    // The last followed diff closes; nothing opens.
    expect(prev.querySelector(".decl-diff")).toBeNull();
    await new Promise((r) => setTimeout(r, 200));
    expect(target.querySelector(".decl-diff")).toBeNull();
    expect(
      calls.some((c) =>
        c.includes(encodeURIComponent(target.dataset.id ?? "")),
      ),
    ).toBe(false);
  });

  it("an old history entry with its diff open shows none", async () => {
    const first = open("/tok/changes", [200, withEntry(big())]);
    await loaded(first.main);
    const key = entryOf(first.main, "type Big").dataset.key!;
    unmountApp();
    const { main } = openWith(
      "/tok/changes",
      withEntry(big()),
      undefined,
      undefined,
      uiState({ ...emptyUi, expanded: [key] }),
    );
    await loaded(main);
    const e = entryOf(main, "type Big");
    expect(e.querySelector(".decl-diff")).toBeNull();
    expect(e.querySelector(".dd-note")).toBeNull();
  });
});
