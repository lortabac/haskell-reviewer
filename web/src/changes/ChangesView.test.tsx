import { createSignal } from "solid-js";
import { afterEach, describe, expect, it, vi } from "vitest";
import type { Indexing } from "../api/events";
import { defaultPrefs } from "../api/prefs";
import { changesFixture } from "../../test/changes";
import { cbor, stubFetch } from "../../test/fixtures";
import { mountAppAt, unmountApp } from "../../test/mount";
import { diffSession } from "../../test/sessions";
import type { GenerationState } from "../events/generation";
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
      [...main.querySelectorAll("details.change-group h2")].map(
        (h) => h.textContent,
      ),
    ).toEqual([
      "Signature changes (14)",
      "Added (4)",
      "Removed (3)",
      "Body changes (4)",
      "Docs changes (1)",
      "Moved or renamed only (2)",
      "Formatting only (2)",
    ]);
    const open_ = [...main.querySelectorAll("details.change-group")].map(
      (d) => (d as HTMLDetailsElement).open,
    );
    expect(open_).toEqual([true, true, true, true, true, false, false]);
    expect(main.querySelector(".changes-summary")?.textContent).toMatch(
      "30 entries in 20 modules.",
    );
    const named = entries(main).find(
      (e) => e.querySelector(".change-title")?.textContent === "class Named",
    );
    expect(named).toBeDefined();
    const after = named!.querySelector(".change-head-after");
    expect(
      [...(after?.querySelectorAll("mark.head-mark") ?? [])].map(
        (m) => m.textContent,
      ),
    ).toEqual(["Show", "a", "=>"]);
    expect(named!.querySelector(".change-head-before")?.textContent).toBe(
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
    // The last open entry: then no more (Moved and Formatting closed).
    const visible = entries(main).filter(
      (e) => e.closest("details:not([open])") === null,
    );
    visible.at(-1)!.focus();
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
    expect(status()).toBe(changesTexts.noEntry);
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
    const d = document.activeElement?.closest("details");
    expect(d?.open).toBe(true);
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

// Like open, with a function for the routes stubFetch doesn't match.
function openWith(
  url: string,
  changes: Uint8Array | (() => Uint8Array),
  decl: (url: string) => [number, unknown] = () => [200, bodyDecl],
  generation?: GenerationState,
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
    undefined,
    undefined,
    null,
    diffSession,
    generation,
  );
  const main = root.querySelector("main");
  if (main === null) throw new Error("no main");
  return { root, main, calls };
}

const entryOf = (main: HTMLElement, title: string) => {
  const e = entries(main).find(
    (x) => x.querySelector(".change-title")?.textContent === title,
  );
  if (e === undefined) throw new Error(`no entry ${title}`);
  return e;
};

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

  it("Movements only: the URL, the summary, the hash kept, a hidden hash", async () => {
    const { main } = openWith("/tok/changes#Body@val%3AbodyF", readyWith());
    await loaded(main);
    await vi.waitFor(() => expect(focusedTitle()).toBe("bodyF"));
    const box = main.querySelector<HTMLInputElement>(
      ".changes-filter input[type=checkbox]",
    )!;
    expect(box.checked).toBe(false);
    box.focus();
    box.click();
    await vi.waitFor(() =>
      expect(window.location.search).toBe("?only=movements"),
    );
    expect(window.location.hash).toBe("#Body@val%3AbodyF");
    await vi.waitFor(() =>
      expect(main.querySelector(".changes-summary")?.textContent).toBe(
        "4 of 30 entries shown (movements only).",
      ),
    );
    expect(
      entries(main).map((e) => e.querySelector(".change-title")?.textContent),
    ).toEqual(["movedSig", "newBody", "movedF", "newName"]);
    // The hash was handled: focus stays on the box.
    expect(document.activeElement).toBe(box);
    unmountApp();
    const again = openWith(
      "/tok/changes?only=movements#Body@val%3AbodyF",
      readyWith(),
    );
    await loaded(again.main);
    await vi.waitFor(() => expect(status()).toBe(changesTexts.hiddenByFilter));
  });

  it("no movements: says so", async () => {
    const { main } = openWith(
      "/tok/changes?only=movements",
      readyWith((a) => {
        const es = a.entries as { moved: boolean; renamed: boolean }[];
        a.entries = es.filter((e) => !e.moved && !e.renamed);
        a.notices = [];
      }),
    );
    await vi.waitFor(() =>
      expect(main.querySelector(".changes-summary")?.textContent).toBe(
        changesTexts.noMovements,
      ),
    );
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
    const added = document.activeElement!.closest("details");
    expect(added?.getAttribute("data-change")).toBe("added");
    const old = entryOf(main, "oldBody");
    expect(old.closest("details")?.getAttribute("data-change")).toBe("removed");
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
        document.activeElement!.closest("details")?.getAttribute("data-change"),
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
    const others = main.querySelector("details.changes-others")!;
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
  });

  describe("1, 2, 4 and y on an entry (T10)", () => {
    const nav = (root: HTMLElement) =>
      root.querySelector('nav[aria-label="View"]')!;
    const item = (root: HTMLElement, label: string) =>
      [...nav(root).children].find((c) => c.textContent?.startsWith(label));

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

    it("no entry: No entry here.", async () => {
      const { main } = openWith("/tok/changes", readyWith());
      await loaded(main);
      for (const k of ["1", "2", "4"]) {
        press(k, `Digit${k}`);
        expect(status()?.trim()).toBe(changesTexts.noEntry);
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
      // Focus elsewhere: muted again.
      (document.activeElement as HTMLElement).blur();
      await vi.waitFor(() => expect(item(root, "Docs")?.tagName).toBe("SPAN"));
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
