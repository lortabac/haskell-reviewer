// Change badges, "Removed in this change", n / p and 4 on the docs
// page (D-391).
import { afterEach, describe, expect, it, vi } from "vitest";
import { cbor, cborFixture, fixture, stubFetch } from "../../test/fixtures";
import { mountAppAt, unmountApp } from "../../test/mount";
import { diffSession } from "../../test/sessions";
import { defaultPrefs } from "../api/prefs";

const sig = (name: string) => [
  ["var", name],
  ["sp", " "],
  ["pun", "::"],
  ["sp", " "],
  ["con", "Int"],
];

function ref(id: string, kind: string, lines: [number, number], code = true) {
  return {
    modules: ["Page"],
    path: "Page.hs",
    id,
    kind,
    lines,
    code: code ? sig(id.replace(/^\w+:/, "")) : null,
    marks: [],
  };
}

const plain = { docsAlso: false, moved: false, renamed: false };

const entries = [
  {
    ...plain,
    change: "signature",
    link: { kind: "by-key" },
    base: ref("val:area", "value", [37, 39]),
    head: ref("val:area", "value", [37, 39]),
  },
  {
    ...plain,
    change: "body",
    link: { kind: "by-key" },
    base: ref("val:empty", "method", [69, 69], false),
    head: ref("val:empty", "method", [69, 69], false),
  },
  {
    ...plain,
    change: "added",
    link: null,
    base: null,
    head: ref("inst:Eq:Shape", "instance", [31, 31]),
  },
  {
    ...plain,
    change: "removed",
    link: null,
    base: ref("val:oldF", "value", [140, 141]),
    head: null,
  },
];

const ready = (es: unknown[] = entries) =>
  cbor({ generation: 1, kind: "ready", entries: es, notices: [], others: [] });

function open(
  opts: {
    changes?: [number, unknown];
    browse?: boolean;
    side?: "head" | "base";
    module?: Uint8Array;
    exportedOnly?: boolean;
    diffFiles?: [number, unknown];
  } = {},
) {
  const side = opts.browse === true ? "tree" : (opts.side ?? "head");
  const fetch = stubFetch({
    [`/tok/api/files/${side}`]: [200, fixture("files")],
    "/tok/api/modules/head": [200, fixture("modules")],
    "/tok/api/modules/base": [200, fixture("modules")],
    "/tok/api/modules/tree": [200, fixture("modules")],
    [`/tok/api/module/${side}/Page`]: [
      200,
      opts.module ?? cborFixture("module-page"),
    ],
    "/tok/api/changes": opts.changes ?? [200, ready()],
    ...(opts.diffFiles === undefined
      ? {}
      : { "/tok/api/diff-files": opts.diffFiles }),
  });
  const root = mountAppAt(
    `/tok/docs/${side}/Page`,
    opts.exportedOnly === true
      ? { ...defaultPrefs, exportedOnly: true }
      : undefined,
    undefined,
    null,
    opts.browse === true ? undefined : diffSession,
  );
  const main = root.querySelector("main");
  if (main === null) throw new Error("no main");
  return { main, fetch };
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

function decl(main: HTMLElement, head: string): HTMLElement {
  const s = [...main.querySelectorAll<HTMLElement>("section.decl")].find((el) =>
    el.querySelector(":scope > .decl-head .sig")?.textContent.startsWith(head),
  );
  if (s === undefined) throw new Error(`no declaration ${head}`);
  return s;
}

const badges = (main: HTMLElement) =>
  [...main.querySelectorAll<HTMLAnchorElement>("a.decl-change")].map((a) => [
    // The words, without the sr-only part.
    a.firstChild?.textContent,
    a.getAttribute("href"),
    a.dataset.tone,
  ]);

async function loaded(main: HTMLElement) {
  await vi.waitFor(() =>
    expect(main.querySelector("section.decl")).not.toBeNull(),
  );
}

afterEach(() => {
  unmountApp();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

describe("docs change badges", () => {
  it("badges in heads, linking to the entry; closed list says how many", async () => {
    const { main } = open();
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector("a.decl-change")).not.toBeNull(),
    );
    const area = decl(main, "area, perimeter");
    expect(area.dataset.change).toBe("");
    expect(
      area.querySelector(":scope > .decl-head a.decl-change")?.textContent,
    ).toBe("signature changed (open in Changes)");
    expect(decl(main, "perimeter ::").dataset.change).toBeUndefined();
    const empty = [...main.querySelectorAll<HTMLElement>("li.subdecl")].find(
      (li) => li.dataset.change !== undefined,
    );
    expect(
      empty?.querySelector(".subdecl-head a.decl-change")?.firstChild
        ?.textContent,
    ).toBe("body changed");
    expect(badges(main).slice(0, 2)).toEqual([
      ["signature changed", "/tok/changes#Page@val%3Aarea", "modified"],
      ["body changed", "/tok/changes#Page@val%3Aempty", "modified"],
    ]);
    const shape = decl(main, "data Shape");
    const list = shape.querySelector<HTMLDetailsElement>(
      ":scope > details.decl-instances",
    );
    expect(list?.querySelector("summary")?.textContent).toBe(
      "Instances (3, 1 changed)",
    );
    expect(list?.dataset.changes).toBe("1");
    expect(main.querySelector<HTMLElement>("a.decl-change")?.dataset.tip).toBe(
      "Open in Changes",
    );
  });

  it("Removed in this change: closed, base docs link, badge, head", async () => {
    const { main } = open();
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector("section.docs-removed")).not.toBeNull(),
    );
    const d = main.querySelector<HTMLElement>("section.docs-removed");
    const button = d?.querySelector(":scope > h2 > button");
    expect(button?.getAttribute("aria-expanded")).toBe("false");
    expect(button?.textContent).toBe("Removed in this change (1)");
    const links = [...(d?.querySelectorAll("li a") ?? [])].map((a) => [
      a.textContent,
      a.getAttribute("href"),
    ]);
    expect(links).toEqual([
      ["oldF", "/tok/docs/base/Page#val%3AoldF"],
      ["removed (open in Changes)", "/tok/changes#Page@val%3AoldF"],
    ]);
    expect(d?.querySelector(".sig")?.textContent).toBe("oldF :: Int");
  });

  it("base page: no Removed block, base side badges", async () => {
    const { main } = open({ side: "base" });
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector("a.decl-change")).not.toBeNull(),
    );
    expect(main.querySelector("section.docs-removed")).toBeNull();
    expect(badges(main).map((b) => b[0])).toEqual([
      "signature changed",
      "body changed",
    ]);
  });

  it("pending: no badges, a note by the toolbar; n says it", async () => {
    const pending = cbor({
      generation: 1,
      kind: "pending",
      ready: 12,
      total: 40,
    });
    const { main } = open({ changes: [200, pending] });
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector(".docs-toolbar-note")?.textContent).toBe(
        "Loading changes… 12 of 40 modules",
      ),
    );
    expect(main.querySelector("a.decl-change")).toBeNull();
    press("n");
    expect(status()).toBe("Loading changes… 12 of 40 modules");
  });

  it("failed: a note", async () => {
    const { main } = open({ changes: [500, "boom"] });
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector(".docs-toolbar-note")?.textContent).toBe(
        "Couldn't load the changes.",
      ),
    );
  });

  it("browse mode: no fetch, no badges, n does nothing", async () => {
    const { main, fetch } = open({ browse: true });
    await loaded(main);
    expect(main.querySelector("a.decl-change")).toBeNull();
    expect(
      fetch.mock.calls.some((c) => (c[0] as string).includes("api/changes")),
    ).toBe(false);
    press("n");
    expect(status() ?? "").toBe("");
  });

  it("no changes here: n says so", async () => {
    const { main } = open({ changes: [200, ready([])] });
    await loaded(main);
    main.querySelector<HTMLElement>("h1")?.focus();
    await vi.waitFor(() => {
      press("n");
      expect(status()).toBe("No changed declarations in this module.");
    });
  });

  it("n / p: badged ones, the list, Removed, then no more", async () => {
    const { main } = open();
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector("a.decl-change")).not.toBeNull(),
    );
    main.querySelector<HTMLElement>("h1")?.focus();
    const steps: string[] = [];
    for (let i = 0; i < 4; i++) {
      press("n");
      const a = document.activeElement as HTMLElement;
      steps.push(a.querySelector(".sig")?.textContent ?? a.textContent ?? "");
    }
    expect(steps).toEqual([
      "deriving Eq",
      "area, perimeter :: Shape -> Double",
      "empty :: f",
      "Removed in this change (1)",
    ]);
    press("n");
    expect(status()).toBe("No more changes.");
    press("p");
    expect(document.activeElement?.querySelector(".sig")?.textContent).toBe(
      "empty :: f",
    );
  });

  it("a badge: Back comes to its declaration (D-340)", async () => {
    const { main } = open();
    await loaded(main);
    const area = decl(main, "area, perimeter");
    await vi.waitFor(() =>
      expect(area.querySelector("a.decl-change")).not.toBeNull(),
    );
    area.querySelector<HTMLAnchorElement>("a.decl-change")?.click();
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/changes"),
    );
    window.history.back();
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/docs/head/Page#val%3Aarea",
      ),
    );
  });

  it("Exported only hides some: the end says how many", async () => {
    const helper = {
      ...plain,
      change: "body",
      link: { kind: "by-key" },
      base: ref("val:helper", "value", [119, 120]),
      head: ref("val:helper", "value", [119, 120]),
    };
    const { main } = open({
      changes: [200, ready([entries[0], helper])],
      exportedOnly: true,
    });
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector("a.decl-change")).not.toBeNull(),
    );
    decl(main, "area, perimeter").focus();
    press("n");
    expect(status()).toBe("No more changes (1 hidden by Exported only).");
  });

  it("4: the diff at the focused declaration's line", async () => {
    const { main } = open();
    await loaded(main);
    decl(main, "area, perimeter").focus();
    press("4", "Digit4");
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/diff/Page.hs#head-L38",
      ),
    );
  });

  it("3: the entry of the focused declaration", async () => {
    const { main } = open();
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector("a.decl-change")).not.toBeNull(),
    );
    decl(main, "area, perimeter").focus();
    press("3", "Digit3");
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/changes#Page@val%3Aarea",
      ),
    );
  });

  it("3 on a method with its own badge", async () => {
    const { main } = open();
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector("li.subdecl[data-change]")).not.toBeNull(),
    );
    main.querySelector<HTMLElement>("li.subdecl[data-change]")!.focus();
    press("3", "Digit3");
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/changes#Page@val%3Aempty",
      ),
    );
  });

  it("3 on a constructor: its parent's entry", async () => {
    const shape = {
      ...plain,
      change: "signature",
      link: { kind: "by-key" },
      base: ref("type:Shape", "type", [20, 30]),
      head: ref("type:Shape", "type", [20, 30]),
    };
    const { main } = open({ changes: [200, ready([shape])] });
    await loaded(main);
    await vi.waitFor(() =>
      expect(decl(main, "data Shape").dataset.change).toBe(""),
    );
    const con = decl(main, "data Shape").querySelector<HTMLElement>(
      "li.subdecl",
    )!;
    expect(con.dataset.change).toBeUndefined();
    con.focus();
    press("3", "Digit3");
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/changes#Page@type%3AShape",
      ),
    );
  });

  it("3 on an unchanged declaration: the top, with words", async () => {
    const { main } = open();
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector("a.decl-change")).not.toBeNull(),
    );
    decl(main, "perimeter ::").focus();
    press("3", "Digit3");
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/changes",
      ),
    );
    await vi.waitFor(() =>
      expect(status()?.trim()).toBe("No changed declaration here."),
    );
  });

  it("3 in a Removed item: its entry", async () => {
    const { main } = open();
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector("section.docs-removed")).not.toBeNull(),
    );
    const d = main.querySelector<HTMLElement>("section.docs-removed")!;
    d.querySelector<HTMLElement>(":scope > h2 > button")!.click();
    d.querySelector<HTMLElement>("li a")!.focus();
    press("3", "Digit3");
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/changes#Page@val%3AoldF",
      ),
    );
  });

  it("3 before the answer: the top, no words", async () => {
    const { main } = open({
      changes: [
        200,
        cbor({ generation: 1, kind: "pending", ready: 1, total: 3 }),
      ],
    });
    await loaded(main);
    decl(main, "area, perimeter").focus();
    press("3", "Digit3");
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/changes"),
    );
    expect(status() ?? "").not.toContain("No changed");
  });

  it("3 then Back: the declaration again (D-340)", async () => {
    const { main } = open();
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector("a.decl-change")).not.toBeNull(),
    );
    decl(main, "area, perimeter").focus();
    press("3", "Digit3");
    await vi.waitFor(() =>
      expect(window.location.pathname).toBe("/tok/changes"),
    );
    window.history.back();
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/docs/head/Page#val%3Aarea",
      ),
    );
  });

  it("4 on base: #base-L<n>", async () => {
    const { main } = open({ side: "base" });
    await loaded(main);
    decl(main, "area, perimeter").focus();
    press("4", "Digit4");
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/diff/Page.hs#base-L38",
      ),
    );
  });

  it("4 on base, file renamed: the head path", async () => {
    const renamed = {
      generation: 1,
      base: { label: "main", commit: "a".repeat(40) },
      head: { label: "feature", commit: "b".repeat(40) },
      files: [
        {
          path: "New.hs",
          oldPath: "Page.hs",
          status: "renamed",
          similarity: 90,
          note: null,
        },
      ],
      outside: null,
      renameLimitHit: false,
      truncated: false,
    };
    const { main } = open({ side: "base", diffFiles: [200, renamed] });
    await loaded(main);
    decl(main, "area, perimeter").focus();
    // The list must be in first, else the path goes as it is.
    await vi.waitFor(() => {
      press("4", "Digit4");
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/diff/New.hs#base-L38",
      );
    });
  });

  it("4 with no focus: the first declaration on screen", async () => {
    const { main } = open();
    await loaded(main);
    // data Shape is above the screen; its instances are in a closed
    // list, so newtype Box (line 34) is the first one on it.
    const shape = decl(main, "data Shape");
    vi.spyOn(Element.prototype, "getBoundingClientRect").mockImplementation(
      function (this: Element) {
        const bottom = this === shape ? -10 : 100;
        return { top: bottom - 50, bottom } as DOMRect;
      },
    );
    (document.activeElement as HTMLElement | null)?.blur();
    press("4", "Digit4");
    await vi.waitFor(() =>
      expect(window.location.pathname + window.location.hash).toBe(
        "/tok/diff/Page.hs#head-L34",
      ),
    );
  });

  it("loading: a note by the toolbar too", async () => {
    const { main, fetch } = open();
    // Never answers: stays loading. In place before the page asks (it
    // asks once the module is in).
    const real = fetch.getMockImplementation();
    if (real === undefined) throw new Error("no fetch");
    fetch.mockImplementation((input: RequestInfo | URL) => {
      const url =
        typeof input === "string"
          ? input
          : input instanceof URL
            ? input.href
            : input.url;
      return url.includes("api/changes")
        ? new Promise<Response>(() => undefined)
        : real(input);
    });
    await loaded(main);
    await vi.waitFor(() =>
      expect(main.querySelector(".docs-toolbar-note")?.textContent).toBe(
        "Loading changes…",
      ),
    );
  });

  it("text-only page: n says there are no badges", async () => {
    const { main } = open({ module: cborFixture("module-parse-error") });
    await vi.waitFor(() =>
      expect(main.querySelector(".docs-banner")).not.toBeNull(),
    );
    press("n");
    expect(status()).toBe("No changed declarations in this module.");
  });
});
