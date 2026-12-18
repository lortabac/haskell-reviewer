// The view switch's groups (D-419): one plain group in browse mode;
// "Browse" and "Compare" in diff mode.
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { cbor, stubFetch } from "../../test/fixtures";
import { fakeLayout } from "../../test/layout";
import { mountAppAt, unmountApp } from "../../test/mount";
import { diffSession } from "../../test/sessions";
import { defaultPrefs } from "../api/prefs";

const file = cbor({
  generation: 1,
  filtered: false,
  kind: "text",
  text: "a\nb\n",
});

function open(url: string, browse = false) {
  stubFetch({
    "/tok/api/diff-files": [
      200,
      {
        generation: 1,
        base: { label: "main", commit: "a".repeat(40) },
        head: { label: "feature", commit: "b".repeat(40) },
        files: [],
        outside: null,
        renameLimitHit: false,
        truncated: false,
      },
    ],
    "/tok/api/prefs": [200, defaultPrefs],
    "/tok/api/file/head/src/A.hs": [200, file],
    "/tok/api/file/tree/src/A.hs": [200, file],
  });
  mountAppAt(url, undefined, undefined, null, browse ? undefined : diffSession);
}

const nav = () => document.querySelector<HTMLElement>("nav.view-switch");
const groups = () => [
  ...document.querySelectorAll<HTMLElement>("nav.view-switch > .view-group"),
];
const labels = (g: HTMLElement) =>
  [...g.querySelectorAll<HTMLElement>(".view-link, .view-missing")].map(
    (e) => e.dataset.label,
  );

beforeEach(() => fakeLayout());

afterEach(() => {
  unmountApp();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

describe("ViewSwitch", () => {
  it("browse mode: one group, no role, no name", async () => {
    open("/tok/src/tree/src/A.hs", true);
    await vi.waitFor(() => expect(nav()).not.toBeNull());
    expect(nav()?.getAttribute("aria-label")).toBe("View");
    const gs = groups();
    expect(gs).toHaveLength(1);
    expect(gs[0]!.hasAttribute("role")).toBe(false);
    expect(gs[0]!.hasAttribute("aria-label")).toBe(false);
    expect(gs[0]!.dataset.slot).toBe("browse");
    expect(labels(gs[0]!)).toEqual(["Docs", "Source"]);
  });

  it("diff mode: Browse then Compare; the current one marked", async () => {
    open("/tok/src/head/src/A.hs");
    await vi.waitFor(() => expect(groups()).toHaveLength(2));
    const [browse, compare] = groups();
    expect(browse!.getAttribute("role")).toBe("group");
    expect(browse!.getAttribute("aria-label")).toBe("Browse");
    expect(browse!.dataset.slot).toBe("browse");
    expect(compare!.getAttribute("role")).toBe("group");
    expect(compare!.getAttribute("aria-label")).toBe("Compare");
    expect(compare!.dataset.slot).toBe("compare");
    expect(labels(browse!)).toEqual(["Docs", "Source"]);
    expect(labels(compare!)).toEqual(["Changes", "Diff"]);
    await vi.waitFor(() =>
      expect(nav()?.querySelector('[aria-current="page"]')?.textContent).toBe(
        "Source",
      ),
    );
    expect(nav()?.querySelectorAll('[aria-current="page"]')).toHaveLength(1);
  });

  it("Home: views it has none of are muted text, not focusable", async () => {
    open("/tok/");
    await vi.waitFor(() => expect(groups()).toHaveLength(2));
    const off = [...nav()!.querySelectorAll<HTMLElement>(".view-missing")];
    expect(off.map((e) => e.textContent)).toEqual([
      "Docs (not available)",
      "Source (not available)",
      "Diff (not available)",
    ]);
    for (const e of off) {
      expect(e.tagName).toBe("SPAN");
      expect(e.hasAttribute("tabindex")).toBe(false);
    }
    expect(nav()?.querySelector('[aria-current="page"]')).toBeNull();
  });
});
