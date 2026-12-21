// The outline popup in the source toolbar (D-420).
import { Route, Router } from "@solidjs/router";
import { createSignal } from "solid-js";
import { render } from "solid-js/web";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import type { OutlineEntry } from "../api/source";
import { type KeysApi, KeysContext } from "../keys/KeysProvider";
import { noOutline, OutlineButton, outlineLoading } from "./OutlineButton";
import { typeAheadDelay } from "./outlineNav";

let dispose: (() => void) | undefined;

afterEach(() => {
  dispose?.();
  dispose = undefined;
  document.body.replaceChildren();
  window.history.replaceState(null, "", "/");
});

const entries: OutlineEntry[] = [
  ["value", "val:alpha", "alpha", 1, 1, 3],
  ["value", "val:beta", "beta", 5, 5, 9],
  ["value", "val:bravo", "bravo", 11, 11, 14],
  ["type", "t:Gamma", "Gamma", 16, 16, 20],
];

function mount(
  list: readonly OutlineEntry[] | undefined,
  cursor: number | undefined = undefined,
  why?: string,
) {
  window.history.replaceState(null, "", "/tok/src/tree/A.hs");
  const said: string[] = [];
  const lines: number[] = [];
  const keys = { say: (t: string) => said.push(t) } as unknown as KeysApi;
  const [es, setEs] = createSignal(list);
  const root = document.createElement("div");
  document.body.append(root);
  const Page = () => (
    <OutlineButton
      entries={es()}
      why={why}
      // No docs for Gamma: its name is plain text.
      docs={(id) => (id.startsWith("t:") ? undefined : `/docs#${id}`)}
      line={(n) => `/tok/src/tree/A.hs#L${n}`}
      cursorLine={() => cursor}
      onLine={(n, e) => {
        e.preventDefault();
        lines.push(n);
      }}
    />
  );
  dispose = render(
    () => (
      <Router
        root={(p) => (
          <KeysContext.Provider value={keys}>{p.children}</KeysContext.Provider>
        )}
      >
        <Route path="*" component={Page} />
      </Router>
    ),
    root,
  );
  const button = root.querySelector<HTMLButtonElement>(".outline-button")!;
  const panel = root.querySelector<HTMLElement>(".outline-popup")!;
  return { root, button, panel, said, lines, setEs };
}

const key = (k: string) =>
  document.activeElement?.dispatchEvent(
    new KeyboardEvent("keydown", { key: k, bubbles: true, cancelable: true }),
  );

const focused = () => {
  const a = document.activeElement;
  return a instanceof HTMLElement ? a.textContent : undefined;
};

describe("OutlineButton", () => {
  it("the count in the name, the caret hidden, closed", () => {
    const { button, panel } = mount(entries);
    expect(button.textContent).toBe("Outline (4) ▾");
    expect(button.querySelector('[aria-hidden="true"]')?.textContent).toBe("▾");
    expect(button.getAttribute("aria-expanded")).toBe("false");
    expect(button.getAttribute("aria-controls")).toBe(panel.id);
    expect(button.hasAttribute("aria-disabled")).toBe(false);
    expect(panel.hidden).toBe(true);
    expect(panel.querySelector('nav[aria-label="Outline"]')).not.toBeNull();
    // Two links per entry; no docs: the name is text.
    expect(
      [...panel.querySelectorAll("li")].map((li) =>
        [...li.querySelectorAll("a")].map((a) => a.textContent),
      ),
    ).toEqual([
      ["alpha", "line 1"],
      ["beta", "line 5"],
      ["bravo", "line 11"],
      ["line 16"],
    ]);
  });

  it.each([
    ["no outline", undefined],
    ["an empty outline", []],
  ])("%s: off, with the reason, said on use", (_, list) => {
    const { root, button, panel, said } = mount(list);
    expect(button.textContent).toBe("Outline  ▾");
    expect(button.getAttribute("aria-disabled")).toBe("true");
    expect(button.dataset.tip).toBe(noOutline);
    const why = button.getAttribute("aria-describedby");
    expect(root.querySelector(`[id="${why}"]`)?.textContent).toBe(noOutline);
    button.click();
    expect(panel.hidden).toBe(true);
    expect(said).toEqual([noOutline]);
  });

  it("off with another reason: that one, in the tip and said", () => {
    const { root, button, said } = mount(undefined, undefined, outlineLoading);
    expect(button.dataset.tip).toBe(outlineLoading);
    const why = button.getAttribute("aria-describedby");
    expect(root.querySelector(`[id="${why}"]`)?.textContent).toBe(
      outlineLoading,
    );
    button.click();
    expect(said).toEqual([outlineLoading]);
  });

  it("opens on the entry around the cursor, its line link focused", () => {
    const { button, panel } = mount(entries, 12);
    button.click();
    expect(panel.hidden).toBe(false);
    expect(button.getAttribute("aria-expanded")).toBe("true");
    expect(focused()).toBe("line 11");
    const cur = panel.querySelectorAll('[aria-current="location"]');
    expect([...cur].map((a) => a.textContent)).toEqual(["line 11"]);
    expect(cur[0]?.closest("li")?.classList.contains("outline-current")).toBe(
      true,
    );
  });

  it("no cursor: the first entry; down on the button opens", () => {
    const { button, panel } = mount(entries);
    button.focus();
    key("ArrowDown");
    expect(panel.hidden).toBe(false);
    expect(focused()).toBe("line 1");
  });

  it("arrows, Home, End: same column, round the ends", () => {
    const { button } = mount(entries, 6);
    button.click();
    expect(focused()).toBe("line 5");
    key("ArrowDown");
    expect(focused()).toBe("line 11");
    key("ArrowLeft");
    expect(focused()).toBe("bravo");
    key("ArrowUp");
    expect(focused()).toBe("beta");
    key("End");
    // No docs link: the line link.
    expect(focused()).toBe("line 16");
    key("ArrowDown");
    expect(focused()).toBe("line 1");
    key("ArrowLeft");
    key("ArrowUp");
    expect(focused()).toBe("line 16");
    key("Home");
    key("ArrowLeft");
    expect(focused()).toBe("alpha");
    key("ArrowRight");
    expect(focused()).toBe("line 1");
  });

  describe("letters", () => {
    beforeEach(() => vi.useFakeTimers());
    afterEach(() => vi.useRealTimers());
    const pause = () => vi.advanceTimersByTime(typeAheadDelay + 1);

    it("first letters jump; the same letter again goes on", () => {
      const { button } = mount(entries, 1);
      button.click();
      key("b");
      expect(focused()).toBe("line 5");
      key("b");
      expect(focused()).toBe("line 11");
      pause();
      key("G");
      expect(focused()).toBe("line 16");
      pause();
      // Nothing starts with it: no move.
      key("z");
      expect(focused()).toBe("line 16");
    });

    it("letters close together make a word", () => {
      const { button } = mount(entries, 1);
      button.click();
      key("b");
      key("r");
      expect(focused()).toBe("line 11");
    });
  });

  it("Esc closes, focus back to the button", () => {
    const { button, panel } = mount(entries, 1);
    button.click();
    key("Escape");
    expect(panel.hidden).toBe(true);
    expect(document.activeElement).toBe(button);
  });

  it("a line link: closed, the jump told", () => {
    const { button, panel, lines } = mount(entries, 1);
    button.click();
    panel.querySelectorAll<HTMLAnchorElement>(".outline-line")[1]?.click();
    expect(panel.hidden).toBe(true);
    expect(lines).toEqual([5]);
  });

  it("another page: closed", async () => {
    const { button, panel } = mount(entries, 1);
    button.click();
    window.history.pushState(null, "", "/tok/src/tree/B.hs");
    window.dispatchEvent(new PopStateEvent("popstate"));
    await vi.waitFor(() => expect(panel.hidden).toBe(true));
  });

  it("the outline goes away: closed and off", () => {
    const { button, panel, setEs } = mount(entries, 1);
    button.click();
    setEs(undefined);
    expect(panel.hidden).toBe(true);
    expect(button.getAttribute("aria-disabled")).toBe("true");
  });
});
