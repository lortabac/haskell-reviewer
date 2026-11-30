import { render } from "solid-js/web";
import { afterEach, describe, expect, it, vi } from "vitest";
import { Frame } from "./Frame";

let dispose: (() => void) | undefined;

function mount(): HTMLElement {
  const root = document.createElement("div");
  document.body.append(root);
  dispose = render(
    () => <Frame notices={<p class="note">note</p>}>hello</Frame>,
    root,
  );
  return root;
}

afterEach(() => {
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
  dispose?.();
  document.body.replaceChildren();
});

describe("Frame", () => {
  it("has the landmarks", () => {
    const root = mount();
    expect(root.querySelector("header")?.textContent).toContain(
      "haskell-reviewer",
    );
    const nav = root.querySelector("nav");
    expect(nav?.getAttribute("aria-label")).toBe("Project");
    const main = root.querySelector("main");
    expect(main?.id).toBe("main");
    // The connection notices (empty), the notices, then the page.
    expect(main?.textContent).toBe("notehello");
    expect(main?.children[1]?.className).toBe("note");
  });

  it("the header slots in order (D-363)", () => {
    const root = document.createElement("div");
    document.body.append(root);
    dispose = render(
      () => (
        <Frame
          panel={<button data-slot="panel">p</button>}
          views={<nav data-slot="views">v</nav>}
          revisions={<div data-slot="revs">r</div>}
          sides={<div data-slot="sides">s</div>}
          search={<span>search</span>}
          status={<p class="extra-status">x</p>}
          controls={<button data-slot="copy">c</button>}
        >
          hello
        </Frame>
      ),
      root,
    );
    const slots = [...root.querySelectorAll<HTMLElement>("header [data-slot]")];
    expect(slots.map((e) => e.dataset.slot)).toEqual([
      "panel",
      "name",
      "views",
      "revs",
      "sides",
      "search",
      "status",
      "copy",
    ]);
    // The status lines: indexing and the extra ones. The connection
    // notices are at the top of main, read in full.
    const status = root.querySelector('[data-slot="status"]');
    expect(status?.querySelector(".indexing-status")).not.toBeNull();
    expect(status?.querySelector(".extra-status")).not.toBeNull();
    expect(status?.querySelector(".connection-notices")).toBeNull();
    expect(root.querySelector("main")?.firstElementChild?.className).toBe(
      "connection-notices",
    );
  });

  it("sidebarHidden hides the sidebar nav", () => {
    const root = document.createElement("div");
    document.body.append(root);
    dispose = render(() => <Frame sidebarHidden>hello</Frame>, root);
    expect(root.querySelector("nav")?.hidden).toBe(true);
    expect(root.querySelector(".frame-no-sidebar")).not.toBeNull();
  });

  it("skip link comes first and focuses main", () => {
    const root = mount();
    const first = root.querySelector("a, button, input");
    expect(first?.getAttribute("href")).toBe("#main");
    if (!(first instanceof HTMLElement)) throw new Error("no skip link");
    first.click();
    expect(document.activeElement).toBe(root.querySelector("main"));
  });

  it("--header-height follows the header's real height", () => {
    const observers: (() => void)[] = [];
    vi.stubGlobal(
      "ResizeObserver",
      class {
        constructor(cb: () => void) {
          observers.push(cb);
        }
        observe(): void {}
        disconnect(): void {}
      },
    );
    const root = mount();
    const header = root.querySelector("header");
    if (header === null) throw new Error("no header");
    vi.spyOn(header, "getBoundingClientRect").mockReturnValue(
      new DOMRect(0, 0, 300, 120),
    );
    for (const cb of observers) cb();
    const frame = root.querySelector<HTMLElement>(".frame");
    expect(frame?.getAttribute("style")).toContain("--header-height: 120px");
  });
});
