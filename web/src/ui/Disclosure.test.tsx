import { render } from "solid-js/web";
import { afterEach, describe, expect, it } from "vitest";
import { buttonIn, Disclosure, openEnclosing } from "./Disclosure";

let dispose: (() => void) | undefined;

function mount(f: () => Element): HTMLElement {
  const root = document.createElement("div");
  document.body.append(root);
  dispose = render(f, root);
  return root;
}

afterEach(() => {
  dispose?.();
  document.body.replaceChildren();
});

const panelOf = (b: HTMLElement) =>
  document.getElementById(b.getAttribute("aria-controls") ?? "");

describe("Disclosure", () => {
  it("a heading holding the button, then the hidden panel", () => {
    const root = mount(
      () =>
        (
          <section>
            <Disclosure level={2} open={false} title="Added (3)">
              <p>inside</p>
            </Disclosure>
          </section>
        ) as Element,
    );
    const h2 = root.querySelector("section > h2")!;
    const b = h2.querySelector<HTMLElement>(":scope > button")!;
    expect(b.textContent).toBe("Added (3)");
    expect(b.getAttribute("type")).toBe("button");
    expect(b.getAttribute("aria-expanded")).toBe("false");
    const panel = panelOf(b)!;
    expect(panel.previousElementSibling).toBe(h2);
    expect(panel.classList.contains("disclosure-panel")).toBe(true);
    expect(panel.hasAttribute("hidden")).toBe(true);
    expect(panel.textContent).toBe("inside");
    expect(buttonIn(root.querySelector("section")!)).toBe(b);
  });

  it("a click opens and closes it; onToggle sees the new state", () => {
    const seen: [boolean, boolean][] = [];
    const root = mount(
      () =>
        (
          <div>
            <Disclosure
              level={4}
              open={false}
              title="t"
              onToggle={(o) => {
                // The panel is already shown or hidden.
                const p = root.querySelector(".disclosure-panel")!;
                seen.push([o, p.hasAttribute("hidden")]);
              }}
            />
          </div>
        ) as Element,
    );
    const b = root.querySelector<HTMLElement>("h4 > button")!;
    b.click();
    expect(b.getAttribute("aria-expanded")).toBe("true");
    expect(panelOf(b)!.hasAttribute("hidden")).toBe(false);
    b.click();
    expect(b.getAttribute("aria-expanded")).toBe("false");
    expect(seen).toEqual([
      [true, false],
      [false, true],
    ]);
  });

  it("open at first; extra button attributes", () => {
    const root = mount(
      () =>
        (
          <div>
            <Disclosure
              level={2}
              open={true}
              title="t"
              headingClass="row"
              panelClass="more"
              buttonAttrs={{ "data-tip": "why", "aria-describedby": "x" }}
            />
          </div>
        ) as Element,
    );
    const b = root.querySelector<HTMLElement>("h2.row > button")!;
    expect(b.getAttribute("aria-expanded")).toBe("true");
    expect(b.dataset.tip).toBe("why");
    expect(b.getAttribute("aria-describedby")).toBe("x");
    const panel = panelOf(b)!;
    expect(panel.className).toBe("disclosure-panel more");
    expect(panel.hasAttribute("hidden")).toBe(false);
  });

  it("find in page (beforematch) opens it", () => {
    const toggles: boolean[] = [];
    const root = mount(
      () =>
        (
          <div>
            <Disclosure
              level={2}
              open={false}
              title="t"
              onToggle={(o) => toggles.push(o)}
            />
          </div>
        ) as Element,
    );
    const b = root.querySelector<HTMLElement>("h2 > button")!;
    panelOf(b)!.dispatchEvent(new Event("beforematch"));
    expect(b.getAttribute("aria-expanded")).toBe("true");
    expect(panelOf(b)!.hasAttribute("hidden")).toBe(false);
    expect(toggles).toEqual([true]);
  });

  it("hidden=until-found where the browser has it", () => {
    const proto = HTMLElement.prototype as unknown as Record<string, unknown>;
    const had = "onbeforematch" in proto;
    if (!had) proto.onbeforematch = null;
    try {
      const root = mount(
        () =>
          (
            <div>
              <Disclosure level={2} open={false} title="t" />
            </div>
          ) as Element,
      );
      const p = root.querySelector(".disclosure-panel")!;
      expect(p.getAttribute("hidden")).toBe("until-found");
    } finally {
      if (!had) delete proto.onbeforematch;
    }
  });
});

describe("openEnclosing", () => {
  // A group holding a bundle holding an entry, both closed.
  function nested() {
    const root = mount(
      () =>
        (
          <section class="group">
            <Disclosure level={2} open={false} title="group">
              <section class="bundle">
                <Disclosure level={4} open={false} title="bundle">
                  <section class="entry" />
                </Disclosure>
              </section>
            </Disclosure>
          </section>
        ) as Element,
    );
    const [outer, inner] = [
      ...root.querySelectorAll<HTMLElement>("button"),
    ] as [HTMLElement, HTMLElement];
    return { root, outer, inner };
  }

  it("opens every closed panel around an element", () => {
    const { root, outer, inner } = nested();
    openEnclosing(root.querySelector(".entry")!);
    expect(outer.getAttribute("aria-expanded")).toBe("true");
    expect(inner.getAttribute("aria-expanded")).toBe("true");
  });

  it("a wrapper landed on doesn't open itself", () => {
    const { root, outer, inner } = nested();
    openEnclosing(root.querySelector(".bundle")!);
    expect(outer.getAttribute("aria-expanded")).toBe("true");
    expect(inner.getAttribute("aria-expanded")).toBe("false");
  });

  it("leaves an open panel open", () => {
    const { root, outer, inner } = nested();
    outer.click();
    openEnclosing(root.querySelector(".bundle")!);
    expect(outer.getAttribute("aria-expanded")).toBe("true");
    expect(inner.getAttribute("aria-expanded")).toBe("false");
  });
});
