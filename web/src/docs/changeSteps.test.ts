import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { changeStops, stepChange } from "./changeSteps";

afterEach(() => {
  vi.restoreAllMocks();
  document.body.replaceChildren();
});

beforeEach(() => {
  HTMLElement.prototype.scrollIntoView = () => undefined;
});

// A page: a class with two methods (one changed), an unchanged value,
// a changed one, a type with a closed instance list (one changed),
// a hidden changed one, then the Removed block.
function el(
  tag: string,
  attrs: Record<string, string> = {},
  ...kids: (Node | string)[]
): HTMLElement {
  const e = document.createElement(tag);
  for (const [k, v] of Object.entries(attrs)) e.setAttribute(k, v);
  e.append(...kids);
  return e;
}

const decl = (id: string, changed: boolean, ...kids: Node[]) =>
  el(
    "section",
    {
      class: "decl",
      tabindex: "-1",
      id,
      ...(changed ? { "data-change": "" } : {}),
    },
    ...kids,
  );

const sub = (id: string, changed: boolean) =>
  el("li", {
    class: "subdecl",
    tabindex: "-1",
    id,
    ...(changed ? { "data-change": "" } : {}),
  });

function page(): HTMLElement {
  const root = el(
    "div",
    {},
    el("h1", { tabindex: "-1" }, "M"),
    decl("cls", true, el("ul", {}, sub("m1", false), sub("m2", true))),
    decl("plain", false),
    decl("val", true),
    decl(
      "typ",
      false,
      el(
        "details",
        { class: "decl-instances", "data-home": "7", "data-changes": "1" },
        el("summary", {}, "Instances (2, 1 changed)"),
      ),
    ),
    el("div", { hidden: "" }, decl("gone", true)),
    // The Removed block (D-408): a heading holding the button.
    el(
      "section",
      { class: "docs-removed" },
      el("h2", {}, el("button", { id: "rm", type: "button" }, "Removed")),
      el("div", { class: "disclosure-panel", hidden: "" }),
    ),
  );
  document.body.append(root);
  return root;
}

// Draws the list's items, as the page does when it opens.
function opener(): (d: HTMLDetailsElement) => void {
  return (d) => {
    d.open = true;
    d.append(decl("i1", false), decl("i2", true));
  };
}

const at = () => document.activeElement?.id;

describe("changeStops", () => {
  it("page order; hidden ones skipped; closed list and Removed last", () => {
    const root = page();
    expect(changeStops(root).map((e) => e.id || e.className)).toEqual([
      "cls",
      "m2",
      "val",
      "decl-instances",
      "rm",
    ]);
  });
});

describe("stepChange", () => {
  it("n from the heading: class, method, value, list item, Removed, end", () => {
    const root = page();
    root.querySelector<HTMLElement>("h1")?.focus();
    const open = opener();
    const ids: (string | undefined)[] = [];
    while (stepChange(root, 1, open)) ids.push(at());
    expect(ids).toEqual(["cls", "m2", "val", "i2", "rm"]);
    expect(root.querySelector("details.decl-instances")).toHaveProperty(
      "open",
      true,
    );
  });

  it("p goes back: method to its class, closed list to its last one", () => {
    const root = page();
    root.querySelector<HTMLElement>("#m2")?.focus();
    expect(stepChange(root, -1, opener())).toBe(true);
    expect(at()).toBe("cls");
    expect(stepChange(root, -1, opener())).toBe(false);
    root.querySelector<HTMLElement>("#rm")?.focus();
    expect(stepChange(root, -1, opener())).toBe(true);
    expect(at()).toBe("i2");
  });

  it("focus on a list's summary: n opens it, p goes to its home", () => {
    const root = page();
    const typ = root.querySelector<HTMLElement>("#typ");
    typ?.setAttribute("data-change", "");
    const summary = root.querySelector<HTMLElement>(
      "details.decl-instances > summary",
    );
    summary?.setAttribute("tabindex", "0");
    summary?.focus();
    expect(stepChange(root, -1, opener())).toBe(true);
    expect(at()).toBe("typ");
    summary?.focus();
    expect(stepChange(root, 1, opener())).toBe(true);
    expect(at()).toBe("i2");
  });

  it("focus on an open list's summary: n goes into it, p to the method above", () => {
    const root = page();
    const list = root.querySelector<HTMLDetailsElement>(
      "details.decl-instances",
    );
    if (list === null) throw new Error("no list");
    // A badged method of the home, above its list.
    list.before(el("ul", {}, sub("tm", true)));
    opener()(list);
    const summary = list.querySelector<HTMLElement>("summary");
    summary?.setAttribute("tabindex", "0");
    summary?.focus();
    expect(stepChange(root, 1, opener())).toBe(true);
    expect(at()).toBe("i2");
    summary?.focus();
    expect(stepChange(root, -1, opener())).toBe(true);
    expect(at()).toBe("tm");
  });

  it("focus on a link in an item: from that item", () => {
    const root = page();
    const val = root.querySelector<HTMLElement>("#val");
    const a = document.createElement("a");
    a.href = "#x";
    val?.append(a);
    a.focus();
    stepChange(root, -1, opener());
    expect(at()).toBe("m2");
  });

  it("no focus: from the top of the screen (fresh first step)", () => {
    const root = page();
    const tops: Record<string, number> = { cls: -300, m2: -100, val: 40 };
    for (const el of changeStops(root)) {
      el.getBoundingClientRect = () =>
        ({ top: tops[el.id] ?? 500, bottom: 0 }) as DOMRect;
    }
    stepChange(root, 1, opener());
    expect(at()).toBe("val");
    (document.activeElement as HTMLElement).blur();
    stepChange(root, -1, opener());
    expect(at()).toBe("m2");
  });

  it("a list drawn a frame later: focus then", async () => {
    const root = page();
    root.querySelector<HTMLElement>("#val")?.focus();
    const draw = opener();
    const late = (d: HTMLDetailsElement) => {
      requestAnimationFrame(() => draw(d));
    };
    expect(stepChange(root, 1, late)).toBe(true);
    await vi.waitFor(() => expect(at()).toBe("i2"));
  });
});
