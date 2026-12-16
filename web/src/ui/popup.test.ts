// The popup under a button (D-364).
import { createRoot } from "solid-js";
import { afterEach, describe, expect, it, vi } from "vitest";
import { createPopup, keepInWindow, type Popup, shiftFor } from "./popup";

let dispose: (() => void) | undefined;

afterEach(() => {
  dispose?.();
  dispose = undefined;
  document.body.replaceChildren();
  vi.restoreAllMocks();
});

function make(): {
  popup: Popup;
  wrap: HTMLElement;
  button: HTMLElement;
  panel: HTMLElement;
  inner: HTMLElement;
} {
  const wrap = document.createElement("div");
  const button = document.createElement("button");
  const panel = document.createElement("div");
  const inner = document.createElement("button");
  panel.append(inner);
  wrap.append(button, panel);
  document.body.append(wrap);
  const popup = createRoot((d) => {
    dispose = d;
    const p = createPopup();
    p.attach(wrap, button, panel);
    return p;
  });
  return { popup, wrap, button, panel, inner };
}

describe("createPopup", () => {
  it("a press outside closes it, focus left alone", () => {
    const { popup, inner } = make();
    popup.show();
    inner.focus();
    const out = document.createElement("p");
    document.body.append(out);
    out.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    expect(popup.open()).toBe(false);
  });

  it("a press inside keeps it open", () => {
    const { popup, inner } = make();
    popup.show();
    inner.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    expect(popup.open()).toBe(true);
  });

  it("Esc closes it, focus back to the button, Esc taken", () => {
    const { popup, button, inner } = make();
    popup.show();
    inner.focus();
    const e = new KeyboardEvent("keydown", {
      key: "Escape",
      bubbles: true,
      cancelable: true,
    });
    inner.dispatchEvent(e);
    expect(e.defaultPrevented).toBe(true);
    expect(popup.open()).toBe(false);
    expect(document.activeElement).toBe(button);
  });

  it("Esc with focus outside (Safari: a clicked button isn't focused) closes it", () => {
    const { popup } = make();
    popup.show();
    const e = new KeyboardEvent("keydown", {
      key: "Escape",
      bubbles: true,
      cancelable: true,
    });
    document.body.dispatchEvent(e);
    expect(e.defaultPrevented).toBe(true);
    expect(popup.open()).toBe(false);
  });

  it("a new window width closes it; a height-only resize doesn't", () => {
    const { popup } = make();
    let w = 1000;
    vi.spyOn(window, "innerWidth", "get").mockImplementation(() => w);
    popup.show();
    window.dispatchEvent(new Event("resize"));
    expect(popup.open()).toBe(true);
    w = 900;
    window.dispatchEvent(new Event("resize"));
    expect(popup.open()).toBe(false);
  });

  it("Esc is taken whole: other listeners don't see it", () => {
    const { popup } = make();
    const out = document.createElement("input");
    document.body.append(out);
    let seen = false;
    out.addEventListener("keydown", () => (seen = true));
    popup.show();
    out.dispatchEvent(
      new KeyboardEvent("keydown", {
        key: "Escape",
        bubbles: true,
        cancelable: true,
      }),
    );
    expect(popup.open()).toBe(false);
    expect(seen).toBe(false);
  });

  it("Safari's composition end (keyCode 229) is not ours", () => {
    const { popup } = make();
    popup.show();
    document.body.dispatchEvent(
      new KeyboardEvent("keydown", {
        key: "Escape",
        keyCode: 229,
        bubbles: true,
        cancelable: true,
      }),
    );
    expect(popup.open()).toBe(true);
  });

  it("Esc while closed: not ours", () => {
    const { button } = make();
    const e = new KeyboardEvent("keydown", {
      key: "Escape",
      bubbles: true,
      cancelable: true,
    });
    button.dispatchEvent(e);
    expect(e.defaultPrevented).toBe(false);
  });

  it("focus leaving the wrapper closes it; no relatedTarget (WebKit) doesn't", () => {
    const { popup, inner } = make();
    popup.show();
    inner.dispatchEvent(
      new FocusEvent("focusout", { bubbles: true, relatedTarget: null }),
    );
    expect(popup.open()).toBe(true);
    inner.dispatchEvent(
      new FocusEvent("focusout", {
        bubbles: true,
        relatedTarget: document.body,
      }),
    );
    expect(popup.open()).toBe(false);
  });

  it("marks the wrapper while open", () => {
    const { popup, wrap } = make();
    popup.show();
    expect(wrap.hasAttribute("data-popup-open")).toBe(true);
    popup.close();
    expect(wrap.hasAttribute("data-popup-open")).toBe(false);
  });

  it("moved left when it would leave the window, right when past the left edge", () => {
    vi.spyOn(window, "requestAnimationFrame").mockImplementation((cb) => {
      cb(0);
      return 0;
    });
    vi.spyOn(document.documentElement, "clientWidth", "get").mockReturnValue(
      1000,
    );
    const { popup, panel } = make();
    const box = (left: number, right: number) =>
      vi
        .spyOn(panel, "getBoundingClientRect")
        .mockReturnValue(new DOMRect(left, 0, right - left, 10));
    box(900, 1100);
    popup.show();
    expect(panel.getAttribute("style")).toContain("--popup-shift: -108px");
    popup.close();
    box(-50, 100);
    popup.show();
    expect(panel.getAttribute("style")).toContain("--popup-shift: 58px");
    popup.close();
    box(100, 300);
    popup.show();
    expect(panel.getAttribute("style")).toContain("--popup-shift: 0px");
  });
});

describe("shiftFor", () => {
  it("0 when it fits, negative past the right, clamped at the left", () => {
    expect(shiftFor({ left: 100, right: 300 }, 1000, 8)).toBe(0);
    expect(shiftFor({ left: 900, right: 1100 }, 1000, 8)).toBe(-108);
    expect(shiftFor({ left: -50, right: 100 }, 1000, 8)).toBe(58);
    // Wider than the window: the left margin wins.
    expect(shiftFor({ left: 20, right: 1100 }, 1000, 8)).toBe(-12);
  });
});

describe("keepInWindow", () => {
  it("sets room and shift, measures again on resize, stops on cleanup", () => {
    let win = 1000;
    vi.spyOn(document.documentElement, "clientWidth", "get").mockImplementation(
      () => win,
    );
    const panel = document.createElement("div");
    document.body.append(panel);
    let left = 900;
    vi.spyOn(panel, "getBoundingClientRect").mockImplementation(
      () => new DOMRect(left, 0, 200, 10),
    );
    const stop = createRoot((d) => {
      keepInWindow(panel);
      return d;
    });
    const style = () => panel.getAttribute("style") ?? "";
    expect(style()).toContain("--popup-room: 984px");
    expect(style()).toContain("--popup-shift: -108px");
    win = 500;
    left = 100;
    window.dispatchEvent(new Event("resize"));
    expect(style()).toContain("--popup-room: 484px");
    expect(style()).toContain("--popup-shift: 0px");
    stop();
    win = 300;
    window.dispatchEvent(new Event("resize"));
    expect(style()).toContain("--popup-room: 484px");
  });
});
