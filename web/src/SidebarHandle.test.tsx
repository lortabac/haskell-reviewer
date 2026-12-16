import { createSignal } from "solid-js";
import { render } from "solid-js/web";
import { afterEach, describe, expect, it, vi } from "vitest";
import { Frame } from "./Frame";
import { deadZonePx, keySaveMs } from "./SidebarHandle";

let dispose: (() => void) | undefined;

// The --sidebar-width set on the frame (read from the attribute: lint
// bans .style).
const cssWidth = (frame: Element): string =>
  /--sidebar-width:\s*([^;]+)/
    .exec(frame.getAttribute("style") ?? "")?.[1]
    ?.trim() ?? "";

// A frame `framePx` wide (1440: max 45rem at 16px). The sidebar is as
// wide as the CSS makes it: --sidebar-width, at most half the frame;
// 0 while hidden.
function mount(
  width = 18,
  framePx = 1440,
): {
  frame: HTMLElement;
  handle: HTMLElement;
  saved: number[];
  setWidth: (w: number) => void;
  setHidden: (h: boolean) => void;
  setFramePx: (px: number) => void;
} {
  const saved: number[] = [];
  const [w, setW] = createSignal(width);
  const [hidden, setHidden] = createSignal(false);
  let px = framePx;
  // A plain copy for the mock below (not a tracked read).
  let isHidden = false;
  const root = document.createElement("div");
  document.body.append(root);
  vi.spyOn(HTMLElement.prototype, "clientWidth", "get").mockImplementation(
    function (this: HTMLElement) {
      return this.classList.contains("frame") ? px : 0;
    },
  );
  vi.spyOn(HTMLElement.prototype, "getBoundingClientRect").mockImplementation(
    function (this: HTMLElement) {
      if (this.id !== "frame-sidebar" || isHidden) return new DOMRect();
      const frame = this.closest<HTMLElement>(".frame");
      const rem = Number.parseFloat(frame ? cssWidth(frame) : "");
      return new DOMRect(0, 0, Math.min(rem * 16, px / 2), 100);
    },
  );
  dispose = render(
    () => (
      <Frame
        sidebar={<p>tree</p>}
        sidebarHidden={hidden()}
        sidebarWidth={w()}
        onSidebarWidth={(x) => {
          saved.push(x);
          setW(x);
        }}
      >
        hello
      </Frame>
    ),
    root,
  );
  const frame = root.querySelector<HTMLElement>(".frame");
  const handle = root.querySelector<HTMLElement>('[role="separator"]');
  if (frame === null || handle === null) throw new Error("no handle");
  // happy-dom may lack pointer capture.
  handle.setPointerCapture = () => undefined;
  handle.releasePointerCapture = () => undefined;
  handle.hasPointerCapture = () => false;
  return {
    frame,
    handle,
    saved,
    setWidth: setW,
    setHidden: (h) => {
      isHidden = h;
      setHidden(h);
    },
    setFramePx: (n) => (px = n),
  };
}

const key = (el: HTMLElement, k: string, shiftKey = false): void => {
  el.dispatchEvent(
    new KeyboardEvent("keydown", { key: k, shiftKey, bubbles: true }),
  );
};

const pointer = (el: HTMLElement, type: string, clientX: number): void => {
  el.dispatchEvent(
    new PointerEvent(type, {
      bubbles: true,
      button: 0,
      isPrimary: true,
      pointerId: 1,
      clientX,
    }),
  );
};

afterEach(() => {
  vi.useRealTimers();
  vi.restoreAllMocks();
  dispose?.();
  dispose = undefined;
  document.documentElement.removeAttribute("data-resizing");
  document.body.replaceChildren();
});

describe("SidebarHandle", () => {
  it("is a labelled separator, in rem, inside the sidebar", () => {
    const { frame, handle } = mount(22.5);
    expect(handle.closest("nav")?.id).toBe("frame-sidebar");
    expect(handle.getAttribute("aria-orientation")).toBe("vertical");
    expect(handle.getAttribute("aria-label")).toBe("Sidebar width");
    expect(handle.getAttribute("aria-controls")).toBe("frame-sidebar");
    expect(handle.getAttribute("tabindex")).toBe("0");
    expect(handle.getAttribute("aria-valuemin")).toBe("12");
    expect(handle.getAttribute("aria-valuemax")).toBe("45");
    expect(handle.getAttribute("aria-valuenow")).toBe("22.5");
    expect(handle.getAttribute("aria-valuetext")).toBe("22.5 rem");
    // Frame sets the width the CSS uses.
    expect(cssWidth(frame)).toBe("22.5rem");
  });

  it("no handle without onSidebarWidth", () => {
    const root = document.createElement("div");
    document.body.append(root);
    dispose = render(() => <Frame sidebarWidth={20}>x</Frame>, root);
    expect(root.querySelector('[role="separator"]')).toBeNull();
    const frame = root.querySelector(".frame");
    expect(frame && cssWidth(frame)).toBe("20rem");
  });

  it("arrows: shown at once, saved once after the last key", () => {
    vi.useFakeTimers();
    const { frame, handle, saved } = mount(18);
    key(handle, "ArrowRight");
    key(handle, "ArrowRight");
    key(handle, "ArrowRight", true);
    expect(cssWidth(frame)).toBe("24rem");
    expect(handle.getAttribute("aria-valuenow")).toBe("24");
    expect(saved).toEqual([]);
    vi.advanceTimersByTime(keySaveMs - 1);
    expect(saved).toEqual([]);
    vi.advanceTimersByTime(1);
    expect(saved).toEqual([24]);
  });

  it("keys from the shown width, not the saved one", () => {
    vi.useFakeTimers();
    // Saved 40, but the window shows only 30.
    const { handle, saved } = mount(40, 960);
    key(handle, "ArrowLeft");
    vi.advanceTimersByTime(keySaveMs);
    expect(saved).toEqual([29]);
  });

  it("Home: 12; End: half the frame; other keys pass", () => {
    vi.useFakeTimers();
    const { handle, saved } = mount(18);
    key(handle, "Home");
    expect(handle.getAttribute("aria-valuenow")).toBe("12");
    key(handle, "End");
    expect(handle.getAttribute("aria-valuenow")).toBe("45");
    const up = new KeyboardEvent("keydown", {
      key: "ArrowUp",
      bubbles: true,
      cancelable: true,
    });
    handle.dispatchEvent(up);
    expect(up.defaultPrevented).toBe(false);
    vi.advanceTimersByTime(keySaveMs);
    expect(saved).toEqual([45]);
  });

  it("blur saves a pending key at once", () => {
    vi.useFakeTimers();
    const { handle, saved } = mount(18);
    key(handle, "ArrowLeft");
    handle.dispatchEvent(new FocusEvent("blur"));
    expect(saved).toEqual([17]);
    vi.advanceTimersByTime(keySaveMs);
    expect(saved).toEqual([17]);
  });

  it("drag: follows the pointer, saved once at the end", () => {
    vi.useFakeTimers();
    const { frame, handle, saved } = mount(18);
    pointer(handle, "pointerdown", 300);
    expect(document.documentElement.hasAttribute("data-resizing")).toBe(true);
    pointer(handle, "pointermove", 350);
    pointer(handle, "pointermove", 400);
    vi.advanceTimersByTime(50);
    expect(cssWidth(frame)).toBe("24.25rem");
    expect(saved).toEqual([]);
    pointer(handle, "pointerup", 400);
    expect(saved).toEqual([24.25]);
    expect(document.documentElement.hasAttribute("data-resizing")).toBe(false);
    handle.dispatchEvent(new Event("lostpointercapture"));
    expect(saved).toEqual([24.25]);
  });

  it("two clicks without a move keep a saved width the window cuts", () => {
    // 985px: half is 30.78125rem, not a 1/16 step; 40 is saved.
    const { handle, saved } = mount(40, 985);
    pointer(handle, "pointerdown", 300.5);
    pointer(handle, "pointerup", 300.5);
    pointer(handle, "pointerdown", 300.5);
    pointer(handle, "pointerup", 300.5);
    expect(saved).toEqual([]);
  });

  it("a double-click saves only 18, not the clicks before it", () => {
    const { handle, saved } = mount(40, 985);
    for (let i = 0; i < 2; i++) {
      pointer(handle, "pointerdown", 300);
      pointer(handle, "pointerup", 300);
    }
    handle.dispatchEvent(new MouseEvent("dblclick", { bubbles: true }));
    expect(saved).toEqual([18]);
  });

  it("a tap that drifts less than the dead zone is not a drag", () => {
    vi.useFakeTimers();
    const { frame, handle, saved } = mount(40, 985);
    pointer(handle, "pointerdown", 300);
    pointer(handle, "pointermove", 300 + deadZonePx - 1);
    vi.advanceTimersByTime(50);
    pointer(handle, "pointerup", 300 + deadZonePx - 1);
    expect(saved).toEqual([]);
    expect(cssWidth(frame)).toBe("40rem");
    // At the dead zone it is a drag.
    pointer(handle, "pointerdown", 300);
    pointer(handle, "pointermove", 300 - 16);
    vi.advanceTimersByTime(50);
    pointer(handle, "pointerup", 300 - 16);
    expect(saved).toEqual([29.75]);
  });

  it("pointercancel puts the old width back, no save", () => {
    vi.useFakeTimers();
    const { frame, handle, saved } = mount(20);
    pointer(handle, "pointerdown", 300);
    pointer(handle, "pointermove", 400);
    vi.advanceTimersByTime(50);
    expect(cssWidth(frame)).toBe("26.25rem");
    pointer(handle, "pointercancel", 400);
    expect(cssWidth(frame)).toBe("20rem");
    handle.dispatchEvent(new Event("lostpointercapture"));
    expect(saved).toEqual([]);
  });

  it("the max is half the frame, down to 1/16", () => {
    vi.useFakeTimers();
    const { handle, saved } = mount(18, 985);
    expect(handle.getAttribute("aria-valuemax")).toBe("30.75");
    key(handle, "End");
    vi.advanceTimersByTime(keySaveMs);
    expect(saved).toEqual([30.75]);
  });

  it("End stops at 400 on a huge frame", () => {
    vi.useFakeTimers();
    const { handle, saved } = mount(18, 20000);
    expect(handle.getAttribute("aria-valuemax")).toBe("400");
    key(handle, "End");
    vi.advanceTimersByTime(keySaveMs);
    expect(saved).toEqual([400]);
  });

  it("measured again on focus and when the sidebar shows again", () => {
    vi.useFakeTimers();
    const { handle, setHidden, setFramePx } = mount(40);
    expect(handle.getAttribute("aria-valuenow")).toBe("40");
    // The frame gets narrower with no window resize (a scroll bar).
    setFramePx(960);
    handle.dispatchEvent(new FocusEvent("focus"));
    expect(handle.getAttribute("aria-valuemax")).toBe("30");
    expect(handle.getAttribute("aria-valuenow")).toBe("30");
    setFramePx(1440);
    setHidden(true);
    vi.advanceTimersByTime(50);
    setHidden(false);
    vi.advanceTimersByTime(50);
    expect(handle.getAttribute("aria-valuemax")).toBe("45");
    expect(handle.getAttribute("aria-valuenow")).toBe("40");
  });

  it("a pending key is saved on pagehide", () => {
    vi.useFakeTimers();
    const { handle, saved } = mount(18);
    key(handle, "ArrowRight");
    window.dispatchEvent(new Event("pagehide"));
    expect(saved).toEqual([19]);
  });

  it("Esc during a drag puts the old width back, no save", () => {
    vi.useFakeTimers();
    const { frame, handle, saved } = mount(20);
    pointer(handle, "pointerdown", 300);
    pointer(handle, "pointermove", 500);
    vi.advanceTimersByTime(50);
    expect(cssWidth(frame)).toBe("32.5rem");
    document.dispatchEvent(
      new KeyboardEvent("keydown", { key: "Escape", bubbles: true }),
    );
    expect(cssWidth(frame)).toBe("20rem");
    pointer(handle, "pointerup", 500);
    expect(saved).toEqual([]);
  });

  it("double-click: back to 18, saved", () => {
    const { frame, handle, saved } = mount(30);
    handle.dispatchEvent(new MouseEvent("dblclick", { bubbles: true }));
    expect(saved).toEqual([18]);
    expect(cssWidth(frame)).toBe("18rem");
  });

  it("a new saved width (late GET) moves the sidebar", () => {
    const { frame, setWidth } = mount(18);
    setWidth(26);
    expect(cssWidth(frame)).toBe("26rem");
  });
});
