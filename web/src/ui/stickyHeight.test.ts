import { afterEach, describe, expect, it, vi } from "vitest";
import { trackHeight } from "./stickyHeight";

afterEach(() => vi.unstubAllGlobals());

describe("trackHeight", () => {
  it("does nothing without ResizeObserver", () => {
    vi.stubGlobal("ResizeObserver", undefined);
    const host = document.createElement("div");
    const stop = trackHeight(document.createElement("p"), host, "--h");
    expect(host.getAttribute("style")).toBeNull();
    stop();
  });

  it("sets the height on each resize, until stopped", () => {
    let cb: ResizeObserverCallback = () => {};
    const unobserve = vi.fn();
    vi.stubGlobal(
      "ResizeObserver",
      class {
        constructor(f: ResizeObserverCallback) {
          cb = f;
        }
        observe() {}
        unobserve = unobserve;
        disconnect() {}
      },
    );
    const host = document.createElement("div");
    const el = document.createElement("p");
    const stop = trackHeight(el, host, "--h");
    cb(
      [
        {
          target: el,
          borderBoxSize: [{ blockSize: 31.5, inlineSize: 100 }],
        } as unknown as ResizeObserverEntry,
      ],
      {} as ResizeObserver,
    );
    expect(host.getAttribute("style")).toBe("--h: 31.5px;");
    stop();
    expect(unobserve).toHaveBeenCalledWith(el);
  });
});
