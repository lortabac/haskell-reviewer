import { render } from "solid-js/web";
import { afterEach, describe, expect, it, vi } from "vitest";
import { CopyButton } from "./CopyButton";
import { KeysContext, type KeysApi } from "../keys/KeysProvider";
import { CopyLocation } from "./CopyLocation";

afterEach(() => {
  document.body.replaceChildren();
  vi.unstubAllGlobals();
});

describe("CopyButton", () => {
  it("has a name and no text; a press copies", async () => {
    const writeText = vi.fn(() => Promise.resolve());
    vi.stubGlobal("navigator", { clipboard: { writeText } });
    const root = document.createElement("div");
    document.body.append(root);
    render(
      () => <CopyButton text={() => "Data.Foo.bar"} label="Copy bar" />,
      root,
    );
    const b = root.querySelector("button");
    expect(b?.getAttribute("aria-label")).toBe("Copy bar");
    expect(b?.textContent).toBe("");
    b?.click();
    expect(writeText).toHaveBeenCalledWith("Data.Foo.bar");
    await vi.waitFor(() => expect(b?.dataset.state).toBe("copied"));
  });

  it("is an icon: an svg, no text; the tip is the name, then the key", () => {
    const root = document.createElement("div");
    document.body.append(root);
    render(
      () => (
        <CopyButton
          text={() => "x"}
          label="Copy x"
          keyHint={{ tip: "Key: y", shortcuts: "y" }}
        />
      ),
      root,
    );
    const b = root.querySelector("button");
    expect(b?.textContent).toBe("");
    expect(b?.querySelector('svg[aria-hidden="true"]')).not.toBeNull();
    expect(b?.getAttribute("data-tip")).toBe("Copy x\nKey: y");
  });

  it("no key: the tip is the name; the check goes after 1.5 s", async () => {
    const writeText = vi.fn(() => Promise.resolve());
    vi.stubGlobal("navigator", { clipboard: { writeText } });
    const root = document.createElement("div");
    document.body.append(root);
    render(() => <CopyButton text={() => "x"} label="Copy x" />, root);
    const b = root.querySelector("button");
    expect(b?.getAttribute("data-tip")).toBe("Copy x");
    vi.useFakeTimers({ toFake: ["setTimeout", "clearTimeout"] });
    try {
      b?.click();
      await vi.waitFor(() => expect(b?.dataset.state).toBe("copied"));
      vi.advanceTimersByTime(1500);
      expect(b?.dataset.state).toBeUndefined();
    } finally {
      vi.useRealTimers();
    }
  });

  it("a normal button keeps its mousedown", () => {
    const root = document.createElement("div");
    document.body.append(root);
    render(() => <CopyButton text={() => "x"} label="Copy x" />, root);
    const e = new MouseEvent("mousedown", { bubbles: true, cancelable: true });
    root.querySelector("button")?.dispatchEvent(e);
    expect(e.defaultPrevented).toBe(false);
  });

  it("tabindex for the mouse-only ones", () => {
    const root = document.createElement("div");
    document.body.append(root);
    render(
      () => <CopyButton text={() => "x"} label="Copy x" mouseOnly />,
      root,
    );
    const b = root.querySelector("button");
    expect(b?.getAttribute("tabindex")).toBe("-1");
    expect(b?.getAttribute("aria-hidden")).toBe("true");
    // A press must not take focus.
    const e = new MouseEvent("mousedown", { bubbles: true, cancelable: true });
    b?.dispatchEvent(e);
    expect(e.defaultPrevented).toBe(true);
  });
});

describe("CopyLocation", () => {
  it("mousedown is prevented, so focus and selection stay", () => {
    const root = document.createElement("div");
    document.body.append(root);
    const keys = {
      location: () => () => "x",
      copyLocation: () => Promise.resolve(false),
    } as unknown as KeysApi;
    render(
      () => (
        <KeysContext.Provider value={keys}>
          <CopyLocation />
        </KeysContext.Provider>
      ),
      root,
    );
    const e = new MouseEvent("mousedown", { bubbles: true, cancelable: true });
    root.querySelector("button")?.dispatchEvent(e);
    expect(e.defaultPrevented).toBe(true);
  });

  it("is an icon with a tip; the check shows after a copy", async () => {
    const root = document.createElement("div");
    document.body.append(root);
    const keys = {
      location: () => () => "x",
      copyLocation: () => Promise.resolve(true),
    } as unknown as KeysApi;
    render(
      () => (
        <KeysContext.Provider value={keys}>
          <CopyLocation />
        </KeysContext.Provider>
      ),
      root,
    );
    const b = root.querySelector("button");
    expect(b?.textContent).toBe("");
    expect(b?.getAttribute("aria-label")).toBe("Copy location");
    expect(b?.getAttribute("data-tip")).toBe("Copy location");
    b?.click();
    await vi.waitFor(() => expect(b?.dataset.state).toBe("copied"));
  });

  it("no check when nothing was copied", async () => {
    const root = document.createElement("div");
    document.body.append(root);
    const p = Promise.resolve(false);
    const keys = {
      location: () => () => "x",
      copyLocation: () => p,
    } as unknown as KeysApi;
    render(
      () => (
        <KeysContext.Provider value={keys}>
          <CopyLocation />
        </KeysContext.Provider>
      ),
      root,
    );
    const b = root.querySelector("button");
    b?.click();
    await p;
    await Promise.resolve();
    expect(b?.dataset.state).toBeUndefined();
  });

  it("is off with no location (no provider): the reason in a tip", () => {
    const root = document.createElement("div");
    document.body.append(root);
    render(() => <CopyLocation />, root);
    const b = root.querySelector("button");
    expect(b?.getAttribute("aria-disabled")).toBe("true");
    expect(b?.getAttribute("data-tip")).toBe(
      "Copy location\nNo location here.",
    );
    const why = b?.getAttribute("aria-describedby") ?? "";
    expect(document.getElementById(why)?.textContent).toBe("No location here.");
  });
});
