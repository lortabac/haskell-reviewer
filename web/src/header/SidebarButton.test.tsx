// Hiding the sidebar (D-363).
import { afterEach, describe, expect, it, vi } from "vitest";
import { fixture, stubFetch } from "../../test/fixtures";
import { mountAppAt, unmountApp } from "../../test/mount";
import { defaultPrefs } from "../api/prefs";

afterEach(() => {
  unmountApp();
  vi.restoreAllMocks();
});

const button = () =>
  document.querySelector<HTMLButtonElement>('[data-slot="panel"]');
const nav = () => document.querySelector<HTMLElement>("#frame-sidebar");
const status = () => document.querySelector(".keys-status")?.textContent;

function mount(prefs = defaultPrefs) {
  const fetch = stubFetch({
    "/tok/api/prefs": [200, prefs],
    "/tok/api/files/tree": [200, fixture("files")],
  });
  mountAppAt("/tok/", prefs);
  return fetch;
}

function press(key: string): void {
  (document.activeElement ?? document.body).dispatchEvent(
    new KeyboardEvent("keydown", {
      key,
      code: `Key${key.toUpperCase()}`,
      bubbles: true,
      cancelable: true,
    }),
  );
}

describe("SidebarButton", () => {
  it("first in the header, named Sidebar, controls the nav", () => {
    mount();
    const b = button();
    expect(document.querySelector("header [data-slot]")).toBe(b);
    expect(b?.getAttribute("aria-label")).toBe("Sidebar");
    expect(b?.getAttribute("aria-expanded")).toBe("true");
    expect(b?.getAttribute("aria-controls")).toBe(nav()?.id);
    expect(b?.getAttribute("data-tip")).toBe("Hide the sidebar.\nKey: t");
    expect(b?.getAttribute("aria-keyshortcuts")).toBe("t");
  });

  it("a click hides the sidebar and saves it; again shows it", () => {
    const fetch = mount();
    button()?.click();
    expect(nav()?.hidden).toBe(true);
    expect(button()?.getAttribute("aria-expanded")).toBe("false");
    expect(button()?.getAttribute("data-tip")).toBe(
      "Show the sidebar.\nKey: t",
    );
    const calls = fetch.mock.calls as unknown as [string, RequestInit][];
    const post = calls.find(([u, i]) => u === "/tok/api/prefs" && i?.body);
    expect(JSON.parse(post?.[1].body as string)).toEqual({
      sidebarHidden: true,
    });
    button()?.click();
    expect(nav()?.hidden).toBe(false);
  });

  it("hidden from the start when the pref says so", () => {
    mount({ ...defaultPrefs, sidebarHidden: true });
    expect(nav()?.hidden).toBe(true);
    expect(button()?.getAttribute("aria-expanded")).toBe("false");
  });

  it("t toggles it and says so; focus in the sidebar goes to main", async () => {
    mount();
    await vi.waitFor(() =>
      expect(nav()?.querySelector("button, a")).not.toBeNull(),
    );
    nav()?.querySelector<HTMLElement>("button, a")?.focus();
    press("t");
    expect(nav()?.hidden).toBe(true);
    expect(document.activeElement?.id).toBe("main");
    expect(status()).toBe("Sidebar hidden.");
    press("t");
    expect(nav()?.hidden).toBe(false);
    expect(status()).toBe("Sidebar shown.");
  });
});
