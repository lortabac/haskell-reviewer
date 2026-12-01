// The ⋯ menu (D-364).
import { afterEach, describe, expect, it, vi } from "vitest";
import { stubFetch } from "../../test/fixtures";
import { mountAppAt, unmountApp } from "../../test/mount";
import { defaultPrefs } from "../api/prefs";

afterEach(() => {
  unmountApp();
  document.documentElement.removeAttribute("data-theme");
  vi.restoreAllMocks();
});

const button = () =>
  document.querySelector<HTMLButtonElement>('[data-slot="menu"] button');
const item = (name: string) =>
  [...document.querySelectorAll<HTMLElement>('[role^="menuitem"]')].find(
    (i) => i.textContent === name,
  );

function mount() {
  const fetch = stubFetch({ "/tok/api/prefs": [200, defaultPrefs] });
  mountAppAt("/tok/", defaultPrefs);
  return fetch;
}

const posts = (fetch: ReturnType<typeof stubFetch>) =>
  (fetch.mock.calls as unknown as [string, RequestInit | undefined][])
    .filter(
      ([url, init]) => url === "/tok/api/prefs" && init?.method === "POST",
    )
    .map(([, init]) => JSON.parse(init?.body as string) as unknown);

describe("SettingsMenu", () => {
  it("the button: ⋯, named Settings, a menu", () => {
    mount();
    const b = button();
    expect(b?.textContent).toBe("⋯");
    expect(b?.getAttribute("aria-label")).toBe("Settings");
    expect(b?.getAttribute("data-tip")).toBe("Settings");
    expect(b?.getAttribute("aria-haspopup")).toBe("menu");
  });

  it("theme: System checked; Dark sets it and is saved", () => {
    const fetch = mount();
    button()?.click();
    const group = document.querySelector('[role="menu"] [role="group"]');
    expect(group?.getAttribute("aria-label")).toBe("Theme");
    expect(item("System")?.getAttribute("aria-checked")).toBe("true");
    item("Dark")?.click();
    expect(document.documentElement.getAttribute("data-theme")).toBe("dark");
    expect(posts(fetch)).toEqual([{ theme: "dark" }]);
    button()?.click();
    expect(item("Dark")?.getAttribute("aria-checked")).toBe("true");
    expect(item("System")?.getAttribute("aria-checked")).toBe("false");
  });

  it("the items: Theme, then Keyboard shortcuts; no shortcuts switch", () => {
    mount();
    button()?.click();
    // The switch is in the ? overlay only (D-371).
    expect(
      [
        ...document.querySelectorAll<HTMLElement>(
          '[role="menu"] [role^="menuitem"]',
        ),
      ].map((i) => i.textContent),
    ).toEqual(["System", "Light", "Dark", "Keyboard shortcuts"]);
    expect(item("Single-key shortcuts")).toBeUndefined();
  });

  it("Keyboard shortcuts: the key in its tip, opens the overlay", () => {
    mount();
    button()?.click();
    const k = item("Keyboard shortcuts");
    expect(k?.getAttribute("data-tip")).toBe("Key: ?");
    expect(k?.getAttribute("aria-keyshortcuts")).toBe("?");
    k?.click();
    expect(document.querySelector("dialog")?.open).toBe(true);
  });
});
