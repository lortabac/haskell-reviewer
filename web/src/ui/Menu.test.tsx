// The menu button (D-364).
import { createSignal } from "solid-js";
import { render } from "solid-js/web";
import { afterEach, describe, expect, it } from "vitest";
import { defaultPrefs } from "../api/prefs";
import { type KeysApi, KeysContext } from "../keys/KeysProvider";
import { PrefsProvider } from "../prefs/store";
import { Menu } from "./Menu";

let dispose: (() => void) | undefined;

afterEach(() => {
  dispose?.();
  dispose = undefined;
  document.body.replaceChildren();
});

function mount() {
  const said: string[] = [];
  const ran: string[] = [];
  const [checked, setChecked] = createSignal(false);
  const [pick, setPick] = createSignal("a");
  const keys = { say: (t: string) => said.push(t) } as unknown as KeysApi;
  const root = document.createElement("div");
  document.body.append(root);
  dispose = render(
    () => (
      <PrefsProvider initial={defaultPrefs}>
        <KeysContext.Provider value={keys}>
          <Menu
            label="Things"
            text="⋯"
            tip="Things"
            entries={[
              {
                kind: "group",
                label: "Pick",
                items: ["a", "b"].map((x) => ({
                  label: x.toUpperCase(),
                  checked: () => pick() === x,
                  pick: () => setPick(x),
                })),
              },
              { kind: "separator" },
              {
                kind: "check",
                label: "Check",
                checked,
                set: setChecked,
              },
              {
                kind: "item",
                label: "Off",
                off: () => "Not here.",
                run: () => ran.push("off"),
              },
              {
                kind: "item",
                label: "Run",
                key: "reload",
                run: (b) => ran.push(`run ${b.className}`),
              },
            ]}
          />
          <button id="after">after</button>
        </KeysContext.Provider>
      </PrefsProvider>
    ),
    root,
  );
  return { said, ran, checked, pick };
}

const button = () =>
  document.querySelector<HTMLButtonElement>(".menu-button") as HTMLElement;
const menu = () => document.querySelector<HTMLElement>('[role="menu"]');
const items = () => [
  ...document.querySelectorAll<HTMLElement>('[role^="menuitem"]'),
];
const named = (name: string) =>
  items().find((i) => i.textContent?.startsWith(name)) as HTMLElement;

function key(
  target: EventTarget | null,
  k: string,
  init: KeyboardEventInit = {},
) {
  const e = new KeyboardEvent("keydown", {
    key: k,
    bubbles: true,
    cancelable: true,
    ...init,
  });
  target?.dispatchEvent(e);
  return e;
}

describe("Menu", () => {
  it("roles, names and aria-expanded", () => {
    mount();
    const b = button();
    expect(b.getAttribute("aria-haspopup")).toBe("menu");
    expect(b.getAttribute("aria-label")).toBe("Things");
    expect(b.getAttribute("aria-expanded")).toBe("false");
    expect(b.getAttribute("aria-controls")).toBe(menu()?.id);
    expect(menu()?.getAttribute("aria-labelledby")).toBe(b.id);
    expect(menu()?.hidden).toBe(true);
    expect(items().map((i) => i.getAttribute("role"))).toEqual([
      "menuitemradio",
      "menuitemradio",
      "menuitemcheckbox",
      "menuitem",
      "menuitem",
    ]);
    const group = document.querySelector('[role="group"]');
    expect(group?.getAttribute("aria-label")).toBe("Pick");
    expect(named("A").getAttribute("aria-checked")).toBe("true");
    expect(named("Check").getAttribute("aria-checked")).toBe("false");
    expect(document.querySelector('[role="separator"]')).not.toBeNull();
  });

  it("a click opens it on the first item; the button's text stays", () => {
    mount();
    button().click();
    expect(button().getAttribute("aria-expanded")).toBe("true");
    expect(menu()?.hidden).toBe(false);
    expect(document.activeElement).toBe(named("A"));
    // One Tab stop.
    expect(items().map((i) => i.tabIndex)).toEqual([0, -1, -1, -1, -1]);
  });

  it("↓ opens on the first item, ↑ on the last", () => {
    mount();
    key(button(), "ArrowDown");
    expect(document.activeElement).toBe(named("A"));
    key(document.activeElement, "Escape");
    key(button(), "ArrowUp");
    expect(document.activeElement).toBe(named("Run"));
  });

  it("↑/↓ wrap, Home and End", () => {
    mount();
    button().click();
    key(document.activeElement, "ArrowUp");
    expect(document.activeElement).toBe(named("Run"));
    key(document.activeElement, "ArrowDown");
    expect(document.activeElement).toBe(named("A"));
    key(document.activeElement, "ArrowDown");
    expect(document.activeElement).toBe(named("B"));
    expect(named("B").tabIndex).toBe(0);
    expect(named("A").tabIndex).toBe(-1);
    key(document.activeElement, "End");
    expect(document.activeElement).toBe(named("Run"));
    key(document.activeElement, "Home");
    expect(document.activeElement).toBe(named("A"));
  });

  it("Enter runs an item and closes, focus on the button", () => {
    const { ran } = mount();
    button().click();
    named("Run").focus();
    key(document.activeElement, "Enter");
    expect(ran).toEqual(["run menu-button"]);
    expect(menu()?.hidden).toBe(true);
    expect(document.activeElement).toBe(button());
  });

  it("Space on a check or radio item toggles it, the menu stays open", () => {
    const { checked, pick } = mount();
    button().click();
    named("Check").focus();
    key(document.activeElement, " ");
    expect(checked()).toBe(true);
    expect(named("Check").getAttribute("aria-checked")).toBe("true");
    expect(menu()?.hidden).toBe(false);
    named("B").focus();
    key(document.activeElement, " ");
    expect(pick()).toBe("b");
    expect(named("A").getAttribute("aria-checked")).toBe("false");
    expect(menu()?.hidden).toBe(false);
  });

  it("a click on a check item toggles it and closes", () => {
    const { checked } = mount();
    button().click();
    named("Check").click();
    expect(checked()).toBe(true);
    expect(menu()?.hidden).toBe(true);
  });

  it("Esc closes, focus on the button, and is taken (preventDefault)", () => {
    mount();
    button().click();
    const e = key(document.activeElement, "Escape");
    expect(e.defaultPrevented).toBe(true);
    expect(menu()?.hidden).toBe(true);
    expect(document.activeElement).toBe(button());
  });

  it("Tab closes it once focus has moved on", async () => {
    mount();
    button().click();
    key(document.activeElement, "Tab");
    // The browser moves focus; here by hand.
    document.getElementById("after")?.focus();
    await new Promise((r) => setTimeout(r, 0));
    expect(menu()?.hidden).toBe(true);
    expect(document.activeElement?.id).toBe("after");
  });

  it("a press outside closes it", () => {
    mount();
    button().click();
    document
      .getElementById("after")
      ?.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    expect(menu()?.hidden).toBe(true);
  });

  it("an item's key: its tip and aria-keyshortcuts", () => {
    mount();
    expect(named("Run").getAttribute("data-tip")).toBe("Key: r");
    expect(named("Run").getAttribute("aria-keyshortcuts")).toBe("r");
  });

  it("an off item stays focusable and says why", () => {
    const { said, ran } = mount();
    button().click();
    const off = named("Off");
    expect(off.getAttribute("aria-disabled")).toBe("true");
    expect(off.getAttribute("data-tip")).toBe("Not here.");
    const why = off.getAttribute("aria-describedby") ?? "";
    expect(document.getElementById(why)?.textContent).toBe("Not here.");
    off.focus();
    expect(document.activeElement).toBe(off);
    key(off, "Enter");
    off.click();
    expect(said).toEqual(["Not here.", "Not here."]);
    expect(ran).toEqual([]);
    expect(menu()?.hidden).toBe(false);
  });

  it("the wrapper is marked open (the dispatcher and tips skip it)", () => {
    mount();
    const wrap = document.querySelector(".menu");
    expect(wrap?.hasAttribute("data-popup-open")).toBe(false);
    button().click();
    expect(wrap?.hasAttribute("data-popup-open")).toBe(true);
    key(document.activeElement, "Escape");
    expect(wrap?.hasAttribute("data-popup-open")).toBe(false);
  });

  it("a second click on the button closes it", () => {
    mount();
    button().click();
    button().click();
    expect(menu()?.hidden).toBe(true);
  });
});
