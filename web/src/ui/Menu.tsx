// A menu button (D-364, the APG menu button pattern) on ui/popup.ts.
// The button: Enter, Space, click or ↓ open the menu on the first
// item, ↑ on the last. In the menu: ↑/↓ wrap, Home/End, one Tab stop
// (roving tabindex). Enter or a click runs an item and closes the
// menu, focus back to the button. Space on a check or radio item
// toggles it and keeps the menu open. Esc closes, focus to the button.
// Tab closes and focus goes on. An off item (aria-disabled) stays
// focusable and says why on use.
import {
  createUniqueId,
  For,
  type JSX,
  Match,
  onMount,
  Switch,
} from "solid-js";
import type { ActionId } from "../keys/keymap";
import { keyHint } from "../keys/keyHint";
import { useKeys } from "../keys/KeysProvider";
import { usePrefs } from "../prefs/store";
import { createPopup } from "./popup";
import { Reason } from "./Reason";

// What every item has. Accessors: they may change while open.
interface ItemBase {
  label: string;
  // Its key, for the tip and aria-keyshortcuts (D-365).
  key?: ActionId;
  // Why it is off. Undefined: on.
  off?: () => string | undefined;
}

export interface MenuAction extends ItemBase {
  // button: the menu's button, where focus went back.
  run: (button: HTMLElement) => void;
}

export interface MenuCheck extends ItemBase {
  checked: () => boolean;
  set: (v: boolean) => void;
}

export interface MenuRadio extends ItemBase {
  checked: () => boolean;
  pick: () => void;
}

export type MenuEntry =
  | ({ kind: "item" } & MenuAction)
  | ({ kind: "check" } & MenuCheck)
  | { kind: "group"; label: string; items: MenuRadio[] }
  | { kind: "separator" };

export function Menu(props: {
  // The button's accessible name.
  label: string;
  // What the button shows.
  text: JSX.Element;
  // The button's tip.
  tip?: string;
  // The header slot (D-363).
  slot?: string;
  // end: the menu's right edge under the button's.
  align?: "end";
  entries: MenuEntry[];
}): JSX.Element {
  const keys = useKeys();
  const prefs = usePrefs();
  const popup = createPopup();
  const buttonId = createUniqueId();
  const menuId = createUniqueId();
  let wrap!: HTMLDivElement;
  let button!: HTMLButtonElement;
  let menu!: HTMLDivElement;
  onMount(() => popup.attach(wrap, button, menu));

  const items = (): HTMLElement[] => [
    ...menu.querySelectorAll<HTMLElement>(
      '[role="menuitem"], [role="menuitemcheckbox"], [role="menuitemradio"]',
    ),
  ];
  // Roving tabindex: only the focused item is a Tab stop.
  const focusItem = (el: HTMLElement | undefined): void => {
    if (el === undefined) return;
    for (const i of items()) i.tabIndex = i === el ? 0 : -1;
    el.focus();
  };
  const openAt = (where: "first" | "last"): void => {
    popup.show();
    const all = items();
    focusItem(where === "first" ? all[0] : all.at(-1));
  };

  const onButtonKey = (e: KeyboardEvent): void => {
    if (e.key === "ArrowDown" || e.key === "ArrowUp") {
      e.preventDefault();
      openAt(e.key === "ArrowDown" ? "first" : "last");
    }
  };
  const onButtonClick = (): void => {
    if (popup.open()) popup.closeToButton();
    else openAt("first");
  };

  const onMenuKey = (e: KeyboardEvent): void => {
    if (e.ctrlKey || e.metaKey || e.altKey) return;
    const all = items();
    const at = all.indexOf(document.activeElement as HTMLElement);
    const step = (to: number) => {
      e.preventDefault();
      focusItem(all[(to + all.length) % all.length]);
    };
    switch (e.key) {
      case "ArrowDown":
        step(at + 1);
        return;
      case "ArrowUp":
        step(at < 0 ? -1 : at - 1);
        return;
      case "Home":
        step(0);
        return;
      case "End":
        step(-1);
        return;
      case "Tab":
        // After the browser moved focus on.
        setTimeout(() => popup.close());
    }
  };

  // keep: Space on a check or radio item.
  const use = (item: ItemBase, run: () => void, keep: boolean): void => {
    const why = item.off?.();
    if (why !== undefined) {
      keys?.say(why);
      return;
    }
    // Focus back first: the ? overlay takes the button as the place to
    // go back to.
    if (!keep) popup.closeToButton();
    run();
  };
  const itemKey = (
    e: KeyboardEvent,
    item: ItemBase,
    run: () => void,
    toggle: boolean,
  ): void => {
    if (e.key !== "Enter" && e.key !== " ") return;
    e.preventDefault();
    use(item, run, toggle && e.key === " ");
  };

  // The parts every item has.
  const Item = (p: {
    item: ItemBase;
    role: "menuitem" | "menuitemcheckbox" | "menuitemradio";
    checked?: () => boolean;
    run: () => void;
  }): JSX.Element => {
    const whyId = createUniqueId();
    const why = () => p.item.off?.();
    const hint = () => {
      const k = p.item.key;
      return k === undefined
        ? { tip: why(), shortcuts: undefined }
        : keyHint(k, prefs.singleKeyShortcuts(), why());
    };
    return (
      <div
        role={p.role}
        class="menu-item"
        tabindex="-1"
        aria-checked={p.checked === undefined ? undefined : p.checked()}
        aria-disabled={why() !== undefined ? "true" : undefined}
        aria-describedby={why() !== undefined ? whyId : undefined}
        aria-keyshortcuts={hint().shortcuts}
        data-tip={hint().tip}
        on:click={() => use(p.item, p.run, false)}
        on:keydown={(e) => itemKey(e, p.item, p.run, p.checked !== undefined)}
      >
        <span class="menu-label">{p.item.label}</span>
        <Reason id={whyId} why={why()} />
      </div>
    );
  };

  return (
    <div
      class="menu"
      classList={{ "menu-end": props.align === "end" }}
      data-slot={props.slot}
      ref={(el) => (wrap = el)}
    >
      <button
        ref={(el) => (button = el)}
        id={buttonId}
        type="button"
        class="menu-button"
        aria-label={props.label}
        aria-haspopup="menu"
        aria-expanded={popup.open()}
        aria-controls={menuId}
        data-tip={props.tip}
        on:keydown={onButtonKey}
        on:click={onButtonClick}
      >
        {props.text}
      </button>
      <div
        ref={(el) => (menu = el)}
        id={menuId}
        class="popup menu-list"
        role="menu"
        aria-labelledby={buttonId}
        hidden={!popup.open()}
        on:keydown={onMenuKey}
      >
        <For each={props.entries}>
          {(entry) => (
            <Switch>
              <Match when={entry.kind === "item" && entry}>
                {(a) => (
                  <Item
                    item={a()}
                    role="menuitem"
                    run={() => a().run(button)}
                  />
                )}
              </Match>
              <Match when={entry.kind === "check" && entry}>
                {(c) => (
                  <Item
                    item={c()}
                    role="menuitemcheckbox"
                    checked={c().checked}
                    run={() => c().set(!c().checked())}
                  />
                )}
              </Match>
              <Match when={entry.kind === "group" && entry}>
                {(g) => (
                  <div role="group" aria-label={g().label} class="menu-group">
                    <div class="menu-group-label" aria-hidden="true">
                      {g().label}
                    </div>
                    <For each={g().items}>
                      {(r) => (
                        <Item
                          item={r}
                          role="menuitemradio"
                          checked={r.checked}
                          run={r.pick}
                        />
                      )}
                    </For>
                  </div>
                )}
              </Match>
              <Match when={entry.kind === "separator"}>
                <div role="separator" class="menu-separator" />
              </Match>
            </Switch>
          )}
        </For>
      </div>
    </div>
  );
}
