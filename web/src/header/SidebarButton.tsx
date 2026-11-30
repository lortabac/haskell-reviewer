// The first item of the header (D-363): hides or shows the sidebar,
// key t. Saved as the sidebarHidden pref. Hiding it with focus inside
// moves focus to main.
import type { JSX } from "solid-js";
import { sidebarId } from "../Frame";
import { keyHint } from "../keys/keyHint";
import { useKeyActions, useKeys } from "../keys/KeysProvider";
import { usePrefs } from "../prefs/store";

export function SidebarButton(): JSX.Element {
  const prefs = usePrefs();
  const keys = useKeys();
  const toggle = (fromKey: boolean): void => {
    const hide = !prefs.sidebarHidden();
    if (hide && document.activeElement?.closest(`#${sidebarId}`) != null) {
      document.getElementById("main")?.focus();
    }
    prefs.setSidebarHidden(hide);
    if (fromKey) keys?.say(hide ? "Sidebar hidden." : "Sidebar shown.");
  };
  useKeyActions({
    sidebar: () => {
      toggle(true);
      return true;
    },
  });
  const hint = () =>
    keyHint(
      "sidebar",
      prefs.singleKeyShortcuts(),
      prefs.sidebarHidden() ? "Show the sidebar." : "Hide the sidebar.",
    );
  return (
    <button
      type="button"
      class="sidebar-button"
      data-slot="panel"
      aria-label="Sidebar"
      aria-expanded={!prefs.sidebarHidden()}
      aria-controls={sidebarId}
      aria-keyshortcuts={hint().shortcuts}
      data-tip={hint().tip}
      onClick={() => toggle(false)}
    >
      <span class="sidebar-icon" aria-hidden="true" />
    </button>
  );
}
