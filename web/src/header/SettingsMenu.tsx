// The ⋯ menu at the right of the header (D-364): theme (D-203), the
// single-key shortcuts switch and the ? overlay (D-297).
import type { JSX } from "solid-js";
import { themes, type Theme } from "../api/prefs";
import { useKeys } from "../keys/KeysProvider";
import { usePrefs } from "../prefs/store";
import { Menu } from "../ui/Menu";

const themeLabels: Record<Theme, string> = {
  system: "System",
  light: "Light",
  dark: "Dark",
};

export function SettingsMenu(): JSX.Element {
  const prefs = usePrefs();
  const keys = useKeys();
  return (
    <Menu
      label="Settings"
      text={<span aria-hidden="true">⋯</span>}
      tip="Settings"
      slot="menu"
      align="end"
      entries={[
        {
          kind: "group",
          label: "Theme",
          items: themes.map((t) => ({
            label: themeLabels[t],
            checked: () => prefs.theme() === t,
            pick: () => prefs.setTheme(t),
          })),
        },
        { kind: "separator" },
        {
          kind: "check",
          label: "Single-key shortcuts",
          checked: prefs.singleKeyShortcuts,
          set: (v) => prefs.setSingleKeyShortcuts(v),
        },
        {
          kind: "item",
          label: "Keyboard shortcuts",
          key: "help",
          // Focus comes back to the ⋯ button.
          run: (button) => keys?.openHelp(button),
        },
      ]}
    />
  );
}
