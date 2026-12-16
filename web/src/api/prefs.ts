// GET and POST api/prefs: the UI preferences, defaults filled in
// (D-197). No generation: they don't belong to a snapshot.
import { defaultRem, minRem, savedMaxRem } from "../sidebarWidth";
import { bool, DecodeError, field, object, oneOf } from "./decode";

export const themes = ["system", "light", "dark"] as const;
export type Theme = (typeof themes)[number];

export const sidebarViews = ["auto", "modules", "files"] as const;
export type SidebarView = (typeof sidebarViews)[number];

export const diffLayouts = ["unified", "split"] as const;
export type DiffLayout = (typeof diffLayouts)[number];

export type Prefs = {
  theme: Theme;
  exportedOnly: boolean;
  sidebar: SidebarView;
  // Keys like j and / (SPEC §5.3, D-45).
  singleKeyShortcuts: boolean;
  // Diff mode: the sidebar shows only changed entries (D-336).
  changedOnly: boolean;
  // Diff view layout (D-345).
  diffLayout: DiffLayout;
  // The sidebar is hidden (D-363).
  sidebarHidden: boolean;
  // The sidebar's width in rem, 12 to 400 (D-417).
  sidebarWidth: number;
  // Changes view: moving to an entry opens its diff (D-404). Only in
  // config.toml, never saved from the page (D-409).
  diffFollowsFocus: boolean;
};

// Before the first GET answers (or if it's slow or fails): same as the
// config file's built-in defaults (D-199).
export const defaultPrefs: Prefs = {
  theme: "system",
  exportedOnly: false,
  sidebar: "auto",
  singleKeyShortcuts: true,
  changedOnly: false,
  diffLayout: "unified",
  sidebarHidden: false,
  sidebarWidth: defaultRem,
  diffFollowsFocus: false,
};

function width(value: unknown, path: string): number {
  if (
    typeof value !== "number" ||
    !Number.isFinite(value) ||
    value < minRem ||
    value > savedMaxRem
  ) {
    throw new DecodeError(path, `a number from ${minRem} to ${savedMaxRem}`);
  }
  return value;
}

export function decodePrefs(value: unknown, path = "$"): Prefs {
  const o = object(value, path);
  return {
    theme: field(o, "theme", path, oneOf(themes)),
    exportedOnly: field(o, "exportedOnly", path, bool),
    sidebar: field(o, "sidebar", path, oneOf(sidebarViews)),
    singleKeyShortcuts: field(o, "singleKeyShortcuts", path, bool),
    changedOnly: field(o, "changedOnly", path, bool),
    diffLayout: field(o, "diffLayout", path, oneOf(diffLayouts)),
    sidebarHidden: field(o, "sidebarHidden", path, bool),
    sidebarWidth: field(o, "sidebarWidth", path, width),
    diffFollowsFocus: field(o, "diffFollowsFocus", path, bool),
  };
}
