// The single-key shortcuts (SPEC §5.3, D-297, D-298): one table for
// the dispatcher and the ? overlay. Bindings are tinykeys strings,
// matched by event.key. Shift is allowed only where the key itself
// may need it on some layouts (? / 1 2 3 4), and on G.

export type ActionId =
  | "search"
  | "next"
  | "prev"
  | "nextChange"
  | "prevChange"
  | "nextFile"
  | "prevFile"
  | "layout"
  | "open"
  | "definition"
  | "references"
  | "firstLine"
  | "lastLine"
  | "source"
  | "find"
  | "copy"
  | "docsView"
  | "sourceView"
  | "changesView"
  | "diffView"
  | "otherSide"
  | "reload"
  | "sidebar"
  | "escape"
  | "help";

export interface KeyRow {
  id: ActionId;
  // tinykeys bindings. Empty: no binding, the row is for the overlay
  // only (Enter is native).
  bindings: string[];
  // As shown in the overlay, one <kbd> each.
  keys: string[];
  label: string;
  where: string;
  // The UI control that does the same (D-45).
  control: string;
}

export const keymap: readonly KeyRow[] = [
  {
    id: "search",
    bindings: ["[Shift]+/"],
    keys: ["/"],
    label: 'Focus the search box ("text" in quotes searches files)',
    where: "Everywhere",
    control: "Search box in the header",
  },
  {
    id: "next",
    bindings: ["j"],
    keys: ["j"],
    label: "Next declaration or hunk",
    where: "Docs, source, Changes, diff",
    control:
      "Tab (docs, Changes), Outline list (source), Next change button (diff)",
  },
  {
    id: "prev",
    bindings: ["k"],
    keys: ["k"],
    label: "Previous declaration or hunk",
    where: "Docs, source, Changes, diff",
    control:
      "Shift+Tab (docs, Changes), Outline list (source), Previous change button (diff)",
  },
  {
    id: "nextChange",
    bindings: ["n"],
    keys: ["n"],
    label: "Next change",
    where: "Diff, source (diff mode), Changes, docs (diff mode)",
    control:
      "Next change button; Tab (Changes); Tab to the change badges (docs)",
  },
  {
    id: "prevChange",
    bindings: ["p"],
    keys: ["p"],
    label: "Previous change",
    where: "Diff, source (diff mode), Changes, docs (diff mode)",
    control:
      "Previous change button; Shift+Tab (Changes); Shift+Tab to the change badges (docs)",
  },
  {
    id: "nextFile",
    bindings: ["]"],
    keys: ["]"],
    label: "Next changed file (module in docs)",
    where: "Diff, source, docs (diff mode)",
    control: "Next file button by the page heading (docs, source, diff)",
  },
  {
    id: "prevFile",
    bindings: ["["],
    keys: ["["],
    label: "Previous changed file (module in docs)",
    where: "Diff, source, docs (diff mode)",
    control: "Previous file button by the page heading (docs, source, diff)",
  },
  {
    id: "layout",
    bindings: ["u"],
    keys: ["u"],
    label: "Unified or side by side",
    where: "Diff",
    control: "View menu: Unified / Side by side (diff)",
  },
  {
    id: "open",
    bindings: [],
    keys: ["Enter"],
    label:
      "Open the focused link; on a Changes entry, its source (a file: its diff)",
    where: "Everywhere",
    control: "Click; Source link (Changes)",
  },
  {
    id: "definition",
    bindings: ["g d"],
    keys: ["g", "d"],
    label: "Go to definition",
    where: "Docs, source",
    control: "Click the name",
  },
  {
    id: "references",
    bindings: ["g r"],
    keys: ["g", "r"],
    label: "Find references",
    where: "Docs, source",
    control: "refs link (Find references)",
  },
  {
    id: "firstLine",
    bindings: ["g g"],
    keys: ["g", "g"],
    label:
      "First line, focus in the code (docs: first declaration; Changes: first entry or file; else the page's heading)",
    where: "Everywhere",
    control: "Ctrl+Home in the code; Tab elsewhere",
  },
  {
    id: "lastLine",
    bindings: ["Shift+G"],
    keys: ["Shift+G"],
    label:
      "Last line (docs: last declaration; Changes: last entry or file; else the page's bottom)",
    where: "Everywhere",
    control: "Ctrl+End in the code; Tab elsewhere",
  },
  {
    id: "source",
    bindings: ["s"],
    keys: ["s"],
    label:
      "Show or hide the source of the declaration (docs), or the entry's diff or instance bundle (Changes)",
    where: "Docs, Changes",
    control: "+ button (Show source; Show diff on Changes)",
  },
  {
    id: "find",
    bindings: ["f"],
    keys: ["f"],
    label: "Find in file",
    where: "Source, diff",
    control: "Find button",
  },
  {
    id: "copy",
    bindings: ["y"],
    keys: ["y"],
    label: "Copy the name or path of the focused item",
    where: "Everywhere",
    // The name at the cursor (source, diff) has no button: an accepted
    // D-45 exception (D-368).
    control:
      "Copy icons (Changes entries too), Copy location in the header; the name at the cursor (source, diff): key only",
  },
  {
    id: "docsView",
    bindings: ["[Shift]+1"],
    keys: ["1"],
    label: "Docs view (on a Changes entry or file: its docs)",
    where: "Everywhere",
    control: "Docs link in the header; Docs link of a Changes entry",
  },
  {
    id: "sourceView",
    bindings: ["[Shift]+2"],
    keys: ["2"],
    label: "Source view (on a Changes entry or file: its source)",
    where: "Everywhere",
    control: "Source link in the header; Source link of a Changes entry",
  },
  {
    id: "changesView",
    bindings: ["[Shift]+3"],
    keys: ["3"],
    label:
      "Changes view, at the entry of the declaration or line, else at the file",
    where: "Diff mode",
    control: "Changes link in the header",
  },
  {
    id: "diffView",
    bindings: ["[Shift]+4"],
    keys: ["4"],
    label: "Diff view (on a Changes entry or file: its diff)",
    where: "Diff mode",
    control: "Diff link in the header; Diff link of a Changes entry",
  },
  {
    id: "otherSide",
    bindings: ["b"],
    keys: ["b"],
    label: "View on the other side (base or head)",
    where: "Diff mode",
    control: "base / head in the header; Other side button (diff)",
  },
  {
    id: "reload",
    bindings: ["r"],
    keys: ["r"],
    label: "Reload the files from disk",
    where: "Browse mode, --diff REV",
    control: "Reload button in the header",
  },
  {
    id: "sidebar",
    bindings: ["t"],
    keys: ["t"],
    label: "Hide or show the sidebar",
    where: "Everywhere",
    control: "Sidebar button in the header",
  },
  {
    id: "escape",
    bindings: ["Escape"],
    keys: ["Esc"],
    label: "Close the hover card, then the find bar; else clear the selection",
    where: "Everywhere",
    control: "Close buttons",
  },
  {
    id: "help",
    bindings: ["[Shift]+?"],
    keys: ["?"],
    label: "Show this list",
    where: "Everywhere",
    control: "⋯ menu in the header: Keyboard shortcuts",
  },
];

// Keys that may repeat while held down.
export const repeatable: ReadonlySet<string> = new Set(["j", "k", "n", "p"]);

// How long g waits for its second key, in ms.
export const sequenceTimeout = 1000;
