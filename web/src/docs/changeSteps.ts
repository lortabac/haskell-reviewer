// n / p on the docs page (D-391): the badged declarations, in page
// order. A closed instance list with badged ones is a stop too (it
// opens), and the "Removed in this change" button is the last one.
import { marginOf, topOf } from "../keys/docsKeys";

const itemSel = "li.subdecl, section.decl";
const stopSel =
  "[data-change], details.decl-instances[data-changes], .docs-removed > h2 > button";

// Not in a closed <details> or a hidden part.
const shown = (el: Element | null): boolean =>
  el === null ||
  (el.closest("details:not([open])") === null &&
    el.closest("[hidden]") === null);

export function changeStops(root: ParentNode): HTMLElement[] {
  const out: HTMLElement[] = [];
  for (const el of root.querySelectorAll<HTMLElement>(stopSel)) {
    if (el instanceof HTMLDetailsElement) {
      // Open: its items are the stops.
      if (!el.open && shown(el.parentElement)) out.push(el);
    } else if (el.tagName === "BUTTON") {
      // The Removed block's toggle (D-408): shown if its block is.
      if (shown(el.closest(".docs-removed"))) out.push(el);
    } else if (shown(el)) out.push(el);
  }
  return out;
}

function land(el: HTMLElement): void {
  el.scrollIntoView({ block: "start" });
  el.focus({ preventScroll: true });
}

// From the focused item, else from the top of the screen. open: opens
// an instance list (its items are drawn right away). False: no more.
export function stepChange(
  root: Element,
  dir: 1 | -1,
  open: (d: HTMLDetailsElement) => void,
): boolean {
  const stops = changeStops(root);
  const a = document.activeElement;
  let to: HTMLElement | undefined;
  if (a !== null && a !== root && root.contains(a)) {
    // A summary (an instance list's) is a place of its own, not its
    // home declaration.
    const from = a.closest("summary") ?? a.closest(itemSel) ?? a;
    const want =
      dir === 1
        ? Node.DOCUMENT_POSITION_FOLLOWING
        : Node.DOCUMENT_POSITION_PRECEDING;
    for (const s of stops) {
      // On a closed list's summary: n opens that list, p goes before it.
      const inList = s instanceof HTMLDetailsElement && s.contains(from);
      const after = (from.compareDocumentPosition(s) & want) !== 0;
      if (s === from || (inList ? dir === -1 : !after)) continue;
      to = s;
      if (dir === 1) break;
    }
  } else if (dir === 1) {
    to = stops.find((el) => topOf(el) > marginOf(el) + 2);
  } else {
    for (const el of stops) {
      if (topOf(el) < marginOf(el) - 2) to = el;
    }
  }
  if (to === undefined) return false;
  if (to instanceof HTMLDetailsElement) {
    const list = to;
    open(list);
    const pick = () => {
      const items = [...list.querySelectorAll<HTMLElement>("[data-change]")];
      return dir === 1 ? items[0] : items[items.length - 1];
    };
    const item = pick();
    if (item !== undefined) land(item);
    else {
      // Not drawn yet: next frame.
      requestAnimationFrame(() => {
        const later = pick();
        if (later !== undefined) land(later);
      });
    }
    return true;
  }
  land(to);
  return true;
}
