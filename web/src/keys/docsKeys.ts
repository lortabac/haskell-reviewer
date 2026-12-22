// Keys on the docs page (D-298), read from the DOM: the declarations
// are section.decl, nested items li.subdecl.

const itemSel = "li.subdecl, section.decl";

// The declarations a reader can see: not in a closed <details> or a
// hidden panel (D-408). sel:
// what a declaration is (the Changes view's entries too).
export function sections(
  root: ParentNode,
  sel = "section.decl",
): HTMLElement[] {
  return [...root.querySelectorAll<HTMLElement>(sel)].filter(
    (el) =>
      el.closest("details:not([open])") === null &&
      el.closest("[hidden]") === null,
  );
}

function focusedIn(root: Element, sel: string): HTMLElement | undefined {
  const a = document.activeElement;
  if (a === null || !root.contains(a)) return undefined;
  const el = a.closest<HTMLElement>(sel);
  return el !== null && root.contains(el) ? el : undefined;
}

// The declaration with focus, else the first one on screen.
export function currentSection(root: Element): HTMLElement | undefined {
  return (
    focusedIn(root, "section.decl") ??
    sections(root).find((el) => el.getBoundingClientRect().bottom > 0)
  );
}

// The nested item or declaration with focus, else currentSection.
export function currentItem(root: Element): HTMLElement | undefined {
  return focusedIn(root, itemSel) ?? currentSection(root);
}

// The elements of item that are its own: not those of an item inside.
export function ownOf<T extends Element>(item: Element, sel: string): T[] {
  return [...item.querySelectorAll<T>(sel)].filter(
    (el) => el.closest(itemSel) === item,
  );
}

// j / k: focus the next or previous declaration. From the focused
// one, else from the top of the screen. No hash change.
export function stepSection(
  root: Element,
  dir: 1 | -1,
  sel = "section.decl",
): boolean {
  const to = findStep(root, dir, sel);
  if (to === undefined) return false;
  goToSection(to);
  return true;
}

// Scroll a declaration to the top (its scroll margin) and focus it.
export function goToSection(to: HTMLElement): void {
  to.scrollIntoView({ block: "start" });
  to.focus({ preventScroll: true });
}

// Where j / k would go, without going there: the Changes view changes
// the page first (D-404).
export function findStep(
  root: Element,
  dir: 1 | -1,
  sel = "section.decl",
): HTMLElement | undefined {
  const all = sections(root, sel);
  const from = focusedIn(root, sel);
  let to: HTMLElement | undefined;
  if (from !== undefined && all.includes(from)) {
    to = all[all.indexOf(from) + dir];
  } else if (dir === 1) {
    // One j or k leaves a section at its scroll margin, not at 0: that
    // one is the current one, not the next or the previous.
    to = all.find((el) => topOf(el) > marginOf(el) + 2);
  } else {
    for (const el of all) {
      if (topOf(el) < marginOf(el) - 2) to = el;
    }
  }
  return to;
}

export const topOf = (el: Element) => el.getBoundingClientRect().top;

export const marginOf = (el: Element) =>
  Number.parseFloat(getComputedStyle(el).scrollMarginTop) || 0;

// The declarations not inside another one (instances are nested).
export function topSections(root: ParentNode, sel = "section.decl") {
  return sections(root, sel).filter(
    (el) => el.parentElement?.closest(sel) == null,
  );
}

// g g / G: focus the first or last of items. The page goes to its top
// (bottom); the item is brought on screen only if that left it out.
// False: no items.
export function goToEnd(items: HTMLElement[], end: "first" | "last"): boolean {
  const el = end === "first" ? items[0] : items.at(-1);
  if (el === undefined) return false;
  el.focus({ preventScroll: true });
  const h = document.documentElement;
  if (end === "first") {
    window.scrollTo({ top: 0 });
    if (topOf(el) > window.innerHeight) el.scrollIntoView({ block: "start" });
  } else {
    window.scrollTo({ top: h.scrollHeight });
    if (topOf(el) < 0) el.scrollIntoView({ block: "start" });
  }
  return true;
}
