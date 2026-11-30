// Menus (ui/Menu.tsx) in tests: an item by its label, and a pick from
// the diff's View menu.

// The item's own text: the label, without its hidden reason.
const own = (el: Element) => el.querySelector(".menu-label")?.textContent ?? "";

export function menuItem(
  root: ParentNode,
  label: string,
): HTMLElement | undefined {
  return [
    ...root.querySelectorAll<HTMLElement>(
      '[role="menuitem"], [role="menuitemcheckbox"], [role="menuitemradio"]',
    ),
  ].find((el) => own(el) === label);
}

export function viewButton(root: ParentNode): HTMLButtonElement | undefined {
  return (
    root.querySelector<HTMLButtonElement>(
      'button[aria-label="View options"]',
    ) ?? undefined
  );
}

// Open the View menu and click an item, as a user would.
export function pickView(root: ParentNode, label: string): void {
  const b = viewButton(root);
  if (b === undefined) throw new Error("no View button");
  if (b.getAttribute("aria-expanded") !== "true") b.click();
  const item = menuItem(root, label);
  if (item === undefined) throw new Error(`no menu item ${label}`);
  item.click();
}

// aria-checked of an item; undefined: no such item.
export function checked(root: ParentNode, label: string): string | undefined {
  return menuItem(root, label)?.getAttribute("aria-checked") ?? undefined;
}
