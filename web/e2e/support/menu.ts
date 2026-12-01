// The diff toolbar's View menu (D-366): open it, pick an item.
import type { Locator, Page } from "@playwright/test";
import { expect } from "@playwright/test";

export const viewButton = (page: Page): Locator =>
  page.getByRole("button", { name: "View options" });

export const viewMenu = (page: Page): Locator =>
  page.getByRole("menu", { name: "View options" });

// A check or radio item by its label (open or closed menu).
export const viewItem = (page: Page, name: string): Locator =>
  page
    .locator('[role="menu"]:has([role="group"][aria-label="Layout"])')
    .locator('[role="menuitemcheckbox"], [role="menuitemradio"]')
    .filter({
      has: page.locator(".menu-label", { hasText: new RegExp(`^${name}$`) }),
    });

// Open the menu (if it is closed), then click the item. The menu
// closes after it.
export async function pickView(page: Page, name: string): Promise<void> {
  const b = viewButton(page);
  if ((await b.getAttribute("aria-expanded")) !== "true") await b.click();
  await expect(viewMenu(page)).toBeVisible();
  await viewItem(page, name).click();
  await expect(viewMenu(page)).toBeHidden();
}

// aria-checked of an item, read with the menu closed or open.
export async function expectChecked(
  page: Page,
  name: string,
  value: boolean,
): Promise<void> {
  await expect(viewItem(page, name)).toHaveAttribute(
    "aria-checked",
    String(value),
  );
}
