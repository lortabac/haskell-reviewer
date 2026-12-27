// 200% text the way users get it: the browser's default font size at
// 32px (the root and the media queries both double). Chromium only: a
// CDP call, so it needs a Chromium page.
import type { Page } from "@playwright/test";
import { expect } from "@playwright/test";

// Call before page.goto: it stays for later loads.
export async function setDefaultFont32(page: Page): Promise<void> {
  const cdp = await page.context().newCDPSession(page);
  await cdp.send("Page.setFontSizes", { fontSizes: { standard: 32 } });
}

// After a load: the setting really took, so the test isn't a 100% run.
export async function expectRoot32(page: Page, what: string): Promise<void> {
  expect(
    await page.evaluate(
      () => getComputedStyle(document.documentElement).fontSize,
    ),
    `${what}: root size`,
  ).toBe("32px");
}
