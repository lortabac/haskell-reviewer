// The outline popup in the source toolbar (D-420): "Outline (N) ▾", a
// list of the top-level declarations, each with its docs and its line.
// Opens on the entry around the cursor; arrows, Home / End, first
// letters; Esc or a press outside closes it; a line link puts focus on
// the line. No outline: the button is off, with the reason.
import type { Page } from "@playwright/test";
import { expectNoAxeViolations as axe, themes } from "./support/a11y";
import { expect, tabKey, test } from "./support/fixtures";
import { outlineLine, outlineName } from "./support/project";
import type { Server } from "./support/server";

const button = (page: Page) => page.locator("main .outline-button");
const popup = (page: Page) => page.locator("main .outline-popup");
const nav = (page: Page) => page.getByRole("navigation", { name: "Outline" });
const status = (page: Page) => page.locator(".keys-status");

// The entry's line link (i: 1-based).
const lineLink = (page: Page, i: number) =>
  nav(page)
    .getByRole("listitem")
    .nth(i - 1)
    .getByRole("link", { name: `line ${outlineLine(i)}`, exact: true });

// Outline.hs, its outline in.
async function open(page: Page, server: Server, hash = ""): Promise<void> {
  await page.goto(server.base + "src/tree/Outline.hs" + hash);
  await expect(button(page)).not.toHaveAttribute("aria-disabled", "true", {
    timeout: 20_000,
  });
  await expect(button(page)).toHaveText("Outline (90) ▾");
}

// The element is inside the list's visible box.
async function inList(page: Page, i: number): Promise<void> {
  await expect(async () => {
    const p = (await popup(page).boundingBox())!;
    const l = (await lineLink(page, i).boundingBox())!;
    expect(l.y).toBeGreaterThanOrEqual(p.y);
    expect(l.y + l.height).toBeLessThanOrEqual(p.y + p.height);
  }).toPass();
}

test("a long outline, by keyboard: opens on the cursor's entry", async ({
  page,
  startServer,
  outlineProject,
  browserName,
}) => {
  const server = await startServer({ root: outlineProject.root });
  // Inside entry 60 (its equation).
  await open(page, server, `#L${outlineLine(60) + 1}`);
  // From Find, Tab reaches it.
  await page.locator("main .code-find-button").focus();
  await expect(page.locator("main .code-find-button")).toBeFocused();
  await page.keyboard.press(tabKey(browserName));
  await expect(button(page)).toBeFocused();
  const boxTop = () =>
    page.locator("main .code-view").evaluate((b) => b.scrollTop);
  const before = await boxTop();
  await page.keyboard.press("Enter");
  await expect(nav(page)).toBeVisible();
  await expect(button(page)).toHaveAttribute("aria-expanded", "true");
  // Entry 60: focused, marked, scrolled into the list's box.
  await expect(lineLink(page, 60)).toBeFocused();
  await expect(lineLink(page, 60)).toHaveAttribute("aria-current", "location");
  await expect(nav(page).locator('[aria-current="location"]')).toHaveCount(1);
  await expect(nav(page).locator(".outline-current")).toHaveText(
    `${outlineName(60)} line ${outlineLine(60)}`,
  );
  await inList(page, 60);
  // Only the list moved: not the page, not the code box.
  expect(
    await page.evaluate(() => document.scrollingElement?.scrollTop ?? 0),
  ).toBe(0);
  expect(await boxTop()).toBe(before);
  // Down: entry 61; a letter: the next entry with it (kilo63).
  await page.keyboard.press("ArrowDown");
  await expect(lineLink(page, 61)).toBeFocused();
  await page.keyboard.press("k");
  await expect(lineLink(page, 63)).toBeFocused();
  // Left: its docs link.
  await page.keyboard.press("ArrowLeft");
  await expect(
    nav(page).getByRole("link", { name: outlineName(63), exact: true }),
  ).toBeFocused();
  await page.keyboard.press("ArrowRight");
  await expect(lineLink(page, 63)).toBeFocused();
  await page.keyboard.press("Home");
  await expect(lineLink(page, 1)).toBeFocused();
  await inList(page, 1);
  await page.keyboard.press("End");
  await expect(lineLink(page, 90)).toBeFocused();
  await inList(page, 90);
  // Enter on a line link: the URL, focus on that line, closed.
  await page.keyboard.press("Enter");
  await expect(page).toHaveURL(new RegExp(`#L${outlineLine(90)}$`));
  await expect(popup(page)).toBeHidden();
  const row = page.locator(`main .code-row[data-line="${outlineLine(90)}"]`);
  await expect(async () => {
    expect(await row.evaluate((r) => r.contains(document.activeElement))).toBe(
      true,
    );
  }).toPass();
});

test("Esc and a press outside close it", async ({
  page,
  startServer,
  outlineProject,
}) => {
  const server = await startServer({ root: outlineProject.root });
  await open(page, server);
  await button(page).click();
  await expect(nav(page)).toBeVisible();
  await expect(lineLink(page, 1)).toBeFocused();
  await page.keyboard.press("Escape");
  await expect(popup(page)).toBeHidden();
  await expect(button(page)).toBeFocused();
  await expect(button(page)).toHaveAttribute("aria-expanded", "false");
  // Again, then a press on the heading.
  await page.keyboard.press("Enter");
  await expect(nav(page)).toBeVisible();
  await page.locator("main h1").click();
  await expect(popup(page)).toBeHidden();
  // A click on a line link: closed, the line focused.
  await button(page).click();
  await lineLink(page, 30).click();
  await expect(page).toHaveURL(new RegExp(`#L${outlineLine(30)}$`));
  await expect(popup(page)).toBeHidden();
  const row = page.locator(`main .code-row[data-line="${outlineLine(30)}"]`);
  await expect(async () => {
    expect(await row.evaluate((r) => r.contains(document.activeElement))).toBe(
      true,
    );
  }).toPass();
});

for (const t of themes) {
  test(`axe with the popup open, ${t.scheme} theme`, async ({
    page,
    startServer,
    outlineProject,
  }) => {
    const server = await startServer({ root: outlineProject.root });
    await page.emulateMedia({ colorScheme: t.scheme });
    await open(page, server, `#L${outlineLine(40)}`);
    await button(page).click();
    await expect(lineLink(page, 40)).toBeFocused();
    await axe(page, `outline popup, ${t.scheme}`);
  });
}

test("no outline: off, with the reason, same width", async ({
  page,
  startServer,
  outlineProject,
}) => {
  const server = await startServer({ root: outlineProject.root });
  await open(page, server);
  const on = (await button(page).boundingBox())!.width;
  for (const path of ["notes.txt", "README.md"]) {
    await page.goto(server.base + "src/tree/" + path);
    await expect(page.locator("main .code-view")).toBeVisible();
    const b = button(page);
    await expect(b).toHaveText("Outline ▾");
    await expect(b).toHaveAttribute("aria-disabled", "true");
    await expect(b).toHaveAttribute("data-tip", "No outline for this file.");
    await expect(b).toHaveAccessibleDescription("No outline for this file.");
    // Within a pixel: the count has its room kept.
    const w = (await b.boundingBox())!.width;
    expect(Math.abs(w - on), path).toBeLessThanOrEqual(1);
    await b.focus();
    await expect(b).toBeFocused();
    await page.keyboard.press("Enter");
    await expect(status(page)).toHaveText("No outline for this file.");
    await expect(popup(page)).toBeHidden();
  }
});

test("a line link to the marked line: focus there, on the page", async ({
  page,
  startServer,
  outlineProject,
}) => {
  const server = await startServer({ root: outlineProject.root });
  // Short: the 12rem floor wins and the page scrolls.
  await page.setViewportSize({ width: 844, height: 390 });
  const n = outlineLine(30);
  await open(page, server, `#L${n}`);
  const row = page.locator(`main .code-row[data-line="${n}"]`);
  await expect(row).toBeVisible();
  // The page at its top, the line marked in the box.
  await page.evaluate(() => window.scrollTo(0, 0));
  await button(page).click();
  await expect(lineLink(page, 30)).toBeFocused();
  // The same URL: no navigation; the line still gets focus and comes
  // on the page.
  await lineLink(page, 30).click();
  await expect(popup(page)).toBeHidden();
  await expect(page).toHaveURL(new RegExp(`#L${n}$`));
  await expect(async () => {
    expect(await row.evaluate((r) => r.contains(document.activeElement))).toBe(
      true,
    );
  }).toPass();
  await expect(row).toBeInViewport();
});
