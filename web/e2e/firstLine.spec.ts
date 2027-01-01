// g g and G (T09, D-423): first and last line, focus in the code.
// Focus is asserted, not the selection (WebKit drops it, D-278). Each
// key waits for its effect.
import type { Locator, Page } from "@playwright/test";
import { followOn, writeConfig } from "./support/config";
import { expect, test } from "./support/fixtures";
import type { Server } from "./support/server";

const big = "src/tree/data/lines-20k.txt";

const view = (page: Page): Locator => page.locator("main .code-view");
const cell = (page: Page, n: number): Locator =>
  view(page).locator(`.code-row[data-line="${n}"] .code-cell`);
const search = (page: Page): Locator =>
  page.locator(".search-box-header input");

async function openBig(page: Page, base: string): Promise<void> {
  await page.goto(base + big);
  await expect(view(page)).toBeVisible();
  await expect(cell(page, 1)).toBeAttached();
}

// The labels of the numbers in the row that has focus.
const focusedRow = (page: Page): Promise<string[]> =>
  page.evaluate(() =>
    [
      ...(document.activeElement
        ?.closest(".code-row")
        ?.querySelectorAll(".code-num[aria-label]") ?? []),
    ].map((e) => e.getAttribute("aria-label") ?? ""),
  );

test("source: g g from the sidebar, the toolbar and the search box; G at the end", async ({
  page,
  server,
}) => {
  await openBig(page, server.base);
  const froms: Array<() => Promise<void>> = [
    () => page.locator(".frame-sidebar a").first().focus(),
    () => page.getByRole("button", { name: "Find", exact: true }).focus(),
    async () => {
      await page.keyboard.press("/");
      await expect(search(page)).toBeFocused();
      // Nothing to close or clear: Esc leaves the box.
      await page.keyboard.press("Escape");
      await expect(search(page)).not.toBeFocused();
      await expect(page.locator("#main")).toBeFocused();
    },
  ];
  for (const from of froms) {
    await from();
    await page.keyboard.press("Shift+G");
    await expect(cell(page, 20000)).toBeFocused();
    await page.keyboard.press("ArrowUp");
    await expect(cell(page, 19999)).toBeFocused();
    await from();
    await page.keyboard.press("g");
    await page.keyboard.press("g");
    await expect(cell(page, 1)).toBeFocused();
    await expect.poll(() => view(page).evaluate((e) => e.scrollTop)).toBe(0);
    await page.keyboard.press("ArrowDown");
    await expect(cell(page, 2)).toBeFocused();
  }
});

test("source: g, a pause, g does nothing", async ({ page, server }) => {
  await openBig(page, server.base);
  await cell(page, 5).click({ position: { x: 2, y: 5 } });
  await expect(cell(page, 5)).toBeFocused();
  await page.keyboard.press("g");
  await page.waitForTimeout(1300);
  await page.keyboard.press("g");
  await page.waitForTimeout(300);
  await expect(cell(page, 5)).toBeFocused();
});

async function startDiff(
  startServer: (o: { root: string; diff?: string }) => Promise<Server>,
  root: string,
): Promise<Server> {
  const server = await startServer({ root, diff: "HEAD~1..HEAD" });
  await server.waitForLog(/indexing: done/, 20_000);
  return server;
}

// Ways to put focus outside the grid.
const outside: Record<string, (page: Page) => Promise<void>> = {
  sidebar: (page) => page.locator(".frame-sidebar a").first().focus(),
  toolbar: (page) =>
    page.getByRole("button", { name: "Find", exact: true }).focus(),
  search: async (page) => {
    await page.keyboard.press("/");
    await expect(search(page)).toBeFocused();
    await page.keyboard.press("Escape");
    await expect(page.locator("#main")).toBeFocused();
  },
};

for (const layout of ["unified", "split"]) {
  test(`diff ${layout}: g g and G reach the first and last row`, async ({
    page,
    startServer,
    diffviewProject,
  }) => {
    const server = await startDiff(startServer, diffviewProject.root);
    await page.setViewportSize({ width: 1400, height: 800 });
    await page.goto(server.base + `diff/big.txt?layout=${layout}`);
    const g = page.getByRole("grid", { name: /^Diff of / });
    await expect(g.locator(".code-row").first()).toBeVisible();
    for (const from of Object.values(outside)) {
      await from(page);
      await page.keyboard.press("Shift+G");
      await expect(g.locator(".code-cell:focus")).toBeVisible();
      await expect.poll(() => focusedRow(page)).toContain("added line 20000");
      await page.keyboard.press("ArrowUp");
      await expect.poll(() => focusedRow(page)).toContain("added line 19999");
      await from(page);
      await page.keyboard.press("g");
      await page.keyboard.press("g");
      await expect
        .poll(() => focusedRow(page))
        .toEqual(expect.arrayContaining([expect.stringMatching(/line 1$/)]));
      await page.keyboard.press("ArrowDown");
      await expect
        .poll(() => focusedRow(page))
        .toEqual(expect.arrayContaining([expect.stringMatching(/line 2$/)]));
    }
  });
}

test("diff split: g g and G keep the cursor's side", async ({
  page,
  startServer,
  diffviewProject,
}) => {
  const server = await startDiff(startServer, diffviewProject.root);
  await page.setViewportSize({ width: 1400, height: 800 });
  await page.goto(server.base + "diff/big.txt?layout=split");
  const g = page.getByRole("grid", { name: /^Diff of / });
  await expect(g.locator(".code-row").first()).toBeVisible();
  const cellOf = (label: string) =>
    g
      .locator(".diff-half", {
        has: page.locator(`.code-num[aria-label="${label}"]`),
      })
      .locator(".code-cell");
  await cellOf("removed line 3").click({ position: { x: 2, y: 5 } });
  await expect(cellOf("removed line 3")).toBeFocused();
  await page.keyboard.press("Shift+G");
  await expect(cellOf("removed line 20000")).toBeFocused();
  await page.keyboard.press("g");
  await page.keyboard.press("g");
  await expect(cellOf("removed line 1")).toBeFocused();
  // The head side too.
  await cellOf("added line 3").click({ position: { x: 2, y: 5 } });
  await expect(cellOf("added line 3")).toBeFocused();
  await page.keyboard.press("Shift+G");
  await expect(cellOf("added line 20000")).toBeFocused();
  await page.keyboard.press("g");
  await page.keyboard.press("g");
  await expect(cellOf("added line 1")).toBeFocused();
});

test("diff: g g on a gap row focuses its cell", async ({
  page,
  startServer,
  diffviewProject,
}) => {
  const server = await startDiff(startServer, diffviewProject.root);
  await page.setViewportSize({ width: 1400, height: 800 });
  await page.goto(server.base + "diff/src/Pairs.hs");
  const g = page.getByRole("grid", { name: /^Diff of / });
  await expect(g.locator(".diff-gap-cell")).toBeVisible();
  await page.locator(".frame-sidebar a").first().focus();
  await page.keyboard.press("g");
  await page.keyboard.press("g");
  await expect(g.locator(".diff-gap-cell").first()).toBeFocused();
});

test("docs: g g and G focus the first and last declaration", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base + "docs/tree/Shapes");
  const top = page.locator("main section.decl:not(section.decl section.decl)");
  await expect(top.first()).toBeVisible();
  await page.getByRole("button", { name: "Sidebar" }).focus();
  await page.keyboard.press("Shift+G");
  await expect(top.last()).toBeFocused();
  await page.keyboard.press("g");
  await page.keyboard.press("g");
  await expect(top.first()).toBeFocused();
  await expect.poll(() => page.evaluate(() => scrollY)).toBe(0);
});

test("changes: g g focuses the first entry, G the last line", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await startDiff(startServer, semanticProject.root);
  await page.goto(server.base + "changes");
  // Entries in a closed group are not stops.
  const entries = page
    .locator("#main section.change-entry")
    .filter({ visible: true });
  await expect(entries.first()).toBeVisible();
  await page.locator(".frame-sidebar a").first().focus();
  await page.keyboard.press("Shift+G");
  // Other changes come last (D-429).
  await expect(page.locator("#main li.change-other").last()).toBeFocused();
  await page.keyboard.press("g");
  await page.keyboard.press("g");
  await expect(entries.first()).toBeFocused();
});

test("home: g g focuses the heading, G says the bottom", async ({
  page,
  server,
}) => {
  await page.goto(server.base);
  const h1 = page.getByRole("heading", { name: "Home", level: 1 });
  await expect(h1).toBeVisible();
  await page.getByRole("button", { name: "Sidebar" }).focus();
  await page.keyboard.press("g");
  await page.keyboard.press("g");
  await expect(h1).toBeFocused();
  await page.getByRole("button", { name: "Sidebar" }).focus();
  await page.keyboard.press("Shift+G");
  await expect(page.locator(".keys-status")).toHaveText("Bottom of the page.");
  await expect(page.getByRole("button", { name: "Sidebar" })).toBeFocused();
});

test("changes with diff follows focus: g g and G close the last followed diff", async ({
  page,
  startServer,
  semanticProject,
  xdg,
}) => {
  await writeConfig(xdg.configHome, followOn);
  const server = await startDiff(startServer, semanticProject.root);
  await page.goto(server.base + "changes");
  const entries = page
    .locator("#main section.change-entry")
    .filter({ visible: true });
  await expect(entries.first()).toBeVisible();
  const toggle = (e: Locator) =>
    e.locator(":scope > .change-actions > button.change-diff-toggle");
  const first = entries.first();
  const last = entries.last();
  // Follow the diff of an entry that is neither first nor last.
  const n = await entries.count();
  let idx = -1;
  for (let i = 1; i < n - 1; i++) {
    if ((await toggle(entries.nth(i)).count()) > 0) {
      idx = i;
      break;
    }
  }
  expect(idx).toBeGreaterThan(0);
  const e = entries.nth(idx);
  await e.focus();
  await page.keyboard.press("j");
  await page.keyboard.press("k");
  await expect(e).toBeFocused();
  await expect(toggle(e)).toHaveAttribute("aria-expanded", "true");
  // The first entry has no diff button: the move closes the diff.
  expect(await toggle(first).count()).toBe(0);
  await page.keyboard.press("g");
  await page.keyboard.press("g");
  await expect(first).toBeFocused();
  await expect(toggle(e)).toHaveAttribute("aria-expanded", "false");
  await e.focus();
  await page.keyboard.press("j");
  await page.keyboard.press("k");
  await expect(toggle(e)).toHaveAttribute("aria-expanded", "true");
  // The last line of Other changes has no diff here (D-429).
  await page.keyboard.press("Shift+G");
  const lines = page.locator("#main li.change-other");
  await expect(lines.last()).toBeFocused();
  await expect(toggle(e)).toHaveAttribute("aria-expanded", "false");
  await lines.first().focus();
  await page.keyboard.press("k");
  await expect(last).toBeFocused();
  // The last entry has a diff: it follows.
  await expect(toggle(last)).toHaveAttribute("aria-expanded", "true");
});
