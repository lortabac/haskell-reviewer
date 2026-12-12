// Instance keys keep the module (D-407) on fixtures/repos/qualified.sh:
// two classes of one name on one type are two declarations, in docs
// and on /changes; the badge, the hash and 1 / 3 reach the right one.
import type { Locator, Page } from "@playwright/test";
import { expectNoAxeViolations, themes } from "./support/a11y";
import { expect, test } from "./support/fixtures";
import type { Server } from "./support/server";

async function start(
  startServer: (o: { root: string; diff?: string }) => Promise<Server>,
  root: string,
): Promise<Server> {
  const server = await startServer({ root, diff: "HEAD~1..HEAD" });
  await server.waitForLog(/indexing: done/, 20_000);
  return server;
}

const main = (page: Page): Locator => page.locator("#main");

// An instance in docs, by the class as written.
const inst = (page: Page, cls: string): Locator =>
  main(page)
    .locator("section.decl")
    .filter({
      has: page.locator(":scope > .decl-head .sig", {
        hasText: new RegExp(`^instance ${cls.replace(/\./g, "\\.")} T`),
      }),
    });

const badge = (l: Locator): Locator =>
  l.locator(":scope > .decl-head a.decl-change");

const entries = (page: Page): Locator =>
  main(page).locator("section.change-entry");

const entry = (page: Page, title: string): Locator =>
  entries(page).filter({
    has: page.locator(".change-title", {
      hasText: new RegExp(`^${title.replace(/\./g, "\\.")}$`),
    }),
  });

test("docs: the hash focuses the right instance; only it has a badge", async ({
  page,
  startServer,
  qualifiedProject,
}) => {
  const server = await start(startServer, qualifiedProject.root);
  await page.goto(server.base + "docs/head/A#inst%3AC2.C%3AT");
  const c2 = inst(page, "C2.C");
  await expect(c2).toBeFocused();
  await expect(badge(c2)).toHaveText("body changed (open in Changes)");
  await expect(badge(inst(page, "C1.C"))).toHaveCount(0);
});

test("changes: one entry, no notice; the hash lands on it", async ({
  page,
  startServer,
  qualifiedProject,
}) => {
  const server = await start(startServer, qualifiedProject.root);
  await page.goto(server.base + "changes#A@inst%3AC2.C%3AT");
  const e = entry(page, "instance C2.C T");
  await expect(e).toBeFocused();
  await expect(entries(page)).toHaveCount(1);
  await expect(main(page).getByText(/share a key/)).toHaveCount(0);
  // Its diff follows (D-404): wait for it before leaving.
  await expect(e.locator(".decl-diff .dd-box")).toBeVisible();
});

test("3 from docs and 1 back land on the same instance", async ({
  page,
  startServer,
  qualifiedProject,
}) => {
  const server = await start(startServer, qualifiedProject.root);
  await page.goto(server.base + "docs/head/A#inst%3AC2.C%3AT");
  const c2 = inst(page, "C2.C");
  await expect(c2).toBeFocused();
  // The badge: the answer is in.
  await expect(badge(c2)).toBeVisible();
  await page.keyboard.press("3");
  await expect(page).toHaveURL(/\/changes#A@inst%3AC2\.C%3AT$/);
  const e = entry(page, "instance C2.C T");
  await expect(e).toBeFocused();
  await expect(e.locator(".decl-diff .dd-box")).toBeVisible();
  await page.keyboard.press("1");
  await expect(page).toHaveURL(/\/docs\/head\/A#inst%3AC2\.C%3AT$/);
  await expect(inst(page, "C2.C")).toBeFocused();
});

for (const t of themes) {
  test(`axe, ${t.scheme} theme: two instances of one name`, async ({
    page,
    startServer,
    qualifiedProject,
  }) => {
    const server = await start(startServer, qualifiedProject.root);
    await page.emulateMedia({ colorScheme: t.scheme });
    await page.goto(server.base + "docs/head/A#inst%3AC2.C%3AT");
    await expect(inst(page, "C2.C")).toBeFocused();
    await expect(badge(inst(page, "C2.C"))).toBeVisible();
    await expectNoAxeViolations(page, `docs, qualified (${t.scheme})`);
    await page.goto(server.base + "changes#A@inst%3AC2.C%3AT");
    const e = entry(page, "instance C2.C T");
    await expect(e).toBeFocused();
    await expect(e.locator(".decl-diff .dd-box")).toBeVisible();
    await expectNoAxeViolations(page, `changes, qualified (${t.scheme})`);
  });
}
