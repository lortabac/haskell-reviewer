// Heads in lines on /changes (D-418), on fixtures/repos/heads.sh: the
// mini diff, "⋯ n lines", "Show all", no + where the head shows it
// all, s, Diff follows focus, no sideways scroll, axe.
import type { Locator, Page } from "@playwright/test";
import { expectNoAxeViolations, noSideways, themes } from "./support/a11y";
import { followOn, writeConfig } from "./support/config";
import { expect, test } from "./support/fixtures";
import type { Server } from "./support/server";
import { widen } from "./support/wideFont";

async function start(
  startServer: (o: { root: string; diff?: string }) => Promise<Server>,
  root: string,
): Promise<Server> {
  const server = await startServer({ root, diff: "HEAD~1..HEAD" });
  await server.waitForLog(/indexing: done/, 20_000);
  return server;
}

const main = (page: Page): Locator => page.locator("#main");
const entries = (page: Page): Locator =>
  main(page).locator("section.change-entry");
const entry = (page: Page, title: string): Locator =>
  entries(page).filter({
    has: page.locator(".change-title", { hasText: new RegExp(`^${title}$`) }),
  });
const status = (page: Page) => page.locator(".keys-status");
const rows = (e: Locator) => e.locator(".change-row .sig");
const toggle = (e: Locator) => e.locator(".change-diff-toggle");

async function openChanges(page: Page, server: Server, hash = "") {
  await page.goto(server.base + "changes" + hash);
  await expect(entries(page).first()).toBeVisible();
}

test("a record's change: the changed field, context, ⋯ n lines", async ({
  page,
  startServer,
  headsProject,
}) => {
  const server = await start(startServer, headsProject.root);
  await openChanges(page, server);
  const big = entry(page, "type Big");
  await expect(rows(big)).toHaveText([
    "data Big = Big",
    "b6 :: Int,",
    "b7 :: Int,",
    "b7 :: Bool,",
    "b8 :: Int,",
  ]);
  await expect(big.locator(".change-row-after mark")).toHaveText(["Bool"]);
  const elisions = big.locator(".change-elide");
  await expect(elisions).toHaveText(["Show ⋯ 5 lines", "Show ⋯ 14 lines"]);
  // The name says the count; the ⋯ is not read.
  await expect(elisions.nth(0)).toHaveAccessibleName("Show 5 lines");
  // A click: the lines show, focus on the first one.
  await elisions.nth(0).click();
  await expect(big.locator(".change-row[data-run]").first()).toBeFocused();
  await expect(rows(big).nth(1)).toHaveText("{ b1 :: Int,");
  // Enter on the last one, from the keyboard.
  const last = big.getByRole("button", { name: "Show 14 lines" });
  await last.focus();
  await expect(last).toBeFocused();
  await page.keyboard.press("Enter");
  const shown = big.locator('.change-row[data-run="1"]');
  await expect(shown).toBeFocused();
  await expect(shown.locator(".sig")).toHaveText("b9 :: Int,");
  await expect(big.locator(".change-elide")).toHaveCount(0);
  await expect(rows(big)).toHaveCount(24);
});

test("no + where the head shows it all; s says so; docs keep it", async ({
  page,
  startServer,
  headsProject,
}) => {
  const server = await start(startServer, headsProject.root);
  await openChanges(page, server);
  for (const t of ["type Big", "type Shape", "type E", "class Logger"]) {
    await expect(toggle(entry(page, t))).toHaveCount(0);
  }
  await expect(toggle(entry(page, "type Doc"))).toHaveCount(1);
  // A method keeps it: its body may have changed too.
  await expect(toggle(entry(page, "method logMsg"))).toHaveCount(1);
  const big = entry(page, "type Big");
  await big.focus();
  await expect(big).toBeFocused();
  await page.keyboard.press("s");
  await expect(status(page)).toHaveText(
    "No diff for this entry: the head shows the whole change.",
  );
  await expect(big.locator(".decl-diff")).toHaveCount(0);
  // Constructors, a GADT, a class: one line each, − above +.
  await expect(entry(page, "type Shape").locator(".change-row")).toHaveText([
    "data Shape",
    "= Circle Int",
    "| Square Int",
    "+After: | Tri Int Int Int",
  ]);
  await expect(entry(page, "type E").locator(".change-row")).toHaveText([
    "data E a where",
    "I :: Int -> E Int",
    "−Before: B :: Bool -> E Bool",
    "+After: B :: Bool -> Int -> E Bool",
  ]);
  await expect(entry(page, "class Logger").locator(".change-row")).toHaveText([
    "class Monad m => Logger m where",
    "−Before: {-# MINIMAL logMsg #-}",
    "+After: {-# MINIMAL logMsg | logText #-}",
  ]);
});

test("an added head: 12 lines, then Show all", async ({
  page,
  startServer,
  headsProject,
}) => {
  const server = await start(startServer, headsProject.root);
  await openChanges(page, server);
  const wide = entry(page, "type Wide");
  await expect(rows(wide)).toHaveCount(12);
  const all = wide.getByRole("button", { name: "Show all 32 lines" });
  await all.focus();
  await expect(all).toBeFocused();
  await page.keyboard.press("Enter");
  const first = wide.locator('.change-row[data-run="0"]');
  await expect(first).toBeFocused();
  await expect(first.locator(".sig")).toHaveText("w12 :: Int,");
  await expect(rows(wide)).toHaveCount(32);
  await expect(rows(wide).last()).toHaveText("}");
});

test("diff follows focus skips an entry with no diff; a hash lands on one", async ({
  page,
  startServer,
  headsProject,
  xdg,
}) => {
  await writeConfig(xdg.configHome, followOn);
  const server = await start(startServer, headsProject.root);
  await openChanges(page, server, "#Heads@type%3ADoc");
  const doc = entry(page, "type Doc");
  await expect(doc).toBeFocused();
  await expect(toggle(doc)).toHaveAttribute("aria-expanded", "true");
  // Shape comes next: Doc's diff closes, nothing opens.
  await page.keyboard.press("j");
  const shape = entry(page, "type Shape");
  await expect(shape).toBeFocused();
  await expect(toggle(doc)).toHaveAttribute("aria-expanded", "false");
  await expect(doc.locator(".decl-diff")).toHaveCount(0);
  await expect(shape.locator(".decl-diff")).toHaveCount(0);
  // A hash landing on one: focused, no diff.
  await openChanges(page, server, "#Heads@type%3ABig");
  const big = entry(page, "type Big");
  await expect(big).toBeFocused();
  await expect(big.locator(".decl-diff")).toHaveCount(0);
});

test("heads in lines: no sideways scroll with a wide font", async ({
  page,
  startServer,
  headsProject,
}) => {
  const server = await start(startServer, headsProject.root);
  await openChanges(page, server);
  await widen(page, "#main");
  for (const sizes of [
    [1280, 800],
    [1024, 700],
    [768, 700],
    [320, 640],
  ] as const) {
    await page.setViewportSize({ width: sizes[0], height: sizes[1] });
    await noSideways(page);
  }
  // Open every elision, then again.
  const elide = main(page).locator(".change-elide");
  while ((await elide.count()) > 0) await elide.first().click();
  await main(page).locator(".change-show-all").click();
  for (const w of [1280, 768, 320]) {
    await page.setViewportSize({ width: w, height: 640 });
    await noSideways(page);
  }
});

for (const t of themes) {
  test(`heads in lines: axe, ${t.scheme}`, async ({
    page,
    startServer,
    headsProject,
  }) => {
    await page.emulateMedia({ colorScheme: t.scheme });
    const server = await start(startServer, headsProject.root);
    await openChanges(page, server);
    await expectNoAxeViolations(page, `heads in lines (${t.scheme})`);
    const big = entry(page, "type Big");
    await big.locator(".change-elide").first().click();
    await expect(big.locator(".change-row[data-run]").first()).toBeFocused();
    await expectNoAxeViolations(page, `heads opened (${t.scheme})`);
  });
}
