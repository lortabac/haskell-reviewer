// The Changes view (D-386, D-388, D-389) on fixtures/repos/semantic.sh:
// groups, heads and marks, the inferred tip, j / k, the header, a hash
// URL, browse mode, entry diffs, split pairs, an old ?only=movements
// URL, sticky headings, title underlines, Other changes, axe.
import type { Locator, Page } from "@playwright/test";
import { encode } from "cbor-x";
import { expectNoAxeViolations, noSideways, themes } from "./support/a11y";
import { grantClipboard, nextWrite, stubWriteText } from "./support/copy";
import { expect, tabKey, test } from "./support/fixtures";
import type { Server } from "./support/server";
import { widen } from "./support/wideFont";

const diff = "HEAD~1..HEAD";

async function start(
  startServer: (o: { root: string; diff?: string }) => Promise<Server>,
  root: string,
  withDiff = true,
): Promise<Server> {
  const server = await startServer(withDiff ? { root, diff } : { root });
  await server.waitForLog(/indexing: done/, 20_000);
  return server;
}

const main = (page: Page): Locator => page.locator("#main");
const entries = (page: Page): Locator =>
  main(page).locator("section.change-entry");
// Not a bundle: a member's title is in a bundle too (D-405).
const entry = (page: Page, title: string): Locator =>
  entries(page).filter({
    has: page.locator(":scope > .change-title-row > .change-title", {
      hasText: new RegExp(`^${title}$`),
    }),
  });
const status = (page: Page) => page.locator(".keys-status");

async function openChanges(page: Page, server: Server, hash = "") {
  await page.goto(server.base + "changes" + hash);
  await expect(entries(page).first()).toBeVisible();
}

// An instance bundle (D-405) by its subject, and its details.
const bundle = (page: Page, subject: string): Locator =>
  entries(page).filter({
    has: page.locator(":scope > details > summary .change-title", {
      hasText: new RegExp(`^instances of ${subject} \\(\\d+\\)$`),
    }),
  });
const bundleDetails = (page: Page, subject: string): Locator =>
  bundle(page, subject).locator(":scope > details");

// The focused entry's title, once it has one.
async function focusedIs(page: Page, title: string) {
  await expect(entry(page, title)).toBeFocused();
}

test("groups in order, closed ones, heads with marks", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  await expect(main(page).locator("h1")).toHaveText("Changes");
  await expect(main(page).locator("details.change-group h2")).toHaveText([
    "Signature changes (14)",
    "Added (18)",
    "Removed (3)",
    "Body changes (4)",
    "Docs changes (1)",
    "Moved or renamed only (2)",
    "Formatting only (2)",
  ]);
  const groups = main(page).locator("details.change-group");
  await expect(groups.nth(5)).not.toHaveAttribute("open", /.*/);
  await expect(groups.nth(6)).not.toHaveAttribute("open", /.*/);
  await expect(groups.nth(0)).toHaveAttribute("open", "");
  await expect(main(page).locator(".changes-summary")).toHaveText(
    "44 entries in 21 modules.",
  );
  const named = entry(page, "class Named");
  await expect(named.locator(".change-head-before")).toHaveText(
    "−Before: class Named a where",
  );
  await expect(named.locator(".change-head-after mark")).toHaveText([
    "Show",
    "a",
    "=>",
  ]);
  const area = entry(page, "method area");
  await expect(area.locator(".change-head-after mark")).toHaveText(["Integer"]);
  // The module heading links to its docs.
  await expect(
    main(page).getByRole("link", { name: "Class", exact: true }).first(),
  ).toHaveAttribute("href", /\/docs\/head\/Class$/);
});

test("inferred: the score in its tip and its description", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  const body = entry(page, "newBody");
  await expect(body.locator(".change-flag").first()).toHaveText(
    "renamed from oldBody",
  );
  const inferred = body.getByRole("button", { name: "inferred" });
  await expect(inferred).toHaveAccessibleDescription(
    "Paired by similarity: 87%",
  );
  await expect(inferred).toHaveAttribute(
    "data-tip",
    "Paired by similarity: 87%",
  );
  await inferred.click();
  await expect(status(page)).toHaveText("Paired by similarity: 87%");
});

test("j / k and n / p move between entries; closed groups are skipped", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  await main(page).locator("h1").focus();
  await page.keyboard.press("j");
  await focusedIs(page, "class Named");
  await page.keyboard.press("j");
  await focusedIs(page, "method area");
  await page.keyboard.press("k");
  await focusedIs(page, "class Named");
  await page.keyboard.press("n");
  await focusedIs(page, "method area");
  await page.keyboard.press("p");
  await focusedIs(page, "class Named");
  // The last open entry is in Docs changes: then no more.
  await entry(page, "docsF").focus();
  await page.keyboard.press("j");
  await expect(status(page)).toHaveText("No more changes.");
  await focusedIs(page, "docsF");
});

test("header: Changes current, sides off, Copy location, ] and 4", async ({
  page,
  context,
  browserName,
  startServer,
  semanticProject,
}) => {
  await grantClipboard(context, browserName);
  await stubWriteText(page);
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  const views = page.getByRole("navigation", { name: "View" });
  await expect(views.locator('[aria-current="page"]')).toHaveText("Changes");
  await expect(views).toHaveText(
    "Docs (not available)Source (not available)ChangesDiff (not available)",
  );
  const sides = page.getByRole("group", { name: "Side" });
  for (const s of ["base", "head"]) {
    const b = sides.getByRole("button", { name: s });
    await expect(b).toHaveAttribute("aria-disabled", "true");
    await expect(b).toHaveAccessibleDescription("This page shows both sides.");
  }
  await main(page).locator("h1").focus();
  await page.keyboard.press("j");
  await focusedIs(page, "class Named");
  const text = await nextWrite(page, () =>
    page.getByRole("button", { name: "Copy location" }).click(),
  );
  expect(text).toBe("sem/src/Class.hs:7");
  await entry(page, "class Named").focus();
  await page.keyboard.press("]");
  await expect(status(page)).toHaveText("Not on this page.");
  await page.keyboard.press("b");
  await expect(status(page)).toHaveText("This page shows both sides.");
  // 1, 2 and 4 go by the focused entry (changesKeys.spec.ts): none, no
  // move.
  await main(page).locator("h1").focus();
  await page.keyboard.press("4");
  await expect(status(page)).toHaveText("No entry here.");
});

test("3 from docs (no declaration focused) and Home; 4 from source to the diff", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await page.goto(server.base + "docs/head/Sig");
  await expect(main(page).locator("h1").first()).toBeVisible();
  await main(page).locator("h1").first().focus();
  // A badge: the answer is in.
  await expect(main(page).locator("a.decl-change").first()).toBeVisible();
  await page.keyboard.press("3");
  // The first declaration on screen.
  await expect(page).toHaveURL(/\/changes#Sig@val%3AsigF$/);
  await expect(entries(page).first()).toBeVisible();
  await page.goBack();
  await expect(page).toHaveURL(/\/docs\/head\/Sig$/);
  // Home: the Changes item is live (D-388).
  await page.goto(server.base);
  await expect(main(page).locator("h1")).toHaveText("Home");
  const item = page
    .getByRole("navigation", { name: "View" })
    .getByRole("link", { name: "Changes" });
  await expect(item).toHaveAttribute("href", /\/changes$/);
  await main(page).locator("h1").focus();
  await page.keyboard.press("3");
  await expect(page).toHaveURL(/\/changes$/);
  await expect(entries(page).first()).toBeVisible();
  // 4 from the source view: the diff (D-379).
  await page.goto(server.base + "src/head/sem/src/Sig.hs#L3");
  await expect(main(page).locator(".code-view")).toBeVisible();
  await main(page).locator('.code-row[data-line="3"] .code-cell').click();
  await page.keyboard.press("4");
  await expect(page).toHaveURL(/\/diff\/sem\/src\/Sig\.hs#head-L3$/);
});

test("a hash URL focuses its entry, opening its group", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server, "#Fmt@val%3AfmtF");
  await focusedIs(page, "fmtF");
  await expect(
    main(page).locator('details.change-group[data-change="formatting"]'),
  ).toHaveAttribute("open", "");
  // Its diff follows (D-404): wait for it before the next page load,
  // else WebKit reports the cut fetch as a page error.
  await expect(entry(page, "fmtF").locator(".decl-diff .dd-box")).toBeVisible();
  await openChanges(page, server, "#Nope@val%3Ax");
  await expect(status(page)).toHaveText("Entry not found.");
});

test("titles are permalinks: Tab and Enter reach an entry", async ({
  page,
  browserName,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  // The hash differs: no title is "current".
  await expect(main(page).locator(".change-title a[aria-current]")).toHaveCount(
    0,
  );
  const link = entry(page, "method area").locator(".change-title a");
  await link.focus();
  await expect(link).toBeFocused();
  await page.keyboard.press("Enter");
  await expect(page).toHaveURL(/\/changes#Class@val%3Aarea$/);
  await focusedIs(page, "method area");
  // Tab from the entry: its title link again (the next stop).
  await page.keyboard.press(tabKey(browserName));
  await expect(link).toBeFocused();
});

test("browse mode: Not in diff mode", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root, false);
  await page.goto(server.base + "changes");
  await expect(main(page)).toContainText("Not in diff mode.");
  await expect(
    page.getByRole("navigation", { name: "View" }).getByText("Changes"),
  ).toHaveCount(0);
});

test("no sideways scroll: 1280, 1024, 768, 320, diffs open, wide font", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  await widen(page, "#main");
  for (const t of ["movedSig", "newBody", "bodyF"]) {
    await entry(page, t)
      .getByRole("button", { name: /^Show diff of / })
      .click();
    await expect(entry(page, t).locator("tr.dd-row").first()).toBeVisible();
  }
  // Open instance bundles too (D-405); App's has a long label list.
  for (const b of ["Kept", "App"]) {
    await bundle(page, b).locator(":scope > details > summary").click();
    await expect(bundleDetails(page, b)).toHaveAttribute("open", "");
  }
  await expect(bundle(page, "App").locator(".change-bundle-labels")).toHaveText(
    "Applicative, Functor, Monad, MonadReader Env App, MonadState S App",
  );
  for (const [w, h] of [
    [1280, 900],
    [1024, 900],
    [768, 900],
    [320, 640],
  ] as const) {
    await page.setViewportSize({ width: w, height: h });
    await noSideways(page);
  }
});

test("an entry's diff: rows, marks, two paths; s and Enter", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  const body = entry(page, "bodyF");
  await body.focus();
  await focusedIs(page, "bodyF");
  await page.keyboard.press("s");
  const toggle = body.getByRole("button", { name: /^Hide diff of / });
  await expect(toggle).toHaveAttribute("aria-expanded", "true");
  const rows = body.locator("tr.dd-row");
  await expect(rows).toHaveCount(3);
  await expect(body.locator("mark.dd-mark")).toHaveText(["2", "3"]);
  await expect(body.locator("caption")).toHaveText("sem/src/Body.hs");
  // Highlighted once api/source answers.
  await expect(rows.first().locator(".hl-typeCon").first()).toHaveText("Int");
  // A moved entry: both paths.
  const moved = entry(page, "movedSig");
  await moved.getByRole("button", { name: /^Show diff of / }).click();
  await expect(moved.locator("caption")).toHaveText(
    "sem/src/MoveFrom.hs → sem/src/MoveTo.hs",
  );
  await expect(moved.locator("tr.dd-insert mark.dd-mark").first()).toHaveText(
    "Integer",
  );
  // Enter on the entry: its source; Back focuses it again, diff open.
  await body.focus();
  await focusedIs(page, "bodyF");
  await page.keyboard.press("Enter");
  await expect(page).toHaveURL(/\/src\/head\/sem\/src\/Body\.hs#L3$/);
  await page.goBack();
  await expect(page).toHaveURL(/\/changes$/);
  await focusedIs(page, "bodyF");
  await expect(
    entry(page, "bodyF").getByRole("button", { name: /^Hide diff of / }),
  ).toHaveAttribute("aria-expanded", "true");
});

test("Show as removed + added, Pair again; Back keeps the split", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  await entry(page, "newBody")
    .getByRole("button", { name: "Show as removed + added" })
    .click();
  await expect(status(page)).toHaveText("Shown as removed + added.");
  await focusedIs(page, "newBody");
  const groupOf = (t: string) =>
    entry(page, t).locator("xpath=ancestor::details[1]");
  await expect(groupOf("newBody")).toHaveAttribute("data-change", "added");
  await expect(groupOf("oldBody")).toHaveAttribute("data-change", "removed");
  await expect(entry(page, "oldBody").locator(".change-flag")).toHaveText(
    "was paired with newBody",
  );
  // A half's diff: its own side only.
  const old = entry(page, "oldBody");
  await old.getByRole("button", { name: /^Show diff of / }).click();
  await expect(old.locator("tr.dd-delete")).toHaveCount(2);
  await expect(old.locator("tr.dd-insert")).toHaveCount(0);
  // Away and Back: still split.
  await page.goto(server.base + "docs/head/Sig");
  await expect(main(page).locator("h1").first()).toBeVisible();
  await page.goBack();
  await expect(entry(page, "oldBody")).toBeVisible();
  await entry(page, "oldBody")
    .getByRole("button", { name: "Pair again" })
    .click();
  await expect(status(page)).toHaveText("Paired again.");
  await focusedIs(page, "newBody");
  await expect(groupOf("newBody")).toHaveAttribute("data-change", "body");
  await expect(entry(page, "oldBody")).toHaveCount(0);
});

test("an old ?only=movements URL shows everything, and drops it", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await page.goto(server.base + "changes?only=movements#Body@val%3AbodyF");
  await focusedIs(page, "bodyF");
  await expect(page).toHaveURL(/\/changes#Body@val%3AbodyF$/);
  await expect(main(page).locator(".changes-summary")).toHaveText(
    "44 entries in 21 modules.",
  );
  await expect(
    main(page).getByRole("checkbox", { name: "Movements only" }),
  ).toHaveCount(0);
});

// Boxes of the open group's summary, a module's h3 and an entry.
async function box(l: Locator) {
  const b = await l.boundingBox();
  if (b === null) throw new Error("not shown");
  return { top: b.y, bottom: b.y + b.height };
}

test("sticky: the group's and the module's headings; j; closing", async ({
  page,
  browserName,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  const group = main(page).locator(
    'details.change-group[data-change="signature"]',
  );
  const summary = group.locator("> summary");
  // A module with two entries or more, so its h3 can stick.
  const mod = group
    .locator("section.change-module")
    .filter({
      has: page.locator("section.change-entry + section.change-entry"),
    })
    .first();
  const h3 = mod.locator("> h3");
  for (const width of [1024, 768]) {
    await page.setViewportSize({ width, height: 500 });
    // The module's top just above the view.
    await mod.evaluate((el) =>
      window.scrollTo(0, el.getBoundingClientRect().top + window.scrollY + 5),
    );
    await expect
      .poll(async () => Math.abs((await box(summary)).top))
      .toBeLessThanOrEqual(1);
    const s = await box(summary);
    await expect
      .poll(async () => Math.abs((await box(h3)).top - s.bottom))
      .toBeLessThanOrEqual(1);
    // j: the next entry lands under both headings.
    await mod.locator("section.change-entry").first().focus();
    await page.keyboard.press("j");
    const next = mod.locator("section.change-entry").nth(1);
    await expect(next).toBeFocused();
    await expect
      .poll(async () => (await box(next)).top - (await box(h3)).bottom)
      .toBeGreaterThanOrEqual(-1);
    expect((await box(h3)).top).toBeGreaterThanOrEqual(s.bottom - 1);
    // Shift+Tab: the previous entry's last button, not under the
    // headings (WCAG 2.4.11).
    await page.keyboard.press(`Shift+${tabKey(browserName)}`);
    const prev = mod.locator("section.change-entry").first();
    const button = prev.locator(".change-actions > :last-child");
    await expect(button).toBeFocused();
    await expect
      .poll(async () => (await box(button)).top - (await box(h3)).bottom)
      .toBeGreaterThanOrEqual(-1);
  }
  // A click on the stuck summary closes the group: it stays in view.
  await summary.click();
  await expect(group).not.toHaveAttribute("open", /.*/);
  await expect(summary).toBeInViewport();
});

test("titles and module names: underlined on hover and focus only", async ({
  page,
  browserName,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  const named = entry(page, "class Named");
  const link = named.locator("h4.change-title a");
  const line = (l: Locator) =>
    l.evaluate((el) => getComputedStyle(el).textDecorationLine);
  await page.mouse.move(0, 0);
  expect(await line(link)).toBe("none");
  const mod = main(page).locator(".change-module > h3 > a").first();
  expect(await line(mod)).toBe("none");
  await link.hover();
  await expect.poll(() => line(link)).toBe("underline");
  await mod.hover();
  await expect.poll(() => line(mod)).toBe("underline");
  await page.mouse.move(0, 0);
  await expect.poll(() => line(link)).toBe("none");
  // Tab from the entry: its title link first.
  await named.focus();
  await expect(named).toBeFocused();
  await page.keyboard.press(tabKey(browserName));
  await expect(link).toBeFocused();
  await expect.poll(() => line(link)).toBe("underline");
  // Row links keep theirs.
  expect(await line(named.locator(".change-docs"))).toBe("underline");
});

test("Other changes: a line each, links to the file diff", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  const others = main(page).locator("details.changes-others");
  await expect(others.locator("h2")).toHaveText("Other changes (12)");
  await expect(others.locator("li")).toHaveCount(12);
  await others.getByRole("link", { name: "splice, line 7" }).click();
  await expect(page).toHaveURL(/\/diff\/sem\/src\/Splice\.hs#head-L7$/);
});

for (const t of themes) {
  test(`axe, ${t.scheme} theme: pending and ready`, async ({
    page,
    startServer,
    semanticProject,
  }) => {
    const server = await start(startServer, semanticProject.root);
    await page.emulateMedia({ colorScheme: t.scheme });
    // Pending: a made-up answer (the real one is ready by now).
    const pending = encode({
      generation: 1,
      kind: "pending",
      ready: 12,
      total: 40,
    }) as Uint8Array;
    await page.route("**/api/changes", (route) =>
      route.fulfill({
        status: 200,
        contentType: "application/cbor",
        body: Buffer.from(pending),
      }),
    );
    await page.goto(server.base + "changes");
    await expect(main(page)).toContainText("Loading changes… 12 of 40 modules");
    await expectNoAxeViolations(page, `changes, pending (${t.scheme})`);
    await page.unroute("**/api/changes");
    await openChanges(page, server);
    // Open the closed groups too.
    const closed = main(page).locator(
      "details.change-group:not([open]) > summary",
    );
    await expect(closed).toHaveCount(2);
    await closed.first().click();
    await expect(closed).toHaveCount(1);
    await closed.first().click();
    await expect(closed).toHaveCount(0);
    await entry(page, "newBody").getByRole("button").first().focus();
    // Entry diffs, a split pair, Other changes.
    for (const e of ["bodyF", "movedSig"]) {
      await entry(page, e)
        .getByRole("button", { name: /^Show diff of / })
        .click();
      await expect(entry(page, e).locator("tr.dd-row").first()).toBeVisible();
    }
    await entry(page, "newBody")
      .getByRole("button", { name: "Show as removed + added" })
      .click();
    await expect(entry(page, "oldBody")).toBeVisible();
    // One instance bundle open, one closed (D-405).
    await bundle(page, "Kept").locator(":scope > details > summary").click();
    await expect(bundleDetails(page, "Kept")).toHaveAttribute("open", "");
    await expectNoAxeViolations(page, `changes, ready (${t.scheme})`);
    // Scrolled (headings stuck), an entry hovered: its row shows.
    await page.setViewportSize({ width: 1024, height: 500 });
    await entry(page, "bodyF").scrollIntoViewIfNeeded();
    await entry(page, "bodyF").hover();
    await expectNoAxeViolations(page, `changes, stuck (${t.scheme})`);
  });
}

test("instance bundles: one j stop; s opens, then members; Back keeps it open", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  const fresh = bundle(page, "Fresh");
  await expect(fresh.locator(":scope > details > summary")).toContainText(
    "instances of Fresh (3)",
  );
  await expect(fresh.locator(".change-bundle-labels")).toHaveText(
    "Eq, Ord, Show",
  );
  await expect(bundleDetails(page, "Fresh")).not.toHaveAttribute("open", /.*/);
  // Right after the type's own entry.
  await expect(
    entry(page, "type Fresh").locator("xpath=following-sibling::section[1]"),
  ).toHaveAttribute("data-key", /^bundle:head Bundle added instance Fresh$/);
  await entry(page, "type Fresh").focus();
  await focusedIs(page, "type Fresh");
  await page.keyboard.press("j");
  await expect(fresh).toBeFocused();
  // Closed: the members are no stops.
  await page.keyboard.press("j");
  await focusedIs(page, "type Env");
  await page.keyboard.press("k");
  await expect(fresh).toBeFocused();
  // Diff follows focus never opens it. It would open 120 ms after the
  // move (followDelay): 300 ms is well past that.
  await page.waitForTimeout(300);
  await expect(bundleDetails(page, "Fresh")).not.toHaveAttribute("open", /.*/);
  await page.keyboard.press("s");
  await expect(bundleDetails(page, "Fresh")).toHaveAttribute("open", "");
  await page.keyboard.press("j");
  await focusedIs(page, "instance Eq Fresh");
  await page.keyboard.press("k");
  await expect(fresh).toBeFocused();
  // 1 goes to its first member's docs; Back: open, focused.
  await page.keyboard.press("1");
  await expect(page).toHaveURL(/\/docs\/head\/Bundle#inst%3AEq%3AFresh$/);
  await page.goBack();
  await expect(fresh).toBeFocused();
  await expect(bundleDetails(page, "Fresh")).toHaveAttribute("open", "");
  // Enter closes it.
  await page.keyboard.press("Enter");
  await expect(bundleDetails(page, "Fresh")).not.toHaveAttribute("open", /.*/);
  await expect(page).toHaveURL(/\/changes$/);
});
