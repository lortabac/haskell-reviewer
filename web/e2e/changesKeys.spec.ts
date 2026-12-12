// 3 lands on an entry from docs, source and diff; 1, 2, 4 and y on a
// Changes entry; its row links; the hover card in an entry's diff
// (T10, D-392) on fixtures/repos/semantic.sh.
import type { Locator, Page } from "@playwright/test";
import { decode } from "cbor-x";
import { expectNoAxeViolations, noSideways, themes } from "./support/a11y";
import { grantClipboard, nextWrite, stubWriteText } from "./support/copy";
import { expect, tabKey, test } from "./support/fixtures";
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
const views = (page: Page) => page.getByRole("navigation", { name: "View" });

async function openChanges(page: Page, server: Server, hash = "") {
  await page.goto(server.base + "changes" + hash);
  await expect(entries(page).first()).toBeVisible();
}

// The Changes answer, once it is ready (not pending): the page has
// read it a moment later. Start it before the goto.
function readyAnswer(page: Page): Promise<unknown> {
  return page
    .waitForResponse(async (r) => {
      const u = new URL(r.url()).pathname;
      if (!u.endsWith("/api/changes")) return false;
      return (decode(await r.body()) as { kind: string }).kind === "ready";
    })
    .then(() =>
      page.evaluate(
        () =>
          new Promise((ok) =>
            requestAnimationFrame(() => requestAnimationFrame(ok)),
          ),
      ),
    );
}

// A source line, with the cursor on it, once the answer is in.
async function openSource(page: Page, server: Server, url: string, n: number) {
  const answered = readyAnswer(page);
  await page.goto(server.base + url);
  await answered;
  const cell = main(page).locator(`.code-row[data-line="${n}"] .code-cell`);
  await expect(cell).toBeVisible();
  await cell.click();
}

test("3 from docs: the focused declaration's entry; Back comes back", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await page.goto(server.base + "docs/head/Sig");
  const sig = main(page)
    .locator("section.decl")
    .filter({
      has: page.locator(":scope > .decl-head .sig", { hasText: /^sigF/ }),
    });
  await expect(sig).toBeVisible();
  await sig.focus();
  await expect(sig).toBeFocused();
  // The badge: the answer is in.
  await expect(sig.locator(":scope > .decl-head a.decl-change")).toBeVisible();
  await page.keyboard.press("3");
  await expect(page).toHaveURL(/\/changes#Sig@val%3AsigF$/);
  await expect(entry(page, "sigF")).toBeFocused();
  await page.goBack();
  await expect(page).toHaveURL(/\/docs\/head\/Sig#val%3AsigF$/);
  await expect(sig).toBeFocused();
});

test("3 from source: the entry at the cursor's line; 2 and Back", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openSource(page, server, "src/head/sem/src/Sig.hs", 4);
  await page.keyboard.press("3");
  await expect(page).toHaveURL(/\/changes#Sig@val%3AsigF$/);
  await expect(entry(page, "sigF")).toBeFocused();
  // 2: the entry's first line.
  await page.keyboard.press("2");
  await expect(page).toHaveURL(/\/src\/head\/sem\/src\/Sig\.hs#L3$/);
  await page.goBack();
  await expect(entry(page, "sigF")).toBeFocused();
});

test("3 from base source: a removed entry, and a moved one's base lines", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openSource(page, server, "src/base/sem/src/Removed.hs", 6);
  await expect(
    main(page).locator('[role="rowheader"][aria-label*=","]').first(),
  ).toBeAttached();
  await page.keyboard.press("3");
  await expect(page).toHaveURL(/\/changes#Removed@val%3AremovedT$/);
  await expect(entry(page, "removedT")).toBeFocused();
  await openSource(page, server, "src/base/sem/src/MoveFrom.hs", 9);
  await expect(
    main(page).locator('[role="rowheader"][aria-label*=","]').first(),
  ).toBeAttached();
  await page.keyboard.press("3");
  await expect(page).toHaveURL(/\/changes#MoveTo@val%3AmovedSig$/);
  await expect(entry(page, "movedSig")).toBeFocused();
});

test("3 from the diff view: the entry of the cursor's row", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  const answered = readyAnswer(page);
  await page.goto(server.base + "diff/sem/src/Body.hs#head-L4");
  await answered;
  const row = main(page).locator(".code-line-target");
  await expect(row).toBeVisible();
  await row.locator(".code-cell").click();
  await page.keyboard.press("3");
  await expect(page).toHaveURL(/\/changes#Body@val%3AbodyF$/);
  await expect(entry(page, "bodyF")).toBeFocused();
});

test("3 on a line with no entry: the top, and words", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openSource(page, server, "src/head/sem/src/Sig.hs", 1);
  await page.keyboard.press("3");
  await expect(page).toHaveURL(/\/changes$/);
  await expect(entries(page).first()).toBeVisible();
  await expect(status(page)).toHaveText("No changed declaration here.");
});

test("1, 2, 4 and y on a Changes entry; the header follows", async ({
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
  // No entry: said, and the header items are muted.
  await main(page).locator("h1").focus();
  await page.keyboard.press("1");
  await expect(status(page)).toHaveText("No entry here.");
  await expect(views(page)).toHaveText(
    "Docs (not available)Source (not available)ChangesDiff (not available)",
  );
  const sig = entry(page, "sigF");
  await sig.focus();
  await expect(views(page).getByRole("link", { name: "Docs" })).toHaveAttribute(
    "href",
    /\/docs\/head\/Sig#val%3AsigF$/,
  );
  await expect(views(page).getByRole("link", { name: "Diff" })).toHaveAttribute(
    "href",
    /\/diff\/sem\/src\/Sig\.hs#head-L3$/,
  );
  // y: its name.
  expect(await nextWrite(page, () => page.keyboard.press("y"))).toBe(
    "Sig.sigF",
  );
  await page.keyboard.press("1");
  await expect(page).toHaveURL(/\/docs\/head\/Sig#val%3AsigF$/);
  await page.goBack();
  await expect(sig).toBeFocused();
  await page.keyboard.press("4");
  await expect(page).toHaveURL(/\/diff\/sem\/src\/Sig\.hs#head-L3$/);
  // Loaded, so leaving doesn't cut a fetch short.
  await expect(main(page).locator(".code-line-target")).toBeVisible();
  await page.goBack();
  await expect(sig).toBeFocused();
  // A removed entry: base.
  const gone = entry(page, "removedT");
  await gone.focus();
  await page.keyboard.press("4");
  await expect(page).toHaveURL(/\/diff\/sem\/src\/Removed\.hs#base-L6$/);
  await expect(main(page).locator(".code-line-target")).toBeVisible();
  await page.goBack();
  await expect(gone).toBeFocused();
  // ] and b keep their words.
  await page.keyboard.press("]");
  await expect(status(page)).toHaveText("Not on this page.");
  await page.keyboard.press("b");
  await expect(status(page)).toHaveText("This page shows both sides.");
  // 2: the base source; leaving it after its diff loaded must log no
  // warning (the fixtures fail on one).
  await page.keyboard.press("2");
  await expect(page).toHaveURL(/\/src\/base\/sem\/src\/Removed\.hs#L6$/);
  await expect(main(page).locator(".code-line-target")).toBeVisible();
  await expect(
    main(page).locator('[role="rowheader"][aria-label*=","]').first(),
  ).toBeAttached();
  await page.goBack();
  await expect(gone).toBeFocused();
});

test("an entry's row: Docs, Source, Diff links and Copy", async ({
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
  const sig = entry(page, "sigF");
  const row = sig.locator(".change-actions");
  await expect(row.getByRole("link", { name: "Docs: sigF" })).toHaveAttribute(
    "href",
    /\/docs\/head\/Sig#val%3AsigF$/,
  );
  await expect(row.getByRole("link", { name: "Source: sigF" })).toHaveAttribute(
    "href",
    /\/src\/head\/sem\/src\/Sig\.hs#L3$/,
  );
  await expect(row.getByRole("link", { name: "Diff: sigF" })).toHaveAttribute(
    "href",
    /\/diff\/sem\/src\/Sig\.hs#head-L3$/,
  );
  expect(
    await nextWrite(page, () =>
      row.getByRole("button", { name: "Copy Sig.sigF" }).click(),
    ),
  ).toBe("Sig.sigF");
  await row.getByRole("link", { name: "Docs: sigF" }).click();
  await expect(page).toHaveURL(/\/docs\/head\/Sig#val%3AsigF$/);
});

test("the row shows on hover and with focus in the entry; + always", async ({
  page,
  browserName,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  const sig = entry(page, "sigF");
  const docs = sig.getByRole("link", { name: "Docs: sigF" });
  const plus = sig.getByRole("button", { name: /^Show diff of / });
  const opacity = (l: Locator) =>
    l.evaluate((el) => getComputedStyle(el).opacity);
  await page.mouse.move(0, 0);
  await main(page).locator("h1").focus();
  expect(await opacity(docs)).toBe("0");
  expect(await opacity(plus)).toBe("1");
  await sig.locator(".change-title-row").hover();
  await expect.poll(() => opacity(docs)).toBe("1");
  await page.mouse.move(0, 0);
  await expect.poll(() => opacity(docs)).toBe("0");
  // Tab: + then Docs, shown with focus in the entry.
  await plus.focus();
  await expect(plus).toBeFocused();
  await page.keyboard.press(tabKey(browserName));
  await expect(docs).toBeFocused();
  expect(await opacity(docs)).toBe("1");
});

test("hover in an entry's diff: a card on a word, Esc hides it", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  const sig = entry(page, "sigF");
  await sig.getByRole("button", { name: /^Show diff of / }).click();
  const word = sig.locator("tr.dd-insert span.code-hover").first();
  await expect(word).toBeVisible();
  await word.hover();
  const card = sig.locator(".code-card");
  await expect(card).toBeVisible();
  await expect(card).not.toBeEmpty();
  // Hoverable: the pointer can go onto the card.
  const b = await card.boundingBox();
  await page.mouse.move(b!.x + 2, b!.y + 2, { steps: 3 });
  await expect(card).toBeVisible();
  await page.keyboard.press("Escape");
  await expect(card).toBeHidden();
  // Not a link, not a Tab stop.
  await expect(sig.locator("tr.dd-row a")).toHaveCount(0);
});

test("no sideways scroll with the row and a diff open, wide font", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  await widen(page, "#main");
  for (const t of ["movedSig", "sigF", "bodyF"]) {
    await entry(page, t)
      .getByRole("button", { name: /^Show diff of / })
      .click();
    await expect(entry(page, t).locator("tr.dd-row").first()).toBeVisible();
  }
  for (const [w, h] of [
    [768, 900],
    [320, 640],
  ] as const) {
    await page.setViewportSize({ width: w, height: h });
    await noSideways(page);
  }
});

for (const t of themes) {
  test(`axe, ${t.scheme} theme: row links and a hover card`, async ({
    page,
    startServer,
    semanticProject,
  }) => {
    const server = await start(startServer, semanticProject.root);
    await page.emulateMedia({ colorScheme: t.scheme });
    await openChanges(page, server);
    const sig = entry(page, "sigF");
    await sig.getByRole("button", { name: /^Show diff of / }).click();
    await sig.locator("tr.dd-insert span.code-hover").first().hover();
    await expect(sig.locator(".code-card")).toBeVisible();
    await sig.focus();
    await expectNoAxeViolations(page, `changes keys (${t.scheme})`);
  });
}
