// Change badges on the docs page (D-391) on fixtures/repos/semantic.sh:
// badges on both sides, the /changes entry and Back, "Removed in this
// change", moves and renames, instance lists, n / p, 4, browse mode,
// widths, axe.
import type { Locator, Page } from "@playwright/test";
import { expectNoAxeViolations, noSideways, themes } from "./support/a11y";
import { expect, test } from "./support/fixtures";
import type { Server } from "./support/server";
import { widen } from "./support/wideFont";

async function start(
  startServer: (o: { root: string; diff?: string }) => Promise<Server>,
  root: string,
  withDiff = true,
): Promise<Server> {
  const server = await startServer(
    withDiff ? { root, diff: "HEAD~1..HEAD" } : { root },
  );
  await server.waitForLog(/indexing: done/, 20_000);
  return server;
}

const main = (page: Page): Locator => page.locator("#main");
const status = (page: Page) => page.locator(".keys-status");

// A declaration by the start of its head.
const decl = (page: Page, head: string): Locator =>
  main(page)
    .locator("section.decl")
    .filter({
      has: page.locator(":scope > .decl-head .sig", {
        hasText: new RegExp(`^${head}`),
      }),
    });

const badge = (l: Locator): Locator =>
  l.locator(":scope > .decl-head a.decl-change");

async function openDocs(page: Page, server: Server, path: string) {
  await page.goto(server.base + "docs/" + path);
  await expect(main(page).locator("section.decl").first()).toBeVisible();
}

// A badge's text: its words, then the screen reader's.
const sr = (words: string) => `${words} (open in Changes)`;

const removedBlock = (page: Page) => main(page).locator("section.docs-removed");
// Its toggle: the button in its heading (D-408).
const removedButton = (page: Page) =>
  removedBlock(page).locator(":scope > h2 > button");

test("head: a badge goes to its entry; Back comes to the declaration", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openDocs(page, server, "head/Sig");
  const sig = decl(page, "sigF");
  await expect(badge(sig)).toHaveText(sr("signature changed"));
  await expect(badge(sig)).toHaveAttribute("data-tip", "Open in Changes");
  await expect(badge(sig)).toHaveAccessibleName(
    "signature changed (open in Changes)",
  );
  await badge(sig).click();
  await expect(page).toHaveURL(/\/changes#Sig@val%3AsigF$/);
  const entry = main(page)
    .locator("section.change-entry")
    .filter({ has: page.locator(".change-title", { hasText: /^sigF$/ }) });
  await expect(entry).toBeFocused();
  await page.goBack();
  await expect(page).toHaveURL(/\/docs\/head\/Sig#val%3AsigF$/);
  await expect(decl(page, "sigF")).toBeFocused();
});

test("base: badges too, to the same entry", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openDocs(page, server, "base/Sig");
  const sig = decl(page, "sigF");
  await expect(badge(sig)).toHaveText(sr("signature changed"));
  await badge(sig).click();
  await expect(page).toHaveURL(/\/changes#Sig@val%3AsigF$/);
  await page.goBack();
  await expect(decl(page, "sigF")).toBeFocused();
  // Removed on base: a badge; no Removed block on base.
  await openDocs(page, server, "base/Removed");
  await expect(badge(decl(page, "removedT"))).toHaveText(sr("removed"));
  await expect(removedBlock(page)).toHaveCount(0);
});

test("Removed in this change: closed, then the items", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openDocs(page, server, "head/Removed");
  const block = removedBlock(page);
  await expect(
    block.getByRole("heading", {
      level: 2,
      name: "Removed in this change (1)",
    }),
  ).toHaveCount(1);
  await expect(removedButton(page)).toHaveAttribute("aria-expanded", "false");
  await expect(block.locator("li")).toBeHidden();
  await removedButton(page).click();
  await expect(removedButton(page)).toHaveAttribute("aria-expanded", "true");
  await expect(block.locator("li")).toHaveCount(1);
  await expect(block.locator("li")).toBeVisible();
  await expect(block.locator("li a")).toHaveText(["removedT", sr("removed")]);
  await expect(block.locator("li .sig")).toHaveText("removedT :: Char");
  await block.getByRole("link", { name: "removedT" }).click();
  await expect(page).toHaveURL(/\/docs\/base\/Removed#val%3AremovedT$/);
  await expect(decl(page, "removedT")).toBeFocused();
});

test("moves and renames", async ({ page, startServer, semanticProject }) => {
  const server = await start(startServer, semanticProject.root);
  await openDocs(page, server, "head/MoveFrom");
  const block = removedBlock(page);
  await removedButton(page).click();
  await expect(block.locator("a.decl-change")).toHaveText([
    sr("moved to MoveTo"),
    sr("moved to MoveTo"),
  ]);
  await openDocs(page, server, "head/MoveTo");
  await expect(badge(decl(page, "movedF"))).toHaveText(sr("moved"));
  await expect(badge(decl(page, "movedSig"))).toHaveText(
    sr("signature changed, moved"),
  );
  await expect(removedBlock(page)).toHaveCount(0);
  await openDocs(page, server, "head/Rename");
  await expect(badge(decl(page, "newName"))).toHaveText(sr("renamed"));
  await expect(badge(decl(page, "newBody"))).toHaveText(
    sr("body changed, renamed"),
  );
  // Renamed in place: not removed.
  await expect(removedBlock(page)).toHaveCount(0);
});

test("instance lists: count of changed ones; n opens and lands", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openDocs(page, server, "head/DerivAdd");
  const da = decl(page, "data DA");
  const list = da.locator(":scope > details.decl-instances");
  await expect(list.locator("summary")).toHaveText("Instances (2, 1 changed)");
  await main(page).locator("h1").focus();
  await expect(main(page).locator("h1")).toBeFocused();
  await page.keyboard.press("n");
  await expect(da).toBeFocused();
  await page.keyboard.press("n");
  await expect(list).toHaveAttribute("open", "");
  const eq = list.locator("section.decl[data-change]");
  await expect(eq).toBeFocused();
  await expect(badge(eq)).toHaveText(sr("added"));
  await page.keyboard.press("n");
  await expect(status(page)).toHaveText("No more changes.");
});

test("n / p: methods and classes, then no more", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openDocs(page, server, "head/Class");
  const method = (name: string) =>
    main(page)
      .locator("li.subdecl")
      .filter({
        has: page.locator(":scope > .subdecl-head .sig", {
          hasText: new RegExp(`^${name}`),
        }),
      });
  await expect(
    method("area").locator(":scope > .subdecl-head a.decl-change"),
  ).toHaveText(sr("signature changed"));
  await main(page).locator("h1").focus();
  await expect(main(page).locator("h1")).toBeFocused();
  await page.keyboard.press("n");
  await expect(method("area")).toBeFocused();
  await page.keyboard.press("n");
  await expect(method("perimeter")).toBeFocused();
  await page.keyboard.press("n");
  await expect(decl(page, "class Show a => Named")).toBeFocused();
  await page.keyboard.press("n");
  await expect(status(page)).toHaveText("No more changes.");
  await page.keyboard.press("p");
  await expect(method("perimeter")).toBeFocused();
});

test("4: the diff at the declaration's line", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openDocs(page, server, "head/Body");
  await decl(page, "bodyF").focus();
  await expect(decl(page, "bodyF")).toBeFocused();
  await page.keyboard.press("4");
  await expect(page).toHaveURL(/\/diff\/sem\/src\/Body\.hs#head-L3$/);
});

test("browse mode: no badges, n says nothing", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root, false);
  await openDocs(page, server, "tree/Sig");
  await main(page).locator("h1").focus();
  await page.keyboard.press("n");
  await expect(main(page).locator("a.decl-change")).toHaveCount(0);
  await expect(status(page)).toHaveText("");
});

test("no sideways scroll with badges, wide font", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  for (const [p, removed] of [
    ["head/MoveTo", false],
    ["head/MoveFrom", true],
  ] as const) {
    await openDocs(page, server, p);
    if (removed) await removedButton(page).click();
    await expect(main(page).locator("a.decl-change").first()).toBeVisible();
    await widen(page, "#main");
    for (const [w, h] of [
      [768, 900],
      [320, 640],
    ] as const) {
      await page.setViewportSize({ width: w, height: h });
      await noSideways(page);
    }
  }
});

for (const t of themes) {
  test(`axe, ${t.scheme} theme: badges and Removed`, async ({
    page,
    startServer,
    semanticProject,
  }) => {
    const server = await start(startServer, semanticProject.root);
    await page.emulateMedia({ colorScheme: t.scheme });
    await openDocs(page, server, "head/MoveFrom");
    await removedButton(page).click();
    await expect(removedBlock(page).locator("li")).toHaveCount(2);
    await expectNoAxeViolations(page, `docs, removed (${t.scheme})`);
    await openDocs(page, server, "head/DerivAdd");
    await expect(main(page).locator("a.decl-change").first()).toBeVisible();
    await main(page).locator("details.decl-instances > summary").click();
    await expectNoAxeViolations(page, `docs, badges (${t.scheme})`);
  });
}

test("a badge on a bundled instance opens its bundle on /changes (D-405)", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openDocs(page, server, "head/Bundle");
  const kept = decl(page, "data Kept");
  const list = kept.locator(":scope > details.decl-instances");
  await list.locator("summary").click();
  const eq = list.locator("section.decl[data-change]").filter({
    has: page.locator(".sig", { hasText: /Eq Kept/ }),
  });
  await expect(badge(eq)).toHaveText(sr("added"));
  await badge(eq).click();
  await expect(page).toHaveURL(/\/changes#Bundle@inst%3AEq%3AKept$/);
  const b = main(page).locator(
    'section.change-bundle[data-key="bundle:head Bundle added instance Kept"]',
  );
  await expect(b.locator(":scope > h4 > button")).toHaveAttribute(
    "aria-expanded",
    "true",
  );
  await expect(
    b.locator("section.change-entry").filter({
      has: page.locator(".change-title", { hasText: /^instance Eq Kept$/ }),
    }),
  ).toBeFocused();
});
