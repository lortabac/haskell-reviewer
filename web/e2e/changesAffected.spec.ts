// Affected (not modified) on the Changes view (D-393, D-394), on
// fixtures/repos/semantic.sh: its Callers module uses sigF, removedT,
// oldName, movedF and the method area. Closed at first, asked on
// open; the words, the heuristic label, the links, layout, axe.
import type { Locator, Page, Response } from "@playwright/test";
import { expectNoAxeViolations, noSideways, themes } from "./support/a11y";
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
const section = (page: Page): Locator =>
  main(page).locator("section.changes-affected");
// The button in its heading (D-408).
const toggle = (page: Page): Locator =>
  section(page).locator(":scope > h2 > button");
const users = (page: Page): Locator =>
  section(page).locator("li.affected-user");
const user = (page: Page, title: string): Locator =>
  users(page).filter({
    has: page.locator(".affected-title", {
      hasText: new RegExp(`^${title}$`),
    }),
  });

const isAffected = (url: string) => url.endsWith("/api/changes/affected");

// The page, its list drawn, Affected still closed.
async function openChanges(page: Page, server: Server): Promise<void> {
  await page.goto(server.base + "changes");
  await expect(
    main(page).locator("section.change-entry").first(),
  ).toBeVisible();
}

// Is it a complete answer of the route?
async function complete(r: Response): Promise<boolean> {
  if (!isAffected(r.url()) || r.status() !== 200) return false;
  const body = (await r.json()) as { partial?: boolean };
  return body.partial === false;
}

// Open Affected by its button, waiting for a complete answer (indexing
// may still finish late) and the list.
async function expand(page: Page): Promise<void> {
  const answer = page.waitForResponse(complete);
  await toggle(page).click();
  expect((await answer).status()).toBe(200);
  await expect(users(page)).toHaveCount(5);
}

test("closed at first, no request; open: the users and their words", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  const asked: string[] = [];
  page.on("request", (r) => {
    if (isAffected(r.url())) asked.push(r.url());
  });
  await openChanges(page, server);
  // Last on the page, after Other changes, and closed.
  await expect(main(page).locator(".changes > :last-child")).toHaveClass(
    /changes-affected/,
  );
  await expect(toggle(page)).toHaveAttribute("aria-expanded", "false");
  // The pill is in the heading's button (D-408).
  await expect(section(page).locator(":scope > h2")).toHaveText(
    "Affected (not modified) heuristic",
  );
  const pill = toggle(page).locator(".changes-heuristic");
  await expect(pill).toHaveText("heuristic");
  // The tip is on the button: hover and keyboard focus show it.
  await expect(toggle(page)).toHaveAttribute(
    "data-tip",
    "Found by name, without a build: may miss or add some users.",
  );
  await expect(toggle(page)).toHaveAccessibleDescription(
    "Found by name, without a build: may miss or add some users.",
  );
  expect(asked).toEqual([]);
  await expand(page);
  // Once complete, closing and opening asks nothing more.
  const n = asked.length;
  expect(n).toBeGreaterThan(0);
  await toggle(page).click();
  await expect(toggle(page)).toHaveAttribute("aria-expanded", "false");
  await toggle(page).click();
  await expect(toggle(page)).toHaveAttribute("aria-expanded", "true");
  await expect(users(page)).toHaveCount(5);
  expect(asked).toHaveLength(n);
  await expect(section(page).locator(".changes-affected-summary")).toHaveText(
    "5 declarations use a changed one.",
  );
  await expect(section(page).locator(".refs-partial")).toHaveCount(0);
  await expect(section(page).locator(".change-module h3")).toHaveText(
    "Callers sem/src/Callers.hs",
  );
  await expect(section(page).locator(".affected-uses")).toHaveText([
    "uses sigF (signature changed)",
    "uses removedT (removed)",
    "uses oldName (renamed to newName)",
    "uses movedF (moved to MoveTo)",
    "uses area (signature changed)",
  ]);
  await expect(
    section(page).locator(".affected-user .change-flag"),
  ).toHaveCount(0);
});

test("a use goes to its /changes entry; Source opens at the line", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  await expand(page);
  await user(page, "useRenamed")
    .getByRole("link", { name: "oldName (renamed to newName)" })
    .click();
  await expect(page).toHaveURL(/\/changes#Rename@val%3AnewName$/);
  // The entry is in a closed group: opened and focused.
  const entry = main(page).locator(
    'section.change-entry[data-ref="Rename"][data-id="val:newName"]',
  );
  await expect(entry).toBeFocused();
  // Its diff opens a moment later (D-404): wait, so the link below
  // doesn't move under the click.
  await expect(entry.locator(".decl-diff > *").first()).toBeVisible();
  // Source: head's file, at the first use.
  await user(page, "useSig")
    .getByRole("link", { name: "Source: useSig" })
    .click();
  await expect(page).toHaveURL(/\/src\/head\/sem\/src\/Callers\.hs#L10$/);
  await expect(
    page.locator('main .code-view .code-row[aria-rowindex="10"]'),
  ).toHaveClass(/code-line-target/);
  // Back: Affected open again, asked again.
  const answer = page.waitForResponse((r) => isAffected(r.url()));
  await page.goBack();
  await answer;
  await expect(toggle(page)).toHaveAttribute("aria-expanded", "true");
  await expect(users(page)).toHaveCount(5);
  // A base user: base's file.
  await user(page, "useRemoved")
    .getByRole("link", { name: "Source: useRemoved" })
    .click();
  await expect(page).toHaveURL(/\/src\/base\/sem\/src\/Callers\.hs#L13$/);
});

for (const [via, name] of [
  ["title", "useSig"],
  ["Source", "Source: useSig"],
] as const) {
  test(`Back from a user's ${via} link focuses that user (D-403)`, async ({
    page,
    startServer,
    semanticProject,
  }) => {
    const server = await start(startServer, semanticProject.root);
    await openChanges(page, server);
    // An entry had focus first: the user wins.
    await main(page).locator("section.change-entry").first().focus();
    await expand(page);
    const key = await user(page, "useSig").getAttribute("data-key");
    expect(key).not.toBeNull();
    await user(page, "useSig").getByRole("link", { name, exact: true }).click();
    await expect(page).not.toHaveURL(/\/changes$/);
    const answer = page.waitForResponse((r) => isAffected(r.url()));
    await page.goBack();
    await answer;
    await expect
      .poll(() =>
        page.evaluate(
          () => (document.activeElement as HTMLElement | null)?.dataset.key,
        ),
      )
      .toBe(key);
    await expect(user(page, "useSig")).toBeFocused();
    await expect(user(page, "useSig")).toBeInViewport();
  });
}

test("no sideways scroll: 1280, 768, 320, open, wide font", async ({
  page,
  startServer,
  semanticProject,
}) => {
  const server = await start(startServer, semanticProject.root);
  await openChanges(page, server);
  await widen(page, "#main");
  await expand(page);
  // The pointer off the button: its tip was placed for 1280 (ui/tips.ts
  // places a tip when it shows, not on resize).
  await main(page).locator("h1").hover();
  for (const [w, h] of [
    [1280, 900],
    [768, 900],
    [320, 640],
  ] as const) {
    await page.setViewportSize({ width: w, height: h });
    await noSideways(page);
  }
});

for (const t of themes) {
  test(`axe, ${t.scheme} theme: Affected open`, async ({
    page,
    startServer,
    semanticProject,
  }) => {
    const server = await start(startServer, semanticProject.root);
    await page.emulateMedia({ colorScheme: t.scheme });
    await openChanges(page, server);
    await expand(page);
    await expectNoAxeViolations(page, `changes, affected (${t.scheme})`);
  });
}
