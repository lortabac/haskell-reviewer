// The revisions in the header (a button and its popover) and the
// filtered note (D-335, D-363, SPEC §4.1, §5.7). sides.sh: two
// commits; edits.sh: one commit plus edits in the working tree,
// data.bin filtered (filter=lfs).
import { execFileSync } from "node:child_process";
import type { Page } from "@playwright/test";
import { expectNoAxeViolations, noSideways, themes } from "./support/a11y";
import { grantClipboard, nextWrite, stubWriteText } from "./support/copy";
import { expect, test } from "./support/fixtures";
import { makeSidesProject } from "./support/project";
import type { Server } from "./support/server";

function git(root: string, ...args: string[]): string {
  return execFileSync("git", ["-C", root, ...args], {
    encoding: "utf-8",
    env: { ...process.env, GIT_CONFIG_GLOBAL: "/dev/null" },
  }).trim();
}

async function start(
  startServer: (o: { root: string; diff?: string }) => Promise<Server>,
  root: string,
  diff: string,
): Promise<Server> {
  const server = await startServer({ root, diff });
  await server.waitForLog(/indexing: done/, 20_000);
  return server;
}

const button = (page: Page) =>
  page.locator(".frame-header").getByRole("button", { name: /^Revisions:/ });
const popover = (page: Page) =>
  page.locator(".frame-header").getByRole("group", { name: "Revisions" });
const lines = (page: Page) => popover(page).locator(".rev-line");

test.beforeEach(async ({ context, browserName }) => {
  await grantClipboard(context, browserName);
});

test("two dots: the spec; the popover has full hashes, copy gives one", async ({
  page,
  startServer,
  sidesProject,
}) => {
  const head = git(sidesProject.root, "rev-parse", "HEAD");
  const base = git(sidesProject.root, "rev-parse", "HEAD~1");
  await stubWriteText(page);
  const server = await start(startServer, sidesProject.root, "HEAD~1..HEAD");
  await page.goto(server.base + "docs/base/A");
  await expect(page.locator("main")).toContainText("One.");
  await expect(button(page)).toHaveAccessibleName("Revisions: HEAD~1..HEAD");
  await expect(button(page)).toHaveAttribute("aria-expanded", "false");
  await expect(popover(page)).toBeHidden();
  await button(page).click();
  await expect(button(page)).toHaveAttribute("aria-expanded", "true");
  await expect(lines(page)).toHaveText([
    "Diff HEAD~1..HEAD",
    `base: HEAD~1 ${base}`,
    `head: HEAD ${head}`,
  ]);
  // The page's side: base, current in the side group.
  await expect(
    page.locator('.frame-header .side-item[aria-current="page"]'),
  ).toHaveText("base");
  const copyHead = popover(page).getByRole("button", {
    name: "Copy head commit hash",
  });
  // Seen without hovering.
  await expect(copyHead).toHaveCSS("opacity", "1");
  expect(await nextWrite(page, () => copyHead.click())).toBe(head);
  await expect(page.locator(".keys-status")).toContainText("Copied");
  // Esc closes it, focus back on the button.
  await copyHead.focus();
  await page.keyboard.press("Escape");
  await expect(popover(page)).toBeHidden();
  await expect(button(page)).toBeFocused();
});

test("working tree: no head hash; the filtered note on its file only", async ({
  page,
  startServer,
  editsProject,
}) => {
  const server = await start(startServer, editsProject.root, "HEAD");
  await page.goto(server.base + "src/head/data.bin");
  await expect(page.locator("main .code-view")).toContainText("big data");
  await expect(button(page)).toHaveAccessibleName("Revisions: HEAD..worktree");
  await button(page).click();
  await expect(lines(page).nth(2)).toHaveText("head: working tree");
  // One copy button: base's.
  await expect(popover(page).getByRole("button")).toHaveCount(1);
  await page.keyboard.press("Escape");
  const note = page.locator("main .file-note");
  await expect(note).toHaveText(
    "Shown as on disk: a git filter applies; the stored content may differ.",
  );
  // Base is the commit: git's bytes, no note.
  await page.goto(server.base + "src/base/data.bin");
  await expect(page.locator("main .code-view")).toContainText("version");
  await expect(note).toHaveCount(0);
  // An edited file with no filter: no note.
  await page.goto(server.base + "src/head/src/A.hs");
  await expect(page.locator("main .code-view")).toContainText("a = 2");
  await expect(note).toHaveCount(0);
});

test("three dots, a long branch: cut on the button, whole in the popover, no sideways scroll at 320px", async ({
  page,
  startServer,
}) => {
  // Its own repo: the branch must not leak into the shared one.
  const repo = await makeSidesProject();
  try {
    await threeDots(page, startServer, repo.root);
  } finally {
    await repo.remove();
  }
});

async function threeDots(
  page: Page,
  startServer: (o: { root: string; diff?: string }) => Promise<Server>,
  root: string,
): Promise<void> {
  const long = "feature/a-very-long-branch-name-that-goes-on-and-on-and-on";
  git(root, "branch", long, "HEAD");
  const server = await start(startServer, root, `HEAD~1...${long}`);
  await page.setViewportSize({ width: 320, height: 640 });
  await page.goto(server.base + "src/head/src/A.hs");
  await expect(page.locator("main .code-view")).toContainText("a = c + 1");
  // Cut on the button, narrower than its text.
  const text = button(page).locator(".rev-text");
  await expect(text).toHaveText(`HEAD~1...${long}`);
  expect(await text.evaluate((e) => e.scrollWidth > e.clientWidth)).toBe(true);
  await expect(button(page)).toHaveAccessibleName(
    `Revisions: HEAD~1...${long}`,
  );
  await noSideways(page);
  // The popover: whole, inside the window.
  await button(page).click();
  await expect(lines(page).nth(1)).toContainText(
    `merge base of HEAD~1 and ${long}`,
  );
  await expect(lines(page).nth(2)).toContainText(long);
  const box = await popover(page).boundingBox();
  expect(box?.x ?? -1).toBeGreaterThanOrEqual(0);
  expect((box?.x ?? 0) + (box?.width ?? 0)).toBeLessThanOrEqual(320);
  await noSideways(page);
}

test("the header grows when it wraps and shrinks back; the sidebar follows", async ({
  page,
  startServer,
  sidesProject,
}) => {
  const server = await start(startServer, sidesProject.root, "HEAD~1..HEAD");
  await page.setViewportSize({ width: 1400, height: 800 });
  await page.goto(server.base + "docs/head/A");
  await expect(page.locator("main")).toContainText("Two.");
  const header = page.locator(".frame-header");
  const height = () =>
    header.evaluate((e) => Math.round(e.getBoundingClientRect().height));
  // The sidebar's max-height leaves room for the real header.
  const room = () =>
    page.evaluate(() => {
      const s = document.querySelector(".frame-sidebar-content");
      const h = document.querySelector(".frame-header");
      if (s === null || h === null) return Number.NaN;
      const max = Number.parseFloat(getComputedStyle(s).maxHeight);
      return Math.round(max + h.getBoundingClientRect().height);
    });
  const wide = await height();
  await expect.poll(room).toBe(800);
  await page.setViewportSize({ width: 400, height: 800 });
  await expect.poll(height).toBeGreaterThan(wide);
  await page.setViewportSize({ width: 1400, height: 800 });
  await expect.poll(height).toBe(wide);
  await expect.poll(room).toBe(800);
});

for (const t of themes) {
  test(`axe on a diff page, ${t.scheme} theme`, async ({
    page,
    startServer,
    editsProject,
  }) => {
    const server = await start(startServer, editsProject.root, "HEAD");
    await page.emulateMedia({ colorScheme: t.scheme });
    await page.goto(server.base + "src/head/data.bin");
    await expect(page.locator("main .file-note")).toBeVisible();
    await expect(button(page)).toBeVisible();
    await expectNoAxeViolations(page, `a diff page (${t.scheme})`);
    await button(page).click();
    await expect(popover(page)).toBeVisible();
    await expectNoAxeViolations(page, `revisions popover (${t.scheme})`);
  });
}
