// ] and [: changed files and modules (D-350). fixtures/repos/marks.sh
// with --diff HEAD~1..HEAD. Changed: ren/New.hs (from ren/Old.hs),
// src/Marks.hs, added.txt, eol.txt, removed.txt.
import type { Locator, Page } from "@playwright/test";
import { expectNoAxeViolations, themes } from "./support/a11y";
import { expect, sidebar, test } from "./support/fixtures";
import {
  dotsLong,
  makeDotsProject,
  makeStepsProject,
  type Project,
} from "./support/project";
import type { Server } from "./support/server";
import { settle } from "./support/settle";
import { noSideways } from "./support/a11y";
import { widen } from "./support/wideFont";

async function start(
  startServer: (o: { root: string; diff?: string }) => Promise<Server>,
  root: string,
): Promise<Server> {
  const server = await startServer({ root, diff: "HEAD~1..HEAD" });
  await server.waitForLog(/indexing: done/, 20_000);
  return server;
}

const status = (page: Page): Locator => page.locator(".keys-status");
const title = (page: Page): Locator => page.locator("main h1");

// Rendered, and api/diff-files is in: the sidebar has its ghost (the
// file only on the other side). Never press keys before.
async function ready(page: Page, h1: string): Promise<void> {
  await expect(title(page)).toHaveText(h1);
  await settle(page);
  await expect(sidebar(page).locator(".tree-ghost")).not.toHaveCount(0);
}

test("diff: every changed file in sidebar order, ws kept, no wrap", async ({
  page,
  startServer,
  marksProject,
}) => {
  const server = await start(startServer, marksProject.root);
  await page.goto(server.base + "diff/ren/New.hs?ws=ignore");
  await ready(page, "ren/New.hs");
  await page.keyboard.press("[");
  await expect(status(page)).toHaveText("No more changed files.");
  const order = ["src/Marks.hs", "added.txt", "eol.txt", "removed.txt"];
  for (const [i, path] of order.entries()) {
    await page.keyboard.press("]");
    await expect(page).toHaveURL(
      new RegExp(`/diff/${path.replaceAll(".", "\\.")}\\?ws=ignore$`),
    );
    await expect(title(page)).toHaveText(path);
    await expect(status(page)).toHaveText(
      `${path}, changed file ${i + 2} of 5.`,
    );
  }
  await page.keyboard.press("]");
  await expect(status(page)).toHaveText("No more changed files.");
  await expect(page).toHaveURL(/\/diff\/removed\.txt\?ws=ignore$/);
});

test("diff: Back comes to the cursor's line", async ({
  page,
  startServer,
  marksProject,
}) => {
  const server = await start(startServer, marksProject.root);
  await page.goto(server.base + "diff/src/Marks.hs#head-L9");
  await expect(page.locator("main .code-line-target").first()).toBeVisible();
  await ready(page, "src/Marks.hs");
  await page.keyboard.press("]");
  await expect(page).toHaveURL(/\/diff\/added\.txt$/);
  await page.goBack();
  await expect(page).toHaveURL(/\/diff\/src\/Marks\.hs#head-L9$/);
});

test("the Next file button: the next page's button gets focus", async ({
  page,
  startServer,
  marksProject,
}) => {
  const server = await start(startServer, marksProject.root);
  await page.goto(server.base + "diff/ren/New.hs");
  await ready(page, "ren/New.hs");
  const next = page.getByRole("button", { name: "Next file", exact: true });
  await next.focus();
  await page.keyboard.press("Enter");
  await expect(page).toHaveURL(/\/diff\/src\/Marks\.hs$/);
  await expect(status(page)).toHaveText("src/Marks.hs, changed file 2 of 5.");
  await expect(next).toBeFocused();
  await page.keyboard.press("Enter");
  await expect(page).toHaveURL(/\/diff\/added\.txt$/);
});

test("source: this side's files only, top of the file; Back", async ({
  page,
  startServer,
  marksProject,
}) => {
  const server = await start(startServer, marksProject.root);
  // Head: removed.txt is base's, so eol.txt is the last.
  await page.goto(server.base + "src/head/eol.txt");
  await ready(page, "eol.txt");
  await page.keyboard.press("]");
  await expect(status(page)).toHaveText("No more changed files.");
  await page.keyboard.press("[");
  await expect(page).toHaveURL(/\/src\/head\/added\.txt$/);
  await expect(status(page)).toHaveText("added.txt, changed file 3 of 4.");
  // Base: its own paths (the rename's old one), removed.txt last.
  await page.goto(server.base + "src/base/src/Marks.hs#L8");
  await ready(page, "src/Marks.hs");
  const cell = page.locator('main .code-row[data-line="8"] .code-cell');
  await cell.click();
  await page.keyboard.press("[");
  await expect(page).toHaveURL(/\/src\/base\/ren\/Old\.hs$/);
  await page.goBack();
  await expect(page).toHaveURL(/\/src\/base\/src\/Marks\.hs#L8$/);
  await expect(
    page.locator('main .code-row[data-line="8"]').locator(":focus"),
  ).toHaveCount(1);
  await page.keyboard.press("]");
  await expect(page).toHaveURL(/\/src\/base\/eol\.txt$/);
  await page.keyboard.press("]");
  await expect(page).toHaveURL(/\/src\/base\/removed\.txt$/);
});

test("docs: the changed modules, no wrap", async ({
  page,
  startServer,
  marksProject,
}) => {
  const server = await start(startServer, marksProject.root);
  await page.goto(server.base + "docs/head/Marks");
  await ready(page, "Marks");
  await page.keyboard.press("]");
  await expect(status(page)).toHaveText("No more changed modules.");
  await page.keyboard.press("[");
  await expect(page).toHaveURL(/\/docs\/head\/New$/);
  await expect(status(page)).toHaveText(/, changed module 1 of 2\.$/);
  await page.keyboard.press("[");
  await expect(status(page)).toHaveText("No more changed modules.");
  await page.keyboard.press("]");
  await expect(page).toHaveURL(/\/docs\/head\/Marks$/);
  await expect(status(page)).toHaveText("Marks, changed module 2 of 2.");
});

// D-416: the module tree's order, top down: a module, then the ones
// under it; Top.Core' after them (code point order would put it
// before Top.Core.Lex).
test("docs: dotted names go the way the tree reads", async ({
  page,
  startServer,
}) => {
  const dots = await makeDotsProject();
  try {
    const server = await start(startServer, dots.root);
    await page.goto(server.base + "docs/head/Top.Core");
    await ready(page, "Top.Core");
    for (const [i, name] of ["Top.Core.Lex", dotsLong, "Top.Core'"].entries()) {
      await page.keyboard.press("]");
      await expect(title(page)).toHaveText(name);
      await expect(status(page)).toHaveText(
        `${name}, changed module ${i + 2} of 4.`,
      );
    }
    await page.keyboard.press("]");
    await expect(status(page)).toHaveText("No more changed modules.");
  } finally {
    await dots.remove();
  }
});

test("Home: says where it works", async ({
  page,
  startServer,
  marksProject,
}) => {
  const server = await start(startServer, marksProject.root);
  await page.goto(server.base);
  await settle(page);
  await page.keyboard.press("]");
  await expect(status(page)).toHaveText(
    "Changed files: from the diff, source or docs view.",
  );
});

// The buttons by the heading on every docs, source and diff page
// (D-367): makeStepsProject.
test.describe("by the heading", () => {
  let steps: Project;
  test.beforeAll(async () => {
    steps = await makeStepsProject();
  });
  test.afterAll(async () => {
    await steps.remove();
  });

  const box = (page: Page) => page.locator("main .file-steps");
  // Rendered, and api/diff-files is in (the sidebar marks the changed
  // files). No removed file here, so no ghost to wait for.
  async function ready(page: Page, h1: string): Promise<void> {
    await expect(title(page)).toHaveText(h1);
    await settle(page);
    await expect(sidebar(page).locator(".tree-marker")).not.toHaveCount(0);
  }
  const next = (page: Page) =>
    page.getByRole("button", { name: "Next file", exact: true });
  const prev = (page: Page) =>
    page.getByRole("button", { name: "Previous file", exact: true });
  // Before the h1 in the DOM, and beside it on screen.
  async function byHeading(page: Page): Promise<void> {
    await expect(box(page)).toBeVisible();
    expect(
      await box(page).evaluate((b) => {
        const h = document.querySelector("main h1");
        return (
          h !== null &&
          (b.compareDocumentPosition(h) & Node.DOCUMENT_POSITION_FOLLOWING) !==
            0
        );
      }),
    ).toBe(true);
    const b = (await next(page).boundingBox())!;
    const h = (await title(page).boundingBox())!;
    expect(b.y).toBeLessThan(h.y + h.height);
    expect(b.y + b.height).toBeGreaterThan(h.y);
  }

  test("on every docs, source and diff page; not elsewhere", async ({
    page,
    startServer,
  }) => {
    const server = await start(startServer, steps.root);
    const pages: [string, string][] = [
      ["docs/head/A", "A"],
      ["docs/base/B", "B"],
      // Text only: a syntax error (checked below).
      ["docs/head/C", "C"],
      ["src/head/big.txt", "big.txt"],
      ["src/head/A.hs", "A.hs"],
      ["src/head/data.bin", "data.bin"],
      ["src/head/empty.txt", "empty.txt"],
      ["src/head/link", "link"],
      ["diff/A.hs", "A.hs"],
      ["diff/data.bin", "data.bin"],
      ["diff/big.txt", "big.txt"],
      ["diff/empty.txt", "empty.txt"],
      ["diff/link", "link"],
    ];
    for (const [url, h1] of pages) {
      await page.goto(server.base + url);
      await expect(title(page)).toHaveText(h1);
      await byHeading(page);
      await expect(next(page)).toHaveAttribute("data-tip", "Key: ]");
      await expect(prev(page)).toHaveAttribute("aria-keyshortcuts", "[");
      // Not in a toolbar any more.
      await expect(page.locator("main .code-toolbar .file-steps")).toHaveCount(
        0,
      );
    }
    // The kinds above, by their text.
    await page.goto(server.base + "docs/head/C");
    await expect(page.locator("main .docs-banner")).toBeVisible();
    await byHeading(page);
    await page.goto(server.base + "src/head/big.txt");
    await expect(page.locator("main")).toContainText("too large to show");
    await byHeading(page);
    for (const url of [
      "",
      "md/head/README.md",
      "refs/head/A?decl=val%3Aa",
      "search/head?q=module",
    ]) {
      await page.goto(server.base + url);
      await expect(title(page)).toBeVisible();
      await settle(page);
      await expect(box(page)).toHaveCount(0);
    }
  });

  // D-350's refocus, on pages that had no buttons before T22b. Each
  // step waits for its page and focus.
  test("a press lands focus on the next page's button", async ({
    page,
    startServer,
  }) => {
    const server = await start(startServer, steps.root);
    await page.goto(server.base + "diff/A.hs");
    await ready(page, "A.hs");
    await next(page).focus();
    await expect(next(page)).toBeFocused();
    for (const path of [
      "B.hs",
      "C.hs",
      "big.txt",
      "data.bin",
      "empty.txt",
      "link",
    ]) {
      await page.keyboard.press("Enter");
      await expect(page).toHaveURL(
        new RegExp(`/diff/${path.replaceAll(".", "\\.")}$`),
      );
      await expect(title(page)).toHaveText(path);
      await expect(next(page)).toBeFocused();
    }
    // Source, from a binary page to an empty one.
    await page.goto(server.base + "src/head/data.bin");
    await ready(page, "data.bin");
    await next(page).focus();
    await expect(next(page)).toBeFocused();
    await page.keyboard.press("Enter");
    await expect(page).toHaveURL(/\/src\/head\/empty\.txt$/);
    await expect(next(page)).toBeFocused();
    // Docs.
    await page.goto(server.base + "docs/head/A");
    await ready(page, "A");
    await next(page).focus();
    await expect(next(page)).toBeFocused();
    await page.keyboard.press("Enter");
    await expect(page).toHaveURL(/\/docs\/head\/B$/);
    await expect(title(page)).toHaveText("B");
    await expect(next(page)).toBeFocused();
  });

  test("axe: the buttons by the heading, both themes", async ({
    page,
    startServer,
  }) => {
    const server = await start(startServer, steps.root);
    for (const url of ["docs/head/A", "diff/data.bin"]) {
      await page.goto(server.base + url);
      await byHeading(page);
      await settle(page);
      for (const t of themes) {
        await page.emulateMedia({ colorScheme: t.scheme });
        await expectNoAxeViolations(page, `${url} (${t.scheme})`);
      }
    }
  });
});

// One order (D-422): Home's list, then ] (or the Next file button) from
// its first link visits every file, in Home's order.
for (const how of ["key", "button"] as const) {
  test(`Home's first link, then ${how} to the end: Home's order`, async ({
    page,
    startServer,
    marksProject,
  }) => {
    const server = await start(startServer, marksProject.root);
    await page.goto(server.base);
    const links = page.locator("main .home-files li a");
    await expect(links).toHaveCount(5);
    const listed = await links.allTextContents();
    expect(listed).toEqual([
      "ren/New.hs",
      "src/Marks.hs",
      "added.txt",
      "eol.txt",
      "removed.txt",
    ]);
    await links.first().click();
    const seen: string[] = [];
    for (const [i, path] of listed.entries()) {
      await ready(page, path);
      seen.push((await title(page).textContent()) ?? "");
      await expect(page.locator(".file-steps-place")).toHaveText(
        `Changed file ${i + 1} of 5`,
      );
      if (i === listed.length - 1) break;
      if (how === "key") await page.keyboard.press("]");
      else await page.getByRole("button", { name: "Next file" }).click();
      await expect(title(page)).toHaveText(listed[i + 1] ?? "");
    }
    expect(seen).toEqual(listed);
    if (how === "key") await page.keyboard.press("]");
    else await page.getByRole("button", { name: "Next file" }).click();
    await expect(status(page)).toHaveText("No more changed files.");
    await expect(title(page)).toHaveText("removed.txt");
  });
}

test("the place: left of Previous file, nothing off the list; hidden at 320px", async ({
  page,
  startServer,
  marksProject,
}) => {
  const server = await start(startServer, marksProject.root);
  await page.goto(server.base + "diff/src/Marks.hs");
  await ready(page, "src/Marks.hs");
  const place = page.locator(".file-steps-place");
  await expect(place).toHaveText("Changed file 2 of 5");
  const prev = page.getByRole("button", { name: "Previous file" });
  const [p, b] = [await place.boundingBox(), await prev.boundingBox()];
  expect(p!.x + p!.width).toBeLessThanOrEqual(b!.x);
  // The buttons stay where they are on the next page.
  const before = await prev.boundingBox();
  await page.keyboard.press("]");
  await expect(title(page)).toHaveText("added.txt");
  await expect(place).toHaveText("Changed file 3 of 5");
  const after = await prev.boundingBox();
  expect(Math.abs(after!.x - before!.x)).toBeLessThanOrEqual(1);
  // A path that is not changed: no place.
  await page.goto(server.base + "src/head/same.txt");
  await ready(page, "same.txt");
  await settle(page);
  await expect(place).toHaveCount(0);
  // Narrow, with CI's wider font: no sideways scroll; the place is
  // hidden (the h1 needs the room), the status line still says it.
  await page.goto(server.base + "diff/src/Marks.hs");
  await ready(page, "src/Marks.hs");
  await widen(page, "#main");
  await page.setViewportSize({ width: 320, height: 800 });
  await noSideways(page);
  await expect(place).toBeHidden();
  await page.getByRole("button", { name: "Next file" }).click();
  await expect(status(page)).toHaveText("added.txt, changed file 3 of 5.");
  // Wide again: shown.
  await page.setViewportSize({ width: 800, height: 800 });
  await expect(place).toBeVisible();
});
