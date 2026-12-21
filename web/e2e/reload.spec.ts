// Reload in the browser (D-354, SPEC §5.2): the button and r, the place
// kept, gone declarations and modules, a second tab, --diff REV, and no
// button for a commit range. One temp project per test: they edit it.
import { readFile, rm, writeFile } from "node:fs/promises";
import { join } from "node:path";
import type { Locator, Page } from "@playwright/test";
import { expectNoAxeViolations, themes } from "./support/a11y";
import { expect, showFiles, sidebar, test } from "./support/fixtures";
import {
  commitAll,
  makeReloadProject,
  type Project,
  reloadRHs,
} from "./support/project";
import { settle } from "./support/settle";

let project: Project;
test.beforeEach(async () => {
  project = await makeReloadProject();
});
test.afterEach(async () => {
  await project.remove();
});

const button = (page: Page): Locator =>
  page.getByRole("button", { name: /^Reload/ });
const status = (page: Page): Locator => page.locator(".keys-status");
// Three new lines, put in above.
const three = "-- one\n-- two\n-- three\n";
const decl = (page: Page, name: string): Locator =>
  page
    .locator("main section.decl")
    .filter({
      has: page.locator(":scope > .decl-head .sig", {
        hasText: new RegExp(`^${name}\\b`),
      }),
    })
    .first();

async function openDocs(page: Page, base: string, ref: string) {
  await page.goto(base + "docs/tree/" + ref);
  await expect(page.locator("main section.decl").first()).toBeVisible();
}

// Wait for the reload, then for the new indexing to be done.
async function reloaded(page: Page): Promise<void> {
  await expect(status(page)).toHaveText("Files reloaded.");
  await settle(page);
}

test("browse: Reload keeps the declaration, with the new text", async ({
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root });
  await openDocs(page, server.base, "R");
  await decl(page, "target").focus();
  await writeFile(
    join(project.root, "R.hs"),
    reloadRHs({ above: three, doc: "New target doc." }),
  );
  await button(page).click();
  await reloaded(page);
  await expect(page).toHaveURL(/\/docs\/tree\/R#val%3Atarget$/);
  await expect(decl(page, "target")).toContainText("New target doc.");
  await expect(decl(page, "target")).toBeInViewport();
  // Focus was on the button: it stays there.
  await expect(button(page)).toBeFocused();
  expect(server.count(/reload: generation 2/)).toBe(1);
});

test("r: focus in main goes to the same declaration", async ({
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root });
  await openDocs(page, server.base, "R");
  await decl(page, "target").focus();
  await writeFile(join(project.root, "R.hs"), reloadRHs({ above: "-- one\n" }));
  await page.keyboard.press("r");
  await reloaded(page);
  await expect(decl(page, "target")).toBeFocused();
  await expect(page).toHaveURL(/#val%3Atarget$/);
});

test("a removed declaration: the same module, with a notice", async ({
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root });
  await openDocs(page, server.base, "R");
  await decl(page, "removed").focus();
  await writeFile(join(project.root, "R.hs"), reloadRHs({ removed: false }));
  await page.keyboard.press("r");
  await reloaded(page);
  await expect(page).toHaveURL(/\/docs\/tree\/R#val%3Aremoved$/);
  await expect(page.locator("main .decl-missing")).toContainText(
    "No declaration val:removed in this module, in this snapshot.",
  );
  await expect(decl(page, "removed")).toHaveCount(0);
});

test("a removed module: Home, with a notice", async ({
  page,
  startServer,
  guard,
}) => {
  // The new page asks for the module: 404.
  guard.allow(/\/api\/module\/tree\/Other/);
  const server = await startServer({ root: project.root });
  await openDocs(page, server.base, "Other");
  await rm(join(project.root, "Other.hs"));
  await button(page).click();
  // No "Files reloaded." here: the move to Home clears the status.
  await expect(page).toHaveURL(new RegExp(`/${server.token}/?$`));
  await expect(page.locator("main .reload-gone")).toHaveText(
    "Other is not in the files any more.",
  );
  await settle(page);
  await expect(sidebar(page).getByRole("link", { name: /^Other/ })).toHaveCount(
    0,
  );
});

test("shortcuts off: r does nothing, the button still works", async ({
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root });
  let posts = 0;
  page.on("request", (r) => {
    if (r.method() === "POST" && r.url().endsWith("/api/reload")) posts++;
  });
  await openDocs(page, server.base, "R");
  // Off in the ? overlay (D-371), from the ⋯ menu.
  await page.getByRole("button", { name: "Settings" }).click();
  await page.getByRole("menuitem", { name: "Keyboard shortcuts" }).click();
  const dialog = page.getByRole("dialog");
  const box = dialog.getByRole("checkbox", { name: "Single-key shortcuts" });
  await expect(box).toBeFocused();
  const saved = page.waitForResponse(
    (r) => r.url().endsWith("/api/prefs") && r.request().method() === "POST",
  );
  await box.click();
  await saved;
  await page.keyboard.press("Escape");
  await expect(dialog).toBeHidden();
  await expect(button(page)).not.toHaveAttribute("data-tip");
  await expect(button(page)).toHaveText("Reload");
  await page.locator("main h1").focus();
  await page.keyboard.press("r");
  await expect(status(page)).toHaveText("");
  await button(page).click();
  await reloaded(page);
  expect(posts).toBe(1);
});

test("a second tab gets the reload too", async ({
  context,
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root });
  await openDocs(page, server.base, "R");
  const other = await context.newPage();
  await openDocs(other, server.base, "R");
  await writeFile(
    join(project.root, "R.hs"),
    reloadRHs({ doc: "Second tab." }),
  );
  await button(page).click();
  // Both before the 5 s clear of the status line.
  await Promise.all([
    expect(status(page)).toHaveText("Files reloaded."),
    expect(status(other)).toHaveText("Files reloaded."),
  ]);
  await expect(decl(other, "target")).toContainText("Second tab.");
  await settle(page);
  await settle(other);
  await other.close();
});

test("Back after a reload focuses the declaration again (D-339)", async ({
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root });
  await openDocs(page, server.base, "R");
  // Focus on the button: this landing doesn't take focus.
  await button(page).click();
  await reloaded(page);
  await expect(button(page)).toBeFocused();
  const target = decl(page, "target");
  await target.focus();
  await target.locator("a.decl-goto").first().click();
  await expect(page).toHaveURL(/\/src\/tree\/R\.hs/);
  await page.goBack();
  await expect(page).toHaveURL(/\/docs\/tree\/R#val%3Atarget$/);
  await expect(decl(page, "target")).toBeFocused();
});

test("a new file shows in Files after Reload", async ({
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root });
  await openDocs(page, server.base, "R");
  await showFiles(page);
  const notes = sidebar(page).getByRole("link", { name: /^notes\.txt/ });
  await expect(
    sidebar(page).getByRole("link", { name: /^R\.hs/ }),
  ).toBeVisible();
  await expect(notes).toHaveCount(0);
  await writeFile(join(project.root, "notes.txt"), "new\n");
  await button(page).click();
  await reloaded(page);
  await expect(notes).toBeVisible();
});

test("a failed listing at start, fixed, then Reload", async ({
  page,
  startServer,
  guard,
}) => {
  // The answers while the listing is broken.
  guard.allow(/status of 500/);
  guard.allow(/HTTP 500|500 \(Internal Server Error\)/);
  const index = join(project.root, ".git", "index");
  const good = await readFile(index);
  await writeFile(index, "garbage");
  const server = await startServer({ root: project.root });
  await server.waitForLog(/cannot list files/, 10_000);
  await page.goto(server.base);
  await expect(sidebar(page)).toContainText("Couldn't");
  await writeFile(index, good);
  await button(page).click();
  await reloaded(page);
  await expect(
    sidebar(page).getByRole("button", { name: /^Implicit package/ }),
  ).toBeVisible();
});

test("--diff HEAD: Reload shows a new edit as changed", async ({
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root, diff: "HEAD" });
  await page.goto(server.base);
  await expect(button(page)).toBeVisible();
  await expect(page.locator("main")).toContainText(
    "No files changed under ROOT.",
  );
  await showFiles(page);
  const r = sidebar(page).getByRole("link", { name: /^R\.hs/ });
  await expect(r).toHaveAccessibleName("R.hs");
  await writeFile(join(project.root, "R.hs"), reloadRHs({ doc: "Edited." }));
  await button(page).click();
  await reloaded(page);
  await expect(r).toHaveAccessibleName(/^R\.hs modified/);
  await expect(page.locator("main")).not.toContainText(
    "No files changed under ROOT.",
  );
});

test("a commit range: no Reload button", async ({ page, startServer }) => {
  const server = await startServer({
    root: project.root,
    diff: "HEAD~1..HEAD",
  });
  await page.goto(server.base);
  await expect(page.locator("main h1")).toHaveText("Home");
  await settle(page);
  await expect(page.locator(".reload-button")).toHaveCount(0);
  await page.locator("main h1").focus();
  await page.keyboard.press("r");
  await expect(status(page)).toHaveText(
    "Reload isn't available in this session.",
  );
});

for (const t of themes) {
  test(`axe: a page with the Reload button, ${t.scheme} theme`, async ({
    page,
    startServer,
  }) => {
    const server = await startServer({ root: project.root });
    await page.emulateMedia({ colorScheme: t.scheme });
    await openDocs(page, server.base, "R");
    await expect(button(page)).toBeVisible();
    await expectNoAxeViolations(page, `docs page, ${t.scheme}`);
    await button(page).click();
    await reloaded(page);
    await expectNoAxeViolations(page, `after a reload, ${t.scheme}`);
  });
}

// R with uses of first, for refs and text search.
const withUses =
  "module R where\n\n-- | First.\nfirst :: Int\nfirst = 1\n\n" +
  "-- | T.\ntarget :: Int\ntarget = first + 2\n\nmore :: Int\nmore = first\n";

test("refs: Reload from the button keeps focus there, not on the followed row", async ({
  page,
  startServer,
}) => {
  await writeFile(join(project.root, "R.hs"), withUses);
  const server = await startServer({ root: project.root });
  await page.goto(server.base + "refs/tree/R?decl=val%3Afirst");
  const rows = page.locator("main [data-ref-key]");
  await expect(rows.first()).toBeVisible();
  await settle(page);
  await rows.first().click();
  await expect(page).toHaveURL(/\/src\/tree\/R\.hs/);
  await page.goBack();
  await expect(rows.first()).toBeFocused();
  await button(page).click();
  await reloaded(page);
  await expect(button(page)).toBeFocused();
});

test("text search: Reload from the button keeps focus there", async ({
  page,
  startServer,
}) => {
  await writeFile(join(project.root, "R.hs"), withUses);
  const server = await startServer({ root: project.root });
  await page.goto(server.base + "search/tree?q=first");
  await expect(page.locator("main [data-hit-key]").first()).toBeVisible();
  await settle(page);
  await button(page).click();
  await reloaded(page);
  await expect(button(page)).toBeFocused();
});

test("another tab's reload leaves focus in the header search box", async ({
  context,
  page,
  startServer,
}) => {
  await writeFile(join(project.root, "R.hs"), withUses);
  const server = await startServer({ root: project.root });
  await page.goto(server.base + "search/tree?q=first");
  await expect(page.locator("main [data-hit-key]").first()).toBeVisible();
  await settle(page);
  const box = page.locator(".search-box-header input");
  await box.focus();
  const other = await context.newPage();
  await openDocs(other, server.base, "R");
  await button(other).click();
  await reloaded(page);
  await expect(box).toBeFocused();
  await settle(other);
  await other.close();
});

test("the gone notice is for that landing only", async ({
  page,
  startServer,
  guard,
}) => {
  guard.allow(/\/api\/module\/tree\/Other/);
  const server = await startServer({ root: project.root });
  await openDocs(page, server.base, "Other");
  await rm(join(project.root, "Other.hs"));
  await button(page).click();
  await expect(page.locator("main .reload-gone")).toHaveText(
    "Other is not in the files any more.",
  );
  await settle(page);
  await writeFile(
    join(project.root, "Other.hs"),
    "module Other where\n\nx :: Int\nx = 1\n",
  );
  await button(page).click();
  await reloaded(page);
  await expect(page.locator("main .reload-gone")).toHaveCount(0);
  // Nor after a page load of that entry.
  await page.reload();
  await expect(page.locator("main h1")).toHaveText("Home");
  await expect(page.locator("main .reload-gone")).toHaveCount(0);
});

// The same code line (D-356).
const cursorRow = (page: Page): Locator =>
  page.locator('main .code-row:has([tabindex="0"])');
async function openSource(page: Page, base: string, hash: string) {
  await page.goto(base + "src/tree/R.hs" + hash);
  // The outline: the place is kept by declaration.
  await expect(
    page.locator("main .outline-button:not([aria-disabled])"),
  ).toBeVisible();
}

test("source: lines put in above, Reload: the same code line", async ({
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root });
  await openSource(page, server.base, "#L9");
  await expect(cursorRow(page)).toHaveAttribute("data-line", "9");
  await expect(cursorRow(page)).toContainText("target = 2");
  await writeFile(join(project.root, "R.hs"), reloadRHs({ above: three }));
  await button(page).click();
  await reloaded(page);
  await expect(page).toHaveURL(/\/src\/tree\/R\.hs#L12$/);
  await expect(cursorRow(page)).toHaveAttribute("data-line", "12");
  await expect(cursorRow(page)).toContainText("target = 2");
});

test("source: a marked range is kept", async ({ page, startServer }) => {
  const server = await startServer({ root: project.root });
  await openSource(page, server.base, "#L8-L9");
  await writeFile(join(project.root, "R.hs"), reloadRHs({ above: three }));
  await button(page).click();
  await reloaded(page);
  await expect(page).toHaveURL(/#L11-L12$/);
  await expect(cursorRow(page)).toContainText("target :: Int");
});

test("source: the declaration gone, the line kept in the file", async ({
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root });
  await openSource(page, server.base, "#L13");
  await expect(cursorRow(page)).toContainText("removed = 3");
  await writeFile(join(project.root, "R.hs"), reloadRHs({ removed: false }));
  await button(page).click();
  await reloaded(page);
  // Clamped to the last line (9).
  await expect(page).toHaveURL(/\/src\/tree\/R\.hs#L9$/);
  await expect(cursorRow(page)).toHaveAttribute("data-line", "9");
  await expect(cursorRow(page)).toContainText("target = 2");
});

test("source: no hash, Reload: still none", async ({ page, startServer }) => {
  const server = await startServer({ root: project.root });
  await openSource(page, server.base, "");
  await writeFile(join(project.root, "R.hs"), reloadRHs({ above: three }));
  await button(page).click();
  await reloaded(page);
  await expect(page).toHaveURL(/\/src\/tree\/R\.hs$/);
});

const diffRow = (page: Page): Locator =>
  page.locator('main [role="row"]:has([tabindex="0"])');

test("--diff HEAD: a head line below new lines keeps its code", async ({
  page,
  startServer,
}) => {
  await writeFile(join(project.root, "R.hs"), reloadRHs({ doc: "Edited." }));
  const server = await startServer({ root: project.root, diff: "HEAD" });
  await page.goto(server.base + "diff/R.hs#head-L9");
  await expect(diffRow(page)).toContainText("target = 2");
  await writeFile(
    join(project.root, "R.hs"),
    reloadRHs({ above: three, doc: "Edited." }),
  );
  await button(page).click();
  await reloaded(page);
  await expect(page).toHaveURL(/\/diff\/R\.hs#head-L12$/);
  await expect(diffRow(page)).toContainText("target = 2");
});

test("--diff HEAD: a base line stays", async ({ page, startServer }) => {
  await writeFile(join(project.root, "R.hs"), reloadRHs({ doc: "Edited." }));
  const server = await startServer({ root: project.root, diff: "HEAD" });
  // Base line 7: the old doc, a removed row.
  await page.goto(server.base + "diff/R.hs#base-L7");
  await expect(diffRow(page)).toContainText("Target doc.");
  await writeFile(
    join(project.root, "R.hs"),
    reloadRHs({ above: three + three, doc: "Edited." }),
  );
  await button(page).click();
  await reloaded(page);
  await expect(page).toHaveURL(/\/diff\/R\.hs#base-L7$/);
  await expect(diffRow(page)).toContainText("Target doc.");
});

// N3 (D-370): unified shows head on an equal row, but the hash's base
// side is kept.
test("--diff HEAD: a base hash on an equal row stays base", async ({
  page,
  startServer,
}) => {
  await writeFile(join(project.root, "R.hs"), reloadRHs({ doc: "Edited." }));
  const server = await startServer({ root: project.root, diff: "HEAD" });
  await page.goto(server.base + "diff/R.hs#base-L9");
  await expect(diffRow(page)).toContainText("target = 2");
  await writeFile(
    join(project.root, "R.hs"),
    reloadRHs({ above: three, doc: "Edited." }),
  );
  await button(page).click();
  await reloaded(page);
  await expect(page).toHaveURL(/\/diff\/R\.hs#base-L9$/);
  await expect(diffRow(page)).toContainText("target = 2");
});

// N3 review S2 (D-370): an untouched page that starts with a hidden gap
// keeps it closed.
test("--diff HEAD: no hash, a gap first, Reload: the gap stays closed", async ({
  page,
  startServer,
}) => {
  const long = (edit: string) =>
    "module G where\n\n" +
    Array.from(
      { length: 200 },
      (_, i) => `g${i} = ${i}${i === 150 ? edit : ""}\n`,
    ).join("");
  await writeFile(join(project.root, "G.hs"), long(""));
  commitAll(project.root, "gap");
  await writeFile(join(project.root, "G.hs"), long(" + 1"));
  const server = await startServer({ root: project.root, diff: "HEAD" });
  await page.goto(server.base + "diff/G.hs");
  const grid = page.getByRole("grid", { name: /^Diff of / });
  const first = grid.locator(".code-row").first();
  await expect(first.locator(".diff-gap-text")).toHaveCount(1);
  const count = await grid.getAttribute("aria-rowcount");
  await writeFile(join(project.root, "G.hs"), long(" + 2"));
  await button(page).click();
  await reloaded(page);
  await expect(page).toHaveURL(/\/diff\/G\.hs$/);
  await expect(
    grid.locator(".code-row").first().locator(".diff-gap-text"),
  ).toHaveCount(1);
  await expect(grid).toHaveAttribute("aria-rowcount", count ?? "");
  // No origin in history (review r2 S1): F5, and Back to this entry,
  // give a fresh page, the gap still closed.
  const fresh = async () => {
    await expect(
      grid.locator(".code-row").first().locator(".diff-gap-text"),
    ).toHaveCount(1);
    await expect(grid).toHaveAttribute("aria-rowcount", count ?? "");
    await expect(grid.locator(":focus")).toHaveCount(0);
  };
  await page.reload();
  await expect(grid.locator(".code-row").first()).toBeVisible();
  await settle(page);
  await fresh();
  await page.goto(server.base + "diff/R.hs");
  await expect(page.locator("main h1")).toHaveText("R.hs");
  await page.goBack();
  await expect(page).toHaveURL(/\/diff\/G\.hs$/);
  await expect(grid.locator(".code-row").first()).toBeVisible();
  await settle(page);
  await fresh();
});

// N3 review r2 S2 (D-370): the reload adds a change inside a gap that is
// on screen, above the cursor. The kept top row would push the cursor
// out of the box: it goes to the middle instead (counted in display
// lines, a gap is one).
test("--diff HEAD: no hash, a new change in a gap above the cursor: the cursor stays in view", async ({
  page,
  startServer,
}) => {
  await page.setViewportSize({ width: 1280, height: 640 });
  const src = (edits: number[]) =>
    "module G where\n\n" +
    Array.from(
      { length: 200 },
      (_, i) => `g${i} = ${i}${edits.includes(i) ? " + 1" : ""}\n`,
    ).join("");
  await writeFile(join(project.root, "G.hs"), src([]));
  commitAll(project.root, "base");
  await writeFile(join(project.root, "G.hs"), src([10, 60, 110, 160]));
  const server = await startServer({ root: project.root, diff: "HEAD" });
  await page.goto(server.base + "diff/G.hs");
  const grid = page.getByRole("grid", { name: /^Diff of / });
  await expect(grid.locator(".code-row").first()).toBeVisible();
  await settle(page);
  // The cursor on the last line fully in the box.
  const box = page.locator("main .code-view");
  const last = await box.evaluate((b) => {
    const r = b.getBoundingClientRect();
    const rows = [...b.querySelectorAll<HTMLElement>(".code-row")];
    let k = -1;
    rows.forEach((row, i) => {
      const x = row.getBoundingClientRect();
      if (x.bottom <= r.bottom && row.querySelector(".diff-gap-text") === null)
        k = i;
    });
    return k;
  });
  const row = grid.locator(".code-row").nth(last);
  const text = (await row.locator(".code-cell").last().textContent()) ?? "";
  await row.locator(".code-cell").last().click();
  await expect(grid.locator(":focus")).toHaveCount(1);
  await writeFile(join(project.root, "G.hs"), src([10, 35, 60, 110, 160]));
  await page.keyboard.press("r");
  await reloaded(page);
  await expect(page).toHaveURL(/\/diff\/G\.hs$/);
  const cursor = grid.locator(".code-cursor-line");
  await expect(cursor.locator(".code-cell").last()).toHaveText(text);
  await expect(cursor.locator(":focus")).toHaveCount(1);
  // In the middle of the box, not pushed to its bottom edge or under
  // it (WebKit) by a kept top row.
  await expect
    .poll(async () => {
      const c = await cursor.boundingBox();
      const b = await box.boundingBox();
      if (c === null || b === null) return false;
      const mid = c.y + c.height / 2;
      return mid > b.y + b.height / 4 && mid < b.y + (b.height * 3) / 4;
    })
    .toBe(true);
});

// Review r3 S1 (D-370, D-356): ↓ past the box's bottom leaves the top
// row cut. A reload keeps the top row whole at the top, so a cursor on
// the last row must still be whole in the box. Diff and source.
for (const view of ["diff", "source"] as const) {
  test(`${view}: the cursor on the last row after ↓, Reload: still whole in the box`, async ({
    page,
    startServer,
  }) => {
    await page.setViewportSize({ width: 1280, height: 640 });
    const long = (above: string, edit: boolean) =>
      "module L where\n\n" +
      above +
      Array.from(
        { length: 200 },
        (_, i) =>
          `f${i} :: Int\nf${i} = ${i}${edit && i % 3 === 0 ? " + 1" : ""}\n`,
      ).join("");
    await writeFile(join(project.root, "L.hs"), long("", false));
    commitAll(project.root, "long");
    await writeFile(join(project.root, "L.hs"), long("", true));
    const server = await startServer({
      root: project.root,
      diff: view === "diff" ? "HEAD" : undefined,
    });
    await page.goto(
      server.base + (view === "diff" ? "diff/L.hs" : "src/tree/L.hs"),
    );
    const box = page.locator("main .code-view");
    await expect(box.locator(".code-row").first()).toBeVisible();
    if (view === "source") {
      await expect(
        page.locator("main .outline-button:not([aria-disabled])"),
      ).toBeVisible();
    }
    await settle(page);
    await box.locator(".code-row").nth(1).locator(".code-cell").last().click();
    for (let i = 0; i < 40; i++) await page.keyboard.press("ArrowDown");
    const cur = ".code-cursor-line";
    const where = () =>
      box.evaluate((b, sel) => {
        const r = b.getBoundingClientRect();
        const c = b.querySelector<HTMLElement>(sel);
        if (c === null) return null;
        const x = c.getBoundingClientRect();
        return {
          top: x.top - r.top - b.clientTop,
          bottom: x.bottom - r.top - b.clientTop,
          ch: b.clientHeight,
          st: b.scrollTop,
          text: c.querySelector(".code-cell:last-child")?.textContent,
        };
      }, cur);
    const before = await where();
    // Scrolled, the top row cut, the cursor at the bottom.
    expect(before!.st).toBeGreaterThan(0);
    expect(before!.bottom).toBeGreaterThan(before!.ch - 25);
    await writeFile(join(project.root, "L.hs"), long("-- x\n", true));
    await page.keyboard.press("r");
    await reloaded(page);
    await expect
      .poll(async () => {
        const w = await where();
        return (
          w !== null &&
          w.text === before!.text &&
          w.top >= -0.5 &&
          w.bottom <= w.ch + 0.5
        );
      })
      .toBe(true);
  });
}

// N3 (D-370): a diff page never touched keeps no hash and its top row.
test("--diff HEAD: no hash, scrolled, Reload: no hash, the same top row", async ({
  page,
  startServer,
}) => {
  // Every third line edited: no gaps, every row shown.
  const long = (above: string, edit: boolean) =>
    "module L where\n\n" +
    above +
    Array.from(
      { length: 200 },
      (_, i) => `f${i} = ${i}${edit && i % 3 === 0 ? " + 1" : ""}\n`,
    ).join("");
  await writeFile(join(project.root, "L.hs"), long("", false));
  commitAll(project.root, "long");
  await writeFile(join(project.root, "L.hs"), long("", true));
  const server = await startServer({ root: project.root, diff: "HEAD" });
  await page.goto(server.base + "diff/L.hs");
  const box = page.locator("main .code-view");
  await expect(box.locator(".code-row").first()).toBeVisible();
  const top = () =>
    box.evaluate((b) => {
      const t = b.getBoundingClientRect().top;
      const rows = [...b.querySelectorAll<HTMLElement>(".code-row")];
      return rows
        .find((row) => {
          const r = row.getBoundingClientRect();
          return r.top <= t + r.height / 2 && t + r.height / 2 < r.bottom;
        })
        ?.querySelector(".code-cell")?.textContent;
    });
  await box.evaluate((b) => {
    const r = b.querySelector(".code-row")!.getBoundingClientRect();
    b.scrollTop = Math.round((100 + 1 / 4) * r.height);
  });
  await expect.poll(top).toMatch(/^f\d+ = /);
  const before = await top();
  await writeFile(join(project.root, "L.hs"), long(three, true));
  await button(page).click();
  await reloaded(page);
  await expect(page).toHaveURL(/\/diff\/L\.hs$/);
  await expect.poll(top).toBe(before);
});

test("source: the outline late, focus moved out meanwhile: it stays out", async ({
  page,
  startServer,
}) => {
  const server = await startServer({ root: project.root });
  await openSource(page, server.base, "#L9");
  await cursorRow(page).locator('[tabindex="0"]').focus();
  // After the reload, api/source answers once we let it.
  let release: (() => void) | undefined;
  const held = new Promise<void>((r) => (release = r));
  await page.route(/\/api\/source\//, async (route) => {
    await held;
    await route.continue();
  });
  await writeFile(join(project.root, "R.hs"), reloadRHs({ above: three }));
  await page.keyboard.press("r");
  await expect(status(page)).toHaveText("Files reloaded.");
  // The old line, for now; focus went with it.
  await expect(cursorRow(page)).toHaveAttribute("data-line", "9");
  await button(page).focus();
  release?.();
  await expect(page).toHaveURL(/#L12$/);
  await expect(cursorRow(page)).toContainText("target = 2");
  await expect(button(page)).toBeFocused();
  await settle(page);
});

test("source: scrolled, never clicked: the same top line (T17a review N3)", async ({
  page,
  startServer,
}) => {
  const long = (above: string) =>
    "module L where\n\n" +
    above +
    Array.from({ length: 200 }, (_, i) => `f${i} :: Int\nf${i} = ${i}\n`).join(
      "",
    );
  await writeFile(join(project.root, "L.hs"), long(""));
  const server = await startServer({ root: project.root });
  await page.goto(server.base + "src/tree/L.hs");
  await expect(
    page.locator("main .outline-button:not([aria-disabled])"),
  ).toBeVisible();
  const box = page.locator("main .code-view");
  const top = () =>
    box.evaluate((b) => {
      const t = b.getBoundingClientRect().top;
      const rows = [...b.querySelectorAll<HTMLElement>(".code-row[data-line]")];
      // The row half a row below the top edge.
      return rows.find((row) => {
        const r = row.getBoundingClientRect();
        return r.top <= t + r.height / 2 && t + r.height / 2 < r.bottom;
      })?.textContent;
    });
  // Line 93 at the top (a bit of it off screen).
  await box.evaluate((b) => {
    const r = b.querySelector(".code-row[data-line]")!.getBoundingClientRect();
    b.scrollTop = Math.round((92 + 1 / 4) * r.height);
  });
  // The virtual rows follow the scroll a moment later.
  await expect.poll(top).toBe("f45 :: Int");
  const before = await top();
  await writeFile(join(project.root, "L.hs"), long(three));
  await button(page).click();
  await reloaded(page);
  await expect(page).toHaveURL(/\/src\/tree\/L\.hs$/);
  await expect.poll(top).toBe(before);
});
