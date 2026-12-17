// The header search box (D-209): typing, arrow keys, Enter, Escape,
// a module, a qualified query and a field; the not-found box finds a
// declaration too (amends D-183).
import type { Locator, Page } from "@playwright/test";
import { longModule } from "./support/project";
import { widen } from "./support/wideFont";
import { expect, moduleNotFound404, sidebar, test } from "./support/fixtures";
import {
  expectNoAxeViolations as axe,
  noSideways,
  themes,
} from "./support/a11y";

function escape(s: string): string {
  return s.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
}

// The section of a declaration, by the start of its head (docs.spec.ts
// has the same helper, not exported).
function decl(page: Page, head: string): Locator {
  return page
    .locator("section.decl")
    .filter({
      has: page.locator(":scope > .decl-head .sig", {
        hasText: new RegExp("^" + escape(head)),
      }),
    })
    .first();
}

function headerBox(page: Page): Locator {
  return page
    .locator(".frame-header")
    .getByRole("combobox", { name: "Search modules and names" });
}

function headerResults(page: Page): Locator {
  return page.locator(".frame-header .search-results a[data-kind=name]");
}

test("header: type, ArrowDown, Enter opens the declaration", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base + "docs/tree/Shapes");
  const box = headerBox(page);
  await box.fill("perimeter");
  await expect(headerResults(page).first()).toBeVisible();
  await box.press("ArrowDown");
  await box.press("Enter");
  await expect(page).toHaveURL(
    server.base + "docs/tree/Shapes#val%3Aperimeter",
  );
  await expect(decl(page, "perimeter")).toBeFocused();
  // The popup closed; the text stays.
  await expect(box).toHaveAttribute("aria-expanded", "false");
  await expect(box).toHaveValue("perimeter");
});

test("header: a path with a line opens the file there (D-376)", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base);
  const box = headerBox(page);
  await box.fill("Shapes.hs:3");
  const hit = headerResults(page).first();
  await expect(hit).toContainText("Shapes.hs");
  await expect(hit).toContainText("file, line 3");
  await box.press("Enter");
  await expect(page).toHaveURL(server.base + "src/tree/Shapes.hs#L3");
  // The cursor is on line 3: focus is in its row.
  const row = page.locator('main .code-view .code-row[data-line="3"]');
  await expect
    .poll(() => row.evaluate((el) => el.contains(document.activeElement)))
    .toBe(true);
});

test("header: a module result opens its docs page", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base);
  const box = headerBox(page);
  await box.fill("Other");
  const hit = headerResults(page).filter({ hasText: "Other" });
  await expect(hit).toHaveCount(1);
  await hit.click();
  await expect(page).toHaveURL(server.base + "docs/tree/Other");
});

test("header: a qualified query opens the right module's declaration", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base);
  const box = headerBox(page);
  await box.fill("Shapes.area");
  await expect(headerResults(page).first()).toBeVisible();
  await box.press("Enter");
  await expect(page).toHaveURL(server.base + "docs/tree/Shapes#val%3Aarea");
});

test("header: a field result lands on the nested field", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base + "docs/tree/Shapes");
  const box = headerBox(page);
  await box.fill("width");
  await expect(headerResults(page).first()).toBeVisible();
  await box.press("Enter");
  await expect(page).toHaveURL(
    server.base + "docs/tree/Shapes#field%3AShape.width",
  );
  const field = page.locator(".subdecl").filter({
    has: page.locator(":scope > .subdecl-head .sig", {
      hasText: /^width :: !Double$/,
    }),
  });
  await expect(field).toBeFocused();
});

test("header: Escape closes the popup, keeps the text; clears when already closed", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base);
  const box = headerBox(page);
  await box.fill("Shapes");
  await expect(box).toHaveAttribute("aria-expanded", "true");
  await box.press("Escape");
  await expect(box).toHaveAttribute("aria-expanded", "false");
  await expect(box).toHaveValue("Shapes");
  await box.press("Escape");
  await expect(box).toHaveValue("");
});

test("not-found page: the search box finds a declaration too", async ({
  page,
  startServer,
  docsProject,
  guard,
}) => {
  guard.allow(moduleNotFound404);
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base + "docs/tree/No.Such");
  const box = page
    .locator("main")
    .getByRole("combobox", { name: "Search modules and names" });
  await box.fill("perimeter");
  const hit = page.locator("main .search-results a[data-kind=name]");
  await expect(hit).toHaveCount(1);
  await hit.click();
  await expect(page).toHaveURL(
    server.base + "docs/tree/Shapes#val%3Aperimeter",
  );
});

test("header: typing a new query then Enter at once doesn't open the previous query's result (C1)", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base);
  const box = headerBox(page);
  await box.fill("Other");
  await expect(headerResults(page).first()).toBeVisible();
  // No waiting for the debounce: both browsers used to open "Other"
  // (the previous query's own, already-on-screen result) instead.
  await box.fill("perimeter");
  await box.press("Enter");
  await expect(page).toHaveURL(
    server.base + "docs/tree/Shapes#val%3Aperimeter",
  );
});

test("header: Enter does nothing while the popup is closed (C2)", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base);
  const box = headerBox(page);
  await box.fill("Other");
  await expect(headerResults(page).first()).toBeVisible();
  await box.press("Escape"); // closes, keeps the text
  await expect(box).toHaveAttribute("aria-expanded", "false");
  await box.press("Enter");
  await expect(page).toHaveURL(server.base);
});

test("header: the operator <+> is found and its anchor is encoded correctly", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base + "docs/tree/Shapes");
  const box = headerBox(page);
  await box.fill("<+>");
  await expect(headerResults(page).first()).toBeVisible();
  await box.press("Enter");
  await expect(page).toHaveURL(
    server.base + "docs/tree/Shapes#val%3A%3C%2B%3E",
  );
  await expect(decl(page, "(<+>)")).toBeFocused();
});

test("header: choosing the declaration already shown re-focuses it (C7)", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base + "docs/tree/Shapes#val%3Aperimeter");
  await expect(decl(page, "perimeter")).toBeFocused();
  const box = headerBox(page);
  await box.fill("perimeter");
  await expect(headerResults(page).first()).toBeVisible();
  // Same URL: the router would otherwise do nothing at all.
  await box.press("Enter");
  await expect(page).toHaveURL(
    server.base + "docs/tree/Shapes#val%3Aperimeter",
  );
  await expect(decl(page, "perimeter")).toBeFocused();
});

test("header: no match shows a visible message, not an empty popup (C5)", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base);
  const box = headerBox(page);
  await box.fill("zzzzqqq");
  const popup = page.locator(".frame-header .search-popup");
  await expect(popup).toBeVisible();
  await expect(popup.locator(".search-status")).toHaveText("No results.");
  const box2 = await popup.boundingBox();
  expect(box2?.height ?? 0).toBeGreaterThan(10);
});

test("header box shrinks at narrow widths, no sideways scroll from it (C10)", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.setViewportSize({ width: 360, height: 700 });
  await page.goto(server.base);
  const box = headerBox(page);
  await expect(box).toBeVisible();
  await expect(box).toHaveAttribute("placeholder", 'Search, or "text"');
  await box.fill("Shapes");
  await expect(headerResults(page).first()).toBeVisible();
  // Scoped to the header: the sidebar's own minimum width (unrelated
  // to this task) already keeps the whole page wider than 360px, so
  // this only checks the search box's own contribution.
  const header = await page.evaluate(() => {
    const h = document.querySelector(".frame-header");
    if (h === null) throw new Error("no header");
    return { scrollWidth: h.scrollWidth, clientWidth: h.clientWidth };
  });
  expect(header.scrollWidth).toBeLessThanOrEqual(header.clientWidth);
  await noSideways(page);
});

test("header: a pending Enter is cancelled by a sidebar click before a delayed answer lands (round 2, #1)", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base);
  // "perimeter" answers for real, just 1.5 s late: long enough that
  // it's still in flight when we click away.
  await page.route("**/api/search/tree?q=perimeter", async (route) => {
    await new Promise((resolve) => setTimeout(resolve, 1500));
    await route.continue();
  });
  const box = headerBox(page);
  await box.fill("Other");
  await expect(headerResults(page).first()).toBeVisible();
  await box.fill("perimeter");
  await box.press("Enter"); // pending: the delayed fetch hasn't answered
  await sidebar(page)
    .getByRole("link", { name: "Shapes.hs", exact: true })
    .click();
  await expect(page).toHaveURL(server.base + "docs/tree/Shapes");
  // Give the delayed answer time to land; it must not navigate us
  // away from where the sidebar click took us.
  await page.waitForTimeout(2000);
  await expect(page).toHaveURL(server.base + "docs/tree/Shapes");
});

test("header: choosing the declaration already shown by mouse doesn't scroll to the top (round 2, #2)", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base + "docs/tree/Shapes#val%3Aperimeter");
  await expect(decl(page, "perimeter")).toBeFocused();
  // Scroll away first, so a spurious scroll-to-top (the bug) is
  // distinguishable from "it just never moved".
  await page.evaluate(() => window.scrollTo(0, document.body.scrollHeight));
  await expect
    .poll(() => page.evaluate(() => window.scrollY))
    .toBeGreaterThan(0);
  const box = headerBox(page);
  await box.fill("perimeter");
  const hit = headerResults(page).first();
  await expect(hit).toBeVisible();
  await hit.click();
  await expect(page).toHaveURL(
    server.base + "docs/tree/Shapes#val%3Aperimeter",
  );
  await expect(decl(page, "perimeter")).toBeFocused();
  await expect
    .poll(() => page.evaluate(() => window.scrollY))
    .toBeGreaterThan(0);
});

for (const t of themes) {
  test(`axe: header popup open, an active option, ${t.scheme} theme`, async ({
    page,
    startServer,
    docsProject,
  }) => {
    const server = await startServer({ root: docsProject.root });
    await page.emulateMedia({ colorScheme: t.scheme });
    await page.goto(server.base);
    const box = headerBox(page);
    await box.fill("Shapes");
    await expect(headerResults(page).first()).toBeVisible();
    await box.press("ArrowDown");
    const active = page.locator(".frame-header .search-result-active");
    await expect(active).toBeVisible();
    await expect(active).toHaveCSS("outline-style", "solid");
    await axe(page, "header popup open, an active option");
  });
}

// The popup's shape (D-415): wide, a name result on one row, the long
// module cut from the left at a phone's width. Each case runs with
// the wide font too: only box-against-box checks, no pixel sizes.
const wideFont = [false, true];

async function openPopup(
  page: Page,
  base: string,
  size: { width: number; height: number },
  wide: boolean,
  query = "resolve",
): Promise<void> {
  await page.setViewportSize(size);
  await page.goto(base);
  if (wide) await widen(page);
  await headerBox(page).fill(query);
  await expect(headerResults(page).first()).toBeVisible();
}

for (const wide of wideFont) {
  const tag = wide ? ", wide font" : "";
  for (const width of [1440, 1280, 1024]) {
    test(`popup at ${width}px: wider than the box, in the window${tag}`, async ({
      page,
      startServer,
      searchProject,
    }) => {
      const server = await startServer({ root: searchProject.root });
      await openPopup(page, server.base, { width, height: 900 }, wide);
      const box = await headerBox(page).boundingBox();
      const pop = await page
        .locator(".frame-header .search-popup")
        .boundingBox();
      const win = await page.evaluate(
        () => document.documentElement.clientWidth,
      );
      if (box === null || pop === null) throw new Error("no box");
      expect(pop.width).toBeGreaterThan(box.width);
      expect(pop.x).toBeGreaterThanOrEqual(0);
      expect(pop.x + pop.width).toBeLessThanOrEqual(win);
      await noSideways(page);
    });
  }

  test(`popup at 1440px: a name result is one row${tag}`, async ({
    page,
    startServer,
    searchProject,
  }) => {
    const server = await startServer({ root: searchProject.root });
    await openPopup(page, server.base, { width: 1440, height: 900 }, wide);
    const n = await headerResults(page).count();
    expect(n).toBeGreaterThanOrEqual(3);
    for (let i = 0; i < n; i++) {
      const parts = await headerResults(page)
        .nth(i)
        .locator("> span")
        .evaluateAll((els) =>
          els.map((e) => {
            const r = e.getBoundingClientRect();
            return { top: r.top, bottom: r.bottom };
          }),
        );
      expect(parts.length).toBeGreaterThanOrEqual(3);
      const first = parts[0];
      if (first === undefined) throw new Error("no parts");
      // Each part's box overlaps the name's box vertically: one row.
      for (const p of parts) {
        expect(p.top).toBeLessThan(first.bottom);
        expect(p.bottom).toBeGreaterThan(first.top);
      }
    }
  });

  test(`popup at 320px: nothing past the window, no result lost${tag}`, async ({
    page,
    startServer,
    searchProject,
    browserName,
  }) => {
    const server = await startServer({ root: searchProject.root });
    await openPopup(page, server.base, { width: 320, height: 700 }, wide);
    const win = await page.evaluate(() => document.documentElement.clientWidth);
    const rows = page.locator(".frame-header .search-results a");
    // Wait for the settled answer ("3 results."), then count.
    const status = page.locator(".frame-header .search-status");
    await expect(status).toHaveText(/^\d+ results?\.$/);
    const total = Number.parseInt((await status.textContent()) ?? "", 10);
    await expect(
      page.locator(".frame-header .search-results a[data-kind=name]"),
    ).toHaveCount(total);
    const rights = await rows.evaluateAll((els) =>
      els.map((e) => e.getBoundingClientRect().right),
    );
    for (const r of rights) expect(r).toBeLessThanOrEqual(win);
    await noSideways(page);
    // The long module is cut from the left: its end shows.
    const mod = page
      .locator(".frame-header .search-result-module")
      .filter({ hasText: longModule })
      .first();
    const cut = await mod.evaluate((e) => e.scrollWidth > e.clientWidth);
    expect(cut).toBe(true);
    const where = await mod.evaluate((e) => {
      const t = e.querySelector("bdi")?.firstChild;
      if (t === null || t === undefined) throw new Error("no text");
      const len = t.textContent?.length ?? 0;
      const at = (i: number) => {
        const r = document.createRange();
        r.setStart(t, i);
        r.setEnd(t, i + 1);
        return r.getBoundingClientRect();
      };
      const box = e.getBoundingClientRect();
      return { last: at(len - 1), first: at(0), box };
    });
    expect(where.last.right).toBeLessThanOrEqual(where.box.right + 1);
    expect(where.last.left).toBeGreaterThanOrEqual(where.box.left - 1);
    // WebKit's Range box for a cut character is not where it is drawn
    // (the screenshot is right): the last character is the check there.
    if (browserName !== "webkit") {
      expect(where.first.right).toBeLessThanOrEqual(where.box.left + 1);
    }
    // The tip is the full module, shown on hover.
    const row = mod.locator("xpath=ancestor::a");
    await expect(row).toHaveAttribute("data-tip", longModule);
    await row.hover();
    await expect
      .poll(() => row.evaluate((e) => getComputedStyle(e, "::after").display))
      .toBe("block");
  });

  test(`popup at 320px: a tip never changes the list's scroll size${tag}`, async ({
    page,
    startServer,
    searchProject,
  }) => {
    const server = await startServer({ root: searchProject.root });
    await openPopup(page, server.base, { width: 320, height: 700 }, wide);
    const names = page.locator(
      ".frame-header .search-results a[data-kind=name]",
    );
    const list = page.locator(".frame-header .search-results");
    const sizes = () =>
      list.evaluate((e) => [
        e.scrollHeight,
        e.clientHeight,
        e.scrollWidth,
        e.clientWidth,
      ]);
    const before = await sizes();
    const n = await names.count();
    // Every name row, the last one too, cut or not.
    for (let i = 0; i < n; i++) {
      await names.nth(i).hover();
      expect(await sizes()).toEqual(before);
    }
    await names.last().hover();
    expect(await sizes()).toEqual(before);
  });

  test(`popup stays in the window when it resizes${tag}`, async ({
    page,
    startServer,
    searchProject,
  }) => {
    const server = await startServer({ root: searchProject.root });
    await openPopup(page, server.base, { width: 1440, height: 900 }, wide);
    const inside = async () => {
      const pop = await page
        .locator(".frame-header .search-popup")
        .boundingBox();
      const win = await page.evaluate(
        () => document.documentElement.clientWidth,
      );
      if (pop === null) throw new Error("no popup");
      expect(pop.x).toBeGreaterThanOrEqual(0);
      expect(pop.x + pop.width).toBeLessThanOrEqual(win);
    };
    await inside();
    // Open: the window changes under it.
    for (const width of [1024, 320]) {
      await page.setViewportSize({ width, height: 900 });
      await expect(headerResults(page).first()).toBeVisible();
      // toPass retries on throw; expect.poll does not. The resize event
      // can come after setViewportSize resolves.
      await expect(inside).toPass();
    }
    // Closed, resized, opened again.
    const box = headerBox(page);
    await box.press("Escape");
    await expect(box).toHaveAttribute("aria-expanded", "false");
    await page.setViewportSize({ width: 1024, height: 900 });
    await box.focus();
    await box.press("ArrowDown");
    await expect(headerResults(page).first()).toBeVisible();
    // Measured on open; retry anyway.
    await expect(inside).toPass();
    await noSideways(page);
  });

  test(`text search popup at 320px and 1440px${tag}`, async ({
    page,
    startServer,
    searchProject,
  }) => {
    const server = await startServer({ root: searchProject.root });
    for (const width of [320, 1440]) {
      await page.setViewportSize({ width, height: 800 });
      await page.goto(server.base);
      if (wide) await widen(page);
      await headerBox(page).fill('"resolve"');
      const hit = page.locator(".frame-header .search-hit").first();
      await expect(hit).toBeVisible();
      const pop = await page
        .locator(".frame-header .search-popup")
        .boundingBox();
      const h = await hit.boundingBox();
      if (pop === null || h === null) throw new Error("no popup");
      expect(h.x).toBeGreaterThanOrEqual(pop.x);
      expect(h.x + h.width).toBeLessThanOrEqual(pop.x + pop.width + 1);
      await noSideways(page);
    }
  });
}

for (const t of themes) {
  test(`axe: popup with a private row and an active option, ${t.scheme} theme`, async ({
    page,
    startServer,
    searchProject,
  }) => {
    const server = await startServer({ root: searchProject.root });
    await page.emulateMedia({ colorScheme: t.scheme });
    await openPopup(page, server.base, { width: 1440, height: 900 }, false);
    await expect(
      page.locator(".frame-header .search-result-private").first(),
    ).toBeVisible();
    await headerBox(page).press("ArrowDown");
    await expect(
      page.locator(".frame-header .search-result-active"),
    ).toBeVisible();
    await axe(page, `search popup (${t.scheme})`);
  });
}

// The page box (not found) has the same rows (D-415).
for (const wide of wideFont) {
  const tag = wide ? ", wide font" : "";
  test(`not-found page: rows of the box${tag}`, async ({
    page,
    startServer,
    searchProject,
    guard,
  }) => {
    guard.allow(moduleNotFound404);
    const server = await startServer({ root: searchProject.root });
    const rows = page.locator("main .search-results a[data-kind=name]");
    const open = async (width: number) => {
      await page.setViewportSize({ width, height: 900 });
      await page.goto(server.base + "docs/tree/No.Such");
      if (wide) await widen(page);
      await page
        .locator("main")
        .getByRole("combobox", { name: "Search modules and names" })
        .fill("resolve");
      await expect(rows.first()).toBeVisible();
    };
    // 1440: one row each; the list is at most 40rem.
    await open(1440);
    const n = await rows.count();
    expect(n).toBeGreaterThanOrEqual(3);
    for (let i = 0; i < n; i++) {
      const parts = await rows
        .nth(i)
        .locator("> span")
        .evaluateAll((els) =>
          els.map((e) => {
            const r = e.getBoundingClientRect();
            return { top: r.top, bottom: r.bottom };
          }),
        );
      const first = parts[0];
      if (first === undefined) throw new Error("no parts");
      for (const p of parts) {
        expect(p.top).toBeLessThan(first.bottom);
        expect(p.bottom).toBeGreaterThan(first.top);
      }
    }
    const list = await page.locator("main .search-results").boundingBox();
    const rem = await page.evaluate(() =>
      Number.parseFloat(getComputedStyle(document.documentElement).fontSize),
    );
    expect(list?.width ?? 0).toBeLessThanOrEqual(40 * rem + 1);
    // 320: the long module is cut, nothing past the window.
    await open(320);
    const win = await page.evaluate(() => document.documentElement.clientWidth);
    const rights = await rows.evaluateAll((els) =>
      els.map((e) => e.getBoundingClientRect().right),
    );
    for (const r of rights) expect(r).toBeLessThanOrEqual(win);
    const mod = page
      .locator("main .search-result-module")
      .filter({ hasText: longModule })
      .first();
    expect(await mod.evaluate((e) => e.scrollWidth > e.clientWidth)).toBe(true);
    await expect(mod.locator("xpath=ancestor::a")).toHaveAttribute(
      "data-tip",
      longModule,
    );
    await noSideways(page);
  });
}
