// The code fills the window (D-420): on a long file the page itself
// doesn't scroll and the box ends at the window's bottom, in source,
// unified and split diff, with the find bar open too, and with CI's
// wider font. A short file stays short. At 320 px and 200% text the box
// keeps 12rem and the page scrolls instead.
import type { Locator, Page } from "@playwright/test";
import { noSideways } from "./support/a11y";
import { expectRoot32, setDefaultFont32 } from "./support/defaultFont";
import { expect, test } from "./support/fixtures";
import type { Server } from "./support/server";
import { widen } from "./support/wideFont";

const box = (page: Page): Locator => page.locator("main .code-view");

const sizes = [
  { width: 1440, height: 900 },
  { width: 1024, height: 768 },
];

async function load(page: Page, url: string): Promise<void> {
  await page.goto(url);
  await expect(box(page).locator(".code-row").first()).toBeVisible();
  await page.evaluate(() => document.fonts.ready);
}

// The page doesn't scroll; the box ends at the window's bottom and
// reaches main's sides.
async function fills(page: Page, what: string): Promise<void> {
  await expect(async () => {
    const m = await page.evaluate(() => {
      const se = document.scrollingElement!;
      const b = document.querySelector("main .code-view")!;
      const r = b.getBoundingClientRect();
      const main = document.querySelector("main")!.getBoundingClientRect();
      return {
        scroll: se.scrollHeight - se.clientHeight,
        bottom: r.bottom,
        inner: window.innerHeight,
        left: r.left - main.left,
        right: main.right - r.right,
      };
    });
    expect(m.scroll, `${what}: page scroll`).toBeLessThanOrEqual(1);
    expect(Math.abs(m.bottom - m.inner), `${what}: box bottom`).toBeLessThan(2);
    expect(Math.abs(m.left), `${what}: left edge`).toBeLessThan(1);
    expect(Math.abs(m.right), `${what}: right edge`).toBeLessThan(1);
  }).toPass();
}

// f opens the find bar: the box gives it the row, the top line stays.
async function withFind(page: Page, what: string): Promise<void> {
  const v = box(page);
  await v.evaluate((b) => {
    b.scrollTop = 4000;
  });
  const top = await v.evaluate((b) => b.scrollTop);
  await page.locator("main h1").click();
  await page.keyboard.press("f");
  await expect(page.locator("main .code-find-bar input")).toBeFocused();
  await fills(page, `${what}, find open`);
  expect(await v.evaluate((b) => b.scrollTop), `${what}: top line`).toBe(top);
}

async function startDiff(
  startServer: (o: { root: string; diff?: string }) => Promise<Server>,
  root: string,
): Promise<Server> {
  const server = await startServer({ root, diff: "HEAD~1..HEAD" });
  await server.waitForLog(/indexing: done/, 20_000);
  return server;
}

for (const wide of [false, true]) {
  const font = wide ? ", wide font" : "";

  test(`source: the box ends at the window's bottom${font}`, async ({
    page,
    startServer,
    project,
    outlineProject,
  }) => {
    const plain = await startServer({ root: project.root });
    const hs = await startServer({ root: outlineProject.root });
    for (const size of sizes) {
      await page.setViewportSize(size);
      for (const url of [
        plain.base + "src/tree/data/lines-20k.txt",
        hs.base + "src/tree/Outline.hs",
      ]) {
        const what = `${url.split("/").pop()!} ${size.width}px${font}`;
        await load(page, url);
        if (url.endsWith(".hs")) {
          // The outline in: the toolbar has its last button.
          await expect(
            page.locator("main .outline-button:not([aria-disabled])"),
          ).toBeVisible({ timeout: 20_000 });
        }
        if (wide) await widen(page, "body");
        await fills(page, what);
        await withFind(page, what);
      }
    }
  });

  test(`diff, unified and split: the box ends at the window's bottom${font}`, async ({
    page,
    startServer,
    diffviewProject,
  }) => {
    const server = await startDiff(startServer, diffviewProject.root);
    for (const size of sizes) {
      await page.setViewportSize(size);
      for (const rest of ["big.txt", "big.txt?layout=split"]) {
        const what = `${rest} ${size.width}px${font}`;
        await load(page, server.base + "diff/" + rest);
        if (wide) await widen(page, "body");
        await fills(page, what);
        await withFind(page, what);
      }
    }
  });
}

test("a short wide window: main and the sidebar grow together", async ({
  page,
  startServer,
  project,
}) => {
  const server = await startServer({ root: project.root });
  // The sidebar beside main; the 12rem floor wins.
  await page.setViewportSize({ width: 844, height: 390 });
  await load(page, server.base + "src/tree/data/lines-20k.txt");
  const m = await page.evaluate(() => {
    const se = document.scrollingElement!;
    const r = (s: string) => document.querySelector(s)!.getBoundingClientRect();
    return {
      scroll: se.scrollHeight,
      main: r("main").bottom,
      side: r(".frame-sidebar").bottom,
      box: r("main .code-view").bottom,
      rem: parseFloat(getComputedStyle(document.documentElement).fontSize),
      boxH: r("main .code-view").height,
    };
  });
  expect(m.boxH).toBeGreaterThanOrEqual(12 * m.rem - 0.5);
  expect(m.scroll).toBeGreaterThan(390);
  expect(Math.abs(m.box - m.main)).toBeLessThan(2);
  expect(Math.abs(m.side - m.main)).toBeLessThan(1);
  expect(Math.abs(m.scroll - m.main)).toBeLessThan(2);
});

test("a short file stays short", async ({ page, startServer, project }) => {
  const server = await startServer({ root: project.root });
  await page.setViewportSize({ width: 1440, height: 900 });
  // Exactly 5 lines.
  await load(page, server.base + "src/tree/src/Main.hs");
  const v = box(page);
  const row = (await v.locator(".code-row").first().boundingBox())!.height;
  const h = await v.evaluate((b) => b.clientHeight);
  expect(Math.abs(h - 5 * row)).toBeLessThan(2);
});

// 12rem in px, at the page's root font size.
const floor = (page: Page): Promise<number> =>
  page.evaluate(
    () => 12 * parseFloat(getComputedStyle(document.documentElement).fontSize),
  );

// main doesn't scroll sideways.
async function mainFits(page: Page): Promise<void> {
  const m = await page
    .locator("main")
    .evaluate((el) => ({ scroll: el.scrollWidth, client: el.clientWidth }));
  expect(m.scroll).toBeLessThanOrEqual(m.client);
}

// whole: the whole page has no sideways scroll, else main only.
async function narrowChecks(
  page: Page,
  what: string,
  whole = true,
): Promise<void> {
  if (whole) await noSideways(page);
  await mainFits(page);
  const h = (await box(page).boundingBox())!.height;
  expect(h, `${what}: box height`).toBeGreaterThanOrEqual(
    (await floor(page)) - 0.5,
  );
  // Every toolbar button is reachable and can be pressed.
  const buttons = page.locator("main .code-toolbar button:visible");
  const n = await buttons.count();
  expect(n, what).toBeGreaterThanOrEqual(3);
  for (let i = 0; i < n; i++) {
    await buttons.nth(i).scrollIntoViewIfNeeded();
    await expect(buttons.nth(i)).toBeInViewport();
    // Not covered: a press lands on it (off ones too).
    const hit = await buttons.nth(i).evaluate((b) => {
      const r = b.getBoundingClientRect();
      const at = document.elementFromPoint(
        r.x + r.width / 2,
        r.y + r.height / 2,
      );
      return at !== null && b.contains(at);
    });
    expect(hit, `${what}: button ${i}`).toBe(true);
  }
  // A line link: the row comes on the page (bringOnPage).
  await page.evaluate(() => {
    window.location.hash = "#L150";
  });
  const row = box(page).locator('.code-row[data-line="150"]');
  await expect(row).toBeInViewport();
  // PageDown moves the box.
  const before = await box(page).evaluate((b) => b.scrollTop);
  await row.locator(".code-cell").click();
  await page.keyboard.press("PageDown");
  await expect(async () => {
    expect(await box(page).evaluate((b) => b.scrollTop)).toBeGreaterThan(
      before,
    );
  }).toPass();
}

test("320 px: no sideways scroll, a 12rem box, all reachable", async ({
  page,
  startServer,
  project,
}) => {
  const server = await startServer({ root: project.root });
  await page.setViewportSize({ width: 320, height: 640 });
  await load(page, server.base + "src/tree/data/lines-20k.txt");
  await narrowChecks(page, "320px");
});

test("200% zoom: no sideways scroll, a 12rem box, all reachable", async ({
  page,
  startServer,
  project,
}) => {
  const server = await startServer({ root: project.root });
  // A 1280×800 window at 200%.
  await page.setViewportSize({ width: 640, height: 400 });
  await load(page, server.base + "src/tree/data/lines-20k.txt");
  await narrowChecks(page, "200% zoom");
});

test("200% text: a 12rem box, all reachable", async ({
  page,
  startServer,
  project,
}) => {
  const server = await startServer({ root: project.root });
  await page.setViewportSize({ width: 1280, height: 800 });
  await load(page, server.base + "src/tree/data/lines-20k.txt");
  // Text zoom: a CSSOM write (an inline <style> breaks the CSP).
  await page.evaluate(() =>
    // eslint-disable-next-line no-restricted-syntax -- the test's zoom
    document.documentElement.style.setProperty("font-size", "200%"),
  );
  // The header is wider than the window at this text size (not ours,
  // D-426: a root-only change isn't supported in the header): main
  // only.
  await narrowChecks(page, "200% text", false);
});

// The same at 200% the way users get it: the browser's default font
// size, set through CDP (chromium only). The whole page fits.
test("200% default font size: no sideways scroll, a 12rem box, all reachable", async ({
  page,
  startServer,
  project,
  browserName,
}) => {
  test.skip(
    browserName !== "chromium",
    "the default font size is set through a CDP session",
  );
  const server = await startServer({ root: project.root });
  await page.setViewportSize({ width: 1280, height: 800 });
  await setDefaultFont32(page);
  await load(page, server.base + "src/tree/data/lines-20k.txt");
  await expectRoot32(page, "200% default font size");
  await narrowChecks(page, "200% default font size");
});

// One code size (T11, D-425): 14px, so a row is 1.5 × 14 = 21px, in any
// font.
const big = "src/tree/data/lines-20k.txt";
const rowHeight = (page: Page): Promise<number> =>
  box(page)
    .locator(".code-row")
    .first()
    .evaluate((r) => r.getBoundingClientRect().height);
const rowAt = (page: Page, n: number): Locator =>
  box(page).locator(`.code-row[aria-rowindex="${n}"]`);

test("code is 14px: rows are 21px, signatures too", async ({
  page,
  startServer,
  project,
  docsProject,
}) => {
  const server = await startServer({ root: project.root });
  await load(page, server.base + big);
  expect(await rowHeight(page)).toBeCloseTo(21, 1);
  expect(
    await box(page)
      .locator(".code-row .code-cell")
      .first()
      .evaluate((e) => getComputedStyle(e).fontSize),
  ).toBe("14px");
  const docs = await startServer({ root: docsProject.root });
  await page.goto(docs.base + "docs/tree/Shapes");
  const sig = page.locator(".decl-head .sig").first();
  await expect(sig).toBeVisible();
  expect(await sig.evaluate((e) => getComputedStyle(e).fontSize)).toBe("14px");
});

test("200% text: rows are 42px; #L, g g, G and find land on screen", async ({
  page,
  startServer,
  project,
}) => {
  const server = await startServer({ root: project.root });
  await page.setViewportSize({ width: 1280, height: 800 });
  await load(page, server.base + big);
  await page.evaluate(() =>
    // eslint-disable-next-line no-restricted-syntax -- the test's zoom
    document.documentElement.style.setProperty("font-size", "200%"),
  );
  await expect.poll(() => rowHeight(page)).toBeCloseTo(42, 1);
  await page.evaluate(() => {
    location.hash = "#L150";
  });
  await expect(rowAt(page, 150)).toBeInViewport();
  await page.keyboard.press("Shift+G");
  await expect(rowAt(page, 20000)).toBeInViewport();
  await page.keyboard.press("g");
  await page.keyboard.press("g");
  await expect(rowAt(page, 1)).toBeInViewport();
  await page.keyboard.press("f");
  await expect(page.locator("main .code-find-bar input")).toBeFocused();
  await page.locator("main .code-find-bar input").fill("15000");
  await expect(rowAt(page, 15000)).toBeInViewport();
});
