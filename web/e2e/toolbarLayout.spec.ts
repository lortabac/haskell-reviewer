// Toolbars and file steps across widths (D-366, D-367, D-420): the
// toolbar's buttons on one row from 1024 px, the hint beside them when
// main is at least 67rem wide (else under them), the find bar under
// both, the file steps beside the h1. Also with CI's wider font
// (support/wideFont.ts). fixtures/repos/diffview.sh, --diff HEAD~1..HEAD.
import type { Locator, Page } from "@playwright/test";
import { noSideways } from "./support/a11y";
import { expect, test } from "./support/fixtures";
import type { Server } from "./support/server";
import { settle } from "./support/settle";
import { widen } from "./support/wideFont";

const widths = [1440, 1280, 1024, 768];

type Box = { x: number; y: number; width: number; height: number };

async function boxes(l: Locator): Promise<Box[]> {
  return l.evaluateAll((els) =>
    els.map((e) => {
      const r = e.getBoundingClientRect();
      return { x: r.x, y: r.y, width: r.width, height: r.height };
    }),
  );
}

// The toolbar's first row: its buttons, the View menu's and the
// Outline popup's.
const rowOne = (page: Page) =>
  page.locator(
    "main .code-toolbar > button, main .code-toolbar .menu-button, main .code-toolbar .outline-button",
  );

// main's content is at least 67rem wide: the hint's room (code.css).
const hintBeside = (page: Page): Promise<boolean> =>
  page.locator("main").evaluate((m) => {
    const cs = getComputedStyle(m);
    const w =
      m.clientWidth - parseFloat(cs.paddingLeft) - parseFloat(cs.paddingRight);
    const rem = parseFloat(getComputedStyle(document.documentElement).fontSize);
    return w >= 67 * rem;
  });

async function open(
  page: Page,
  server: Server,
  rest: string,
  width: number,
  wide: boolean,
): Promise<number> {
  await page.setViewportSize({ width, height: 900 });
  await page.goto(server.base + rest);
  await expect(page.locator("main h1")).toBeVisible();
  await settle(page);
  await page.evaluate(() => document.fonts.ready);
  // The letter-spacing widen() had to add: 0 when the page's font is
  // already that wide.
  return wide ? await widen(page, "body") : 0;
}

// One row: every button's top within 2 px of the first's.
function oneRow(bs: Box[], what: string): void {
  const ys = bs.map((b) => Math.round(b.y));
  expect(
    Math.max(...ys) - Math.min(...ys),
    `${what}: buttons on more than one row (${ys.join(", ")})`,
  ).toBeLessThanOrEqual(2);
}

// The file steps sit beside the h1: on the same line, inside main, the
// two buttons side by side.
async function stepsBeside(page: Page, what: string): Promise<void> {
  const steps = await boxes(page.locator("main .file-steps button"));
  expect(steps, what).toHaveLength(2);
  oneRow(steps, `${what} file steps`);
  const h = (await page.locator("main h1").boundingBox())!;
  const m = (await page.locator("main").boundingBox())!;
  const s = steps[0]!;
  expect(s.y, `${what}: steps below the h1`).toBeLessThan(h.y + h.height);
  expect(s.y + s.height, `${what}: steps above the h1`).toBeGreaterThan(h.y);
  const right = steps[1]!.x + steps[1]!.width;
  expect(right, `${what}: steps out of main`).toBeLessThanOrEqual(
    m.x + m.width,
  );
}

async function start(
  startServer: (o: { root: string; diff?: string }) => Promise<Server>,
  root: string,
): Promise<Server> {
  const server = await startServer({ root, diff: "HEAD~1..HEAD" });
  await server.waitForLog(/indexing: done/, 20_000);
  return server;
}

for (const wide of [false, true]) {
  const font = wide ? ", wide font" : "";
  test(`diff and source toolbars at each width${font}`, async ({
    page,
    startServer,
    diffviewProject,
  }) => {
    const server = await start(startServer, diffviewProject.root);
    const pages: [string, string, number][] = [
      // URL, name, buttons on row one.
      ["diff/src/Pairs.hs", "diff", 5],
      ["src/head/src/Pairs.hs", "source", 5],
    ];
    for (const width of widths) {
      for (const [rest, name, n] of pages) {
        const what = `${name} ${width}px${font}`;
        const ls = await open(page, server, rest, width, wide);
        // The CI runners' font is already that wide, so this run would
        // repeat the one without it. Skips the whole test.
        test.skip(wide && ls < 0.05, "the page's font is already that wide");
        const row = rowOne(page);
        await expect(row).toHaveCount(n);
        const bs = await boxes(row);
        if (width >= 1024) oneRow(bs, what);
        // The hint beside the buttons, at the right, or under them.
        const hint = (await page.locator("main .code-hint").boundingBox())!;
        const top = Math.min(...bs.map((b) => b.y));
        const right = Math.max(...bs.map((b) => b.x + b.width));
        let bottom = Math.max(...bs.map((b) => b.y + b.height));
        if (await hintBeside(page)) {
          expect(hint.y, `${what}: hint beside`).toBeLessThan(bottom);
          expect(hint.y + hint.height, `${what}: hint beside`).toBeGreaterThan(
            top,
          );
          expect(hint.x, `${what}: hint at the right`).toBeGreaterThan(right);
          bottom = Math.max(bottom, hint.y + hint.height);
        } else {
          expect(hint.y, `${what}: hint`).toBeGreaterThanOrEqual(bottom - 1);
        }
        await stepsBeside(page, what);
        await noSideways(page);
        // Find open: the buttons stay put, the bar is under them (and
        // under the hint when it is beside them).
        if (width === 1024 || width === 1440) {
          await page.locator("main .code-find-button").click();
          const bar = page.locator("main .code-find-bar");
          await expect(bar).toBeVisible();
          const after = await boxes(row);
          expect(
            after.map((b) => Math.round(b.y)),
            what,
          ).toEqual(bs.map((b) => Math.round(b.y)));
          const r = (await bar.boundingBox())!;
          expect(r.y, `${what}: find bar`).toBeGreaterThanOrEqual(bottom - 1);
        }
      }
    }
  });

  test(`file steps beside the h1 on docs and no-row pages${font}`, async ({
    page,
    startServer,
    diffviewProject,
  }) => {
    const server = await start(startServer, diffviewProject.root);
    for (const width of widths) {
      for (const rest of [
        "docs/head/Pairs",
        "src/head/data.bin",
        "diff/data.bin",
      ]) {
        const ls = await open(page, server, rest, width, wide);
        test.skip(wide && ls < 0.05, "the page's font is already that wide");
        await stepsBeside(page, `${rest} ${width}px${font}`);
        await noSideways(page);
      }
    }
  });
}

test("320 px: the file steps and the toolbar fit", async ({
  page,
  startServer,
  diffviewProject,
}) => {
  const server = await start(startServer, diffviewProject.root);
  for (const rest of ["diff/src/Pairs.hs", "src/head/src/Pairs.hs"]) {
    await open(page, server, rest, 320, false);
    await expect(page.locator("main .file-steps")).toBeVisible();
    await noSideways(page);
  }
});
