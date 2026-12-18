// The header's look (D-419): the current view and the sides tell a
// snapshot from a comparison without colour. The current item's fill
// is at least 3:1 against the header in lightness, both themes. On
// compare pages the fill is in the Compare group and both sides are
// painted; on docs and source one side is current; on Home none.
import type { Page } from "@playwright/test";
import { themes } from "./support/a11y";
import { expect, test } from "./support/fixtures";
import { makeHeaderProject, type Project } from "./support/project";

let project: Project;
test.beforeAll(async () => {
  project = await makeHeaderProject();
});
test.afterAll(async () => {
  await project.remove();
});

interface Look {
  // The current view: "<group slot>:<label>".
  view: string | null;
  // WCAG contrast of the current view's fill against the header.
  fill: number;
  // Sides with aria-current, and with data-both.
  current: string[];
  both: string[];
  // Contrast of a both-sides fill against the header (0: none).
  bothFill: number;
}

function look(page: Page): Promise<Look> {
  return page.evaluate(() => {
    const rgb = (c: string): number[] => {
      const m = /rgba?\(([^)]+)\)/.exec(c);
      if (m === null) throw new Error(`colour ${c}`);
      return m[1]!.split(",").map((x) => Number.parseFloat(x));
    };
    const lum = (c: string): number => {
      const [r, g, b] = rgb(c).map((v) => {
        const x = v / 255;
        return x <= 0.03928 ? x / 12.92 : ((x + 0.055) / 1.055) ** 2.4;
      });
      return 0.2126 * r! + 0.7152 * g! + 0.0722 * b!;
    };
    const ratio = (a: string, b: string): number => {
      const [hi, lo] = [lum(a), lum(b)].sort((x, y) => y - x);
      return (hi! + 0.05) / (lo! + 0.05);
    };
    const header = document.querySelector<HTMLElement>(".frame-header");
    if (header === null) throw new Error("no header");
    const bg = getComputedStyle(header).backgroundColor;
    const cur = header.querySelector<HTMLElement>(
      '.view-switch [aria-current="page"]',
    );
    const sides = [
      ...header.querySelectorAll<HTMLElement>(".side-group .side-item"),
    ];
    const both = sides.filter((e) => e.hasAttribute("data-both"));
    return {
      view:
        cur === null
          ? null
          : `${cur.closest<HTMLElement>(".view-group")?.dataset.slot ?? "?"}:${cur.dataset.label ?? "?"}`,
      fill: cur === null ? 0 : ratio(getComputedStyle(cur).backgroundColor, bg),
      current: sides
        .filter((e) => e.getAttribute("aria-current") === "page")
        .map((e) => e.dataset.label ?? "?"),
      both: both.map((e) => e.dataset.label ?? "?"),
      bothFill:
        both[0] === undefined
          ? 0
          : ratio(getComputedStyle(both[0]).backgroundColor, bg),
    };
  });
}

for (const t of themes) {
  test(`${t.scheme} theme: snapshot vs comparison, not by colour`, async ({
    page,
    startServer,
  }) => {
    const server = await startServer({
      root: project.root,
      diff: "HEAD~1..HEAD",
    });
    await server.waitForLog(/indexing: done/, 20_000);
    await page.emulateMedia({ colorScheme: t.scheme });
    const cases: [string, Partial<Look>][] = [
      ["", { view: null, current: [], both: [] }],
      ["docs/head/A", { view: "browse:Docs", current: ["head"], both: [] }],
      ["src/head/A.hs", { view: "browse:Source", current: ["head"], both: [] }],
      ["docs/base/A", { view: "browse:Docs", current: ["base"], both: [] }],
      [
        "changes",
        { view: "compare:Changes", current: [], both: ["base", "head"] },
      ],
      [
        "diff/A.hs",
        { view: "compare:Diff", current: [], both: ["base", "head"] },
      ],
    ];
    for (const [p, want] of cases) {
      await page.goto(server.base + p);
      await expect(page.locator("#main h1").first()).toBeVisible();
      await expect(async () => {
        expect(await look(page), p).toMatchObject(want);
      }).toPass();
      const got = await look(page);
      if (got.view !== null) {
        expect(got.fill, `${p}: view fill`).toBeGreaterThanOrEqual(3);
      }
      if (got.both.length > 0) {
        expect(got.bothFill, `${p}: sides fill`).toBeGreaterThanOrEqual(3);
      }
    }
  });
}

// Forced colours: every filled item is Highlight, the compare ones too
// (D-419). Emulation: Chromium only.
test("forced colours: compare items are Highlight too", async ({
  page,
  startServer,
  browserName,
}) => {
  test.skip(browserName !== "chromium", "forced colours emulation: Chromium");
  const server = await startServer({
    root: project.root,
    diff: "HEAD~1..HEAD",
  });
  await server.waitForLog(/indexing: done/, 20_000);
  await page.emulateMedia({ forcedColors: "active" });
  const paint = () =>
    page.evaluate(() => {
      const bg = (e: Element | null) =>
        e === null ? null : getComputedStyle(e).backgroundColor;
      const head = document.querySelector('.side-item[data-label="head"]');
      return {
        view: bg(document.querySelector('.view-switch [aria-current="page"]')),
        base: bg(document.querySelector('.side-item[data-label="base"]')),
        head: bg(head),
        headEdge: head === null ? null : getComputedStyle(head).borderLeftColor,
      };
    });
  // Docs: the plain current view, Highlight there.
  await page.goto(server.base + "docs/head/A");
  await expect(page.locator("#main h1").first()).toBeVisible();
  await expect(
    page.locator('.view-switch [aria-current="page"]'),
  ).toHaveAttribute("data-label", "Docs");
  const hl = (await paint()).view;
  expect(hl).not.toBeNull();
  await page.goto(server.base + "diff/A.hs");
  await expect(
    page.locator('.view-switch [aria-current="page"]'),
  ).toHaveAttribute("data-label", "Diff");
  await expect(page.locator(".side-item[data-both]")).toHaveCount(2);
  expect(await paint()).toEqual({
    view: hl,
    base: hl,
    head: hl,
    headEdge: hl,
  });
});
