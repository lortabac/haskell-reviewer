// The header's slots don't move (D-363). For each session mode and
// window width, every header slot sits at the same place (x, y, width,
// height) on every page as on Home, the header keeps its height, and
// hiding the sidebar, the outside-ROOT dot or a stopped server move
// nothing. Compared within one browser only.
import type { Locator, Page } from "@playwright/test";
import { expectNoAxeViolations, noSideways } from "./support/a11y";
import { expectRoot32, setDefaultFont32 } from "./support/defaultFont";
import { stubWriteText } from "./support/copy";
import { expect, tabKey, test } from "./support/fixtures";
import {
  headerLongBranch,
  makeHeaderProject,
  type Project,
} from "./support/project";
import type { Server } from "./support/server";
import { settle } from "./support/settle";
import { widen } from "./support/wideFont";

interface Box {
  x: number;
  y: number;
  w: number;
  h: number;
}

interface Layout {
  slots: Record<string, Box>;
  height: number;
  // The header's content is wider than the header.
  overflow: boolean;
}

const widths = [1440, 1280, 1024, 768];

// Every slot on screen.
async function layout(page: Page): Promise<Layout> {
  await page.evaluate(() => document.fonts.ready);
  return page.evaluate(() => {
    const header = document.querySelector<HTMLElement>(".frame-header");
    if (header === null) throw new Error("no header");
    const slots: Record<
      string,
      { x: number; y: number; w: number; h: number }
    > = {};
    for (const el of header.querySelectorAll<HTMLElement>("[data-slot]")) {
      // display: none (a slot that is off).
      if (el.getClientRects().length === 0) continue;
      const r = el.getBoundingClientRect();
      const name = el.dataset.slot ?? "?";
      const round = (n: number) => Math.round(n * 10) / 10;
      slots[name] = {
        x: round(r.x),
        y: round(r.y),
        w: round(r.width),
        h: round(r.height),
      };
    }
    return {
      slots,
      height: header.getBoundingClientRect().height,
      overflow: header.scrollWidth > header.clientWidth + 1,
    };
  });
}

// What differs from want, one line each.
function diffs(want: Layout, got: Layout): string[] {
  const out: string[] = [];
  for (const [name, a] of Object.entries(want.slots)) {
    const b = got.slots[name];
    if (b === undefined) out.push(`${name}: missing`);
    else if (
      Math.abs(a.x - b.x) > 1 ||
      Math.abs(a.y - b.y) > 1 ||
      Math.abs(a.w - b.w) > 1 ||
      Math.abs(a.h - b.h) > 1
    ) {
      out.push(`${name}: want ${JSON.stringify(a)}, got ${JSON.stringify(b)}`);
    }
  }
  for (const name of Object.keys(got.slots)) {
    if (!(name in want.slots)) out.push(`${name}: extra`);
  }
  if (Math.abs(want.height - got.height) > 1) {
    out.push(`header height: want ${want.height}, got ${got.height}`);
  }
  if (got.overflow) out.push("header content wider than the header");
  return out;
}

// Extra right padding on the header: less room for the slots.
function squeeze(page: Page, px: number): Promise<void> {
  return page.evaluate((n) => {
    const header = document.querySelector<HTMLElement>(".frame-header");
    // eslint-disable-next-line no-restricted-syntax -- test only
    header?.style.setProperty("padding-right", n === 0 ? "" : `${n}px`);
  }, px);
}

// sidebar: false when hidden (nothing to settle then). wide: the wide
// font above. Returns the letter-spacing widen() had to add: 0 when the
// page's font is already that wide.
async function open(
  page: Page,
  server: Server,
  rest: string,
  sidebar = true,
  wide = false,
): Promise<number> {
  await page.goto(server.base + rest);
  await expect(page.locator("#main h1").first()).toBeVisible();
  let ls = 0;
  if (wide) {
    await page.evaluate(() => document.fonts.ready);
    ls = await widen(page);
    if (process.env.HEADER_DUMP) console.log(`letter-spacing ${ls}px`);
  }
  if (sidebar) await settle(page);
  return ls;
}

// long: a diff session with a long --diff text.
type Mode = "browse" | "diff" | "worktree" | "long";

function pages(mode: Mode): string[] {
  const s = mode === "browse" ? "tree" : "head";
  const common = [
    `docs/${s}/A`,
    `src/${s}/A.hs`,
    `md/${s}/README.md`,
    `refs/${s}/A?decl=val%3Aa`,
    `search/${s}?q=answer`,
    // The Changes view; browse mode: "Not in diff mode."
    "changes",
    `src/${s}/data.bin`,
    // Not found.
    `docs/${s}/Nope`,
  ];
  return mode === "browse"
    ? common
    : [...common, "docs/base/A", "diff/A.hs", "diff/data.bin"];
}

// The slots each mode has (name: the link, the icon below 80rem).
// views: the nav; browse and compare: its two groups (D-419).
const diffViews = ["views", "browse", "compare"];
const modeSlots: Record<Mode, string[]> = {
  browse: [
    "panel",
    "name",
    "views",
    "browse",
    "search",
    "status",
    "reload",
    "copy",
    "menu",
  ],
  diff: [
    "panel",
    "name",
    ...diffViews,
    "revs",
    "sides",
    "search",
    "status",
    "copy",
    "menu",
  ],
  long: [
    "panel",
    "name",
    ...diffViews,
    "revs",
    "sides",
    "search",
    "status",
    "copy",
    "menu",
  ],
  worktree: [
    "panel",
    "name",
    ...diffViews,
    "revs",
    "sides",
    "search",
    "status",
    "reload",
    "copy",
    "menu",
  ],
};

// Do what changes a pref and wait for it to be saved: the next page
// load must see it.
async function savePref(page: Page, act: () => Promise<void>) {
  const saved = page.waitForResponse(
    (r) => r.url().endsWith("/api/prefs") && r.request().method() === "POST",
  );
  await act();
  await saved;
}

// The current view (its group's slot and label) and the compare line
// under the header (D-419).
async function look(
  page: Page,
): Promise<{ current: string | null; line: boolean }> {
  return page.evaluate(() => {
    const header = document.querySelector<HTMLElement>(".frame-header");
    if (header === null) throw new Error("no header");
    const cur = header.querySelector<HTMLElement>(
      '.view-switch [aria-current="page"]',
    );
    const group = cur?.closest<HTMLElement>(".view-group")?.dataset.slot;
    return {
      current: cur === null ? null : `${group ?? "?"}:${cur.dataset.label}`,
      line: getComputedStyle(header).boxShadow !== "none",
    };
  });
}

// What look() must give on a page (pages not listed: not checked).
function wantLook(
  mode: Mode,
  p: string,
): { current: string | null; line: boolean } | undefined {
  if (p.startsWith("docs/") && !p.endsWith("Nope"))
    return { current: "browse:Docs", line: false };
  if (p.startsWith("src/") && p.endsWith(".hs"))
    return { current: "browse:Source", line: false };
  if (p === "changes")
    return mode === "browse"
      ? { current: null, line: false }
      : { current: "compare:Changes", line: true };
  if (p === "diff/A.hs") return { current: "compare:Diff", line: true };
  return undefined;
}

const toggleSidebar = (page: Page) =>
  savePref(page, () => page.getByRole("button", { name: "Sidebar" }).click());

async function checkMode(page: Page, server: Server, mode: Mode, wide = false) {
  const go = (rest: string, sidebar = true) =>
    open(page, server, rest, sidebar, wide);
  // Wide: 1280 too (80rem, the app name text back, D-388).
  for (const width of wide ? [1280, 1024, 768] : widths) {
    await page.setViewportSize({ width, height: 900 });
    const ls = await go("");
    // The CI runners' font is already that wide (support/wideFont.ts
    // adds nothing), so this run would repeat the one without it. It
    // skips the whole test, not this iteration.
    test.skip(wide && ls < 0.05, "the page's font is already that wide");
    const home = await layout(page);
    const where = (p: string) =>
      `${mode}${wide ? " wide" : ""} ${width}px ${p}`;
    const want = modeSlots[mode];
    expect(Object.keys(home.slots).sort(), where("Home slots")).toEqual(
      want.sort(),
    );
    expect(home.overflow, where("Home overflow")).toBe(false);
    // One row from 1024 up, two rows at 768.
    const s = home.slots;
    // Room for a short status line: the CSS gives it 6rem at least, so
    // less means the row overflowed (checked above too).
    if (process.env.HEADER_DUMP) console.log(where(JSON.stringify(s)));
    expect(s.status?.w ?? 0, where(JSON.stringify(s))).toBeGreaterThan(95);
    if (width >= 1024) {
      expect(home.height, where("one row")).toBeLessThan(60);
      for (const [name, b] of Object.entries(s)) {
        expect(b.y, where(`one row: ${name}`)).toBeLessThan(25);
      }
    } else {
      expect(s.status?.y ?? 0, where("two rows")).toBeGreaterThan(
        (s.search?.y ?? 0) + 20,
      );
      expect(home.height, where("two rows")).toBeLessThan(100);
    }
    // Squeezed (a narrower header, as with a wider font): the status
    // slot keeps its 6rem while other slots give way, and when they
    // can't, the row overflows (seen), never a status quietly cut.
    if (width === 1024) {
      for (const pad of [40, 80, 160, 320]) {
        await squeeze(page, pad);
        const q = await layout(page);
        const status = q.slots.status?.w ?? 0;
        expect(
          status > 95 || q.overflow,
          where(`squeezed by ${pad}px: ${JSON.stringify(q.slots)}`),
        ).toBe(true);
      }
      await squeeze(page, 0);
    }
    expect(await look(page), where("Home look")).toEqual({
      current: null,
      line: false,
    });
    for (const p of pages(mode)) {
      await go(p);
      expect(diffs(home, await layout(page)), where(p)).toEqual([]);
      const want = wantLook(mode, p);
      if (want !== undefined) {
        await expect(async () => {
          expect(await look(page), where(`${p} look`)).toEqual(want);
        }).toPass();
      }
    }
    // The outside-ROOT dot (none in this project): its room is kept.
    if (mode !== "browse") {
      await page.locator(".rev-mark").evaluate((e) => {
        e.classList.add("rev-mark-on");
      });
      expect(diffs(home, await layout(page)), where("dot")).toEqual([]);
    }
    // The sidebar hidden: the header doesn't change.
    await toggleSidebar(page);
    await expect(page.locator(".frame-sidebar")).toBeHidden();
    expect(diffs(home, await layout(page)), where("no sidebar")).toEqual([]);
    await go("", false);
    expect(diffs(home, await layout(page)), where("no sidebar, Home")).toEqual(
      [],
    );
    await toggleSidebar(page);
    await expect(page.locator(".frame-sidebar")).toBeVisible();
  }
}

let project: Project;
test.beforeAll(async () => {
  project = await makeHeaderProject();
});
test.afterAll(async () => {
  await project.remove();
});

const startArgs: Record<Mode, string | undefined> = {
  browse: undefined,
  diff: "HEAD~1..HEAD",
  worktree: "HEAD",
  long: `HEAD~1..${headerLongBranch}`,
};

for (const mode of ["browse", "diff", "worktree", "long"] as const) {
  for (const wide of [false, true]) {
    const name = `${mode}${wide ? ", wide font" : ""}`;
    test(`${name}: the header slots stay in place`, async ({
      page,
      startServer,
      guard,
    }) => {
      test.setTimeout(180_000);
      guard.allow(/status of 404.* \[\S*\/api\/module\/\w+\/Nope\]/);
      const server = await startServer({
        root: project.root,
        diff: startArgs[mode],
      });
      await server.waitForLog(/indexing: done/, 20_000);
      await checkMode(page, server, mode, wide);
    });
  }
}

test("diff page: find, u, a status line, the menu and the revisions popover move nothing", async ({
  page,
  startServer,
}) => {
  test.setTimeout(120_000);
  await stubWriteText(page, true);
  const server = await startServer({ root: project.root, diff: "HEAD" });
  await server.waitForLog(/indexing: done/, 20_000);
  for (const width of [1440, 1024, 768]) {
    await page.setViewportSize({ width, height: 900 });
    await open(page, server, "diff/A.hs");
    const want = await layout(page);
    // The mouse off the header: a tip there is not what we check.
    const check = async (what: string) => {
      await page.mouse.move(width / 2, 880);
      expect(diffs(want, await layout(page)), `${width}px ${what}`).toEqual([]);
    };
    // The h1's left end: the file steps and the copy button float on
    // its right (D-367).
    const h1 = page.locator("#main h1").first();
    await h1.click({ position: { x: 4, y: 4 } });
    await page.keyboard.press("f");
    await expect(page.locator(".code-find-bar input")).toBeFocused();
    await check("find open");
    await page.keyboard.press("Escape");
    await h1.click({ position: { x: 4, y: 4 } });
    await page.keyboard.press("u");
    await check("u");
    await page.keyboard.press("u");
    // A status line.
    await page.getByRole("button", { name: "Copy location" }).click();
    await expect(page.locator(".keys-status")).not.toBeEmpty();
    await check("status");
    // The menu open; then shortcuts off and on again, in the ? overlay
    // (D-371), reached from the menu.
    const menu = page.getByRole("button", { name: "Settings" });
    await menu.click();
    await expect(page.getByRole("menu")).toBeVisible();
    await check("menu open");
    const flip = async () => {
      if ((await menu.getAttribute("aria-expanded")) !== "true") {
        await menu.click();
      }
      await page.getByRole("menuitem", { name: "Keyboard shortcuts" }).click();
      const dialog = page.getByRole("dialog");
      const box = dialog.getByRole("checkbox", {
        name: "Single-key shortcuts",
      });
      await expect(box).toBeFocused();
      await savePref(page, () => box.click());
      await page.keyboard.press("Escape");
      await expect(dialog).toBeHidden();
    };
    await flip();
    await check("shortcuts off");
    await flip();
    await check("shortcuts on");
    // The revisions popover.
    await page.getByRole("button", { name: /^Revisions:/ }).click();
    await expect(page.getByRole("group", { name: "Revisions" })).toBeVisible();
    await check("revisions open");
    await page.keyboard.press("Escape");
    await expect(page.getByRole("group", { name: "Revisions" })).toBeHidden();
  }
});

// What a page logs when its event stream breaks (as events.spec.ts).
const streamErrors = [
  /^error: Failed to load resource: .* \[\S*\/api\/events\]$/,
  /can’t establish a connection to the server at \S*\/api\/events\./,
  /The connection to \S*\/api\/events was interrupted/,
];

test("server stopped: the notice is read in full, the header doesn't move", async ({
  page,
  startServer,
  guard,
}) => {
  for (const re of streamErrors) guard.allow(re);
  const server = await startServer({ root: project.root, diff: "HEAD" });
  await server.waitForLog(/indexing: done/, 20_000);
  await page.setViewportSize({ width: 1024, height: 900 });
  await open(page, server, "docs/head/A");
  const want = await layout(page);
  await server.stop();
  const notice = page.locator("main .connection-notice").first();
  await expect(notice).toHaveText(
    /^(Connection lost\. Reconnecting…|This session has ended\. Run haskell-reviewer again\.)$/,
    { timeout: 15_000 },
  );
  // Whole, not cut: it may wrap, nothing hides or clips it (the
  // header's status slot was one line, nowrap, with an ellipsis).
  const cut = await notice.evaluate((e) => {
    const s = getComputedStyle(e);
    return {
      nowrap: s.whiteSpace === "nowrap",
      ellipsis: s.textOverflow === "ellipsis",
      wide: e.scrollWidth > e.clientWidth,
      tall: e.scrollHeight > e.clientHeight,
      inHeader: e.closest(".frame-header") !== null,
    };
  });
  expect(cut).toEqual({
    nowrap: false,
    ellipsis: false,
    wide: false,
    tall: false,
    inHeader: false,
  });
  expect(diffs(want, await layout(page)), "server stopped").toEqual([]);
});

// The name is a link to Home (D-424): the text from 80rem, an icon
// below.
for (const mode of ["browse", "diff"] as const) {
  test(`${mode}: the name goes Home`, async ({
    page,
    startServer,
    browserName,
  }) => {
    test.setTimeout(120_000);
    const server = await startServer({
      root: project.root,
      diff: startArgs[mode],
    });
    await server.waitForLog(/indexing: done/, 20_000);
    const s = mode === "browse" ? "tree" : "head";
    const link = page.locator('header [data-slot="name"]');
    const home = page.getByRole("heading", { name: "Home", level: 1 });
    const from = [
      `docs/${s}/A`,
      `src/${s}/A.hs`,
      "changes",
      `refs/${s}/A?decl=val%3Aa`,
      `search/${s}?q=answer`,
      ...(mode === "diff" ? ["diff/A.hs"] : []),
    ];
    await page.setViewportSize({ width: 1440, height: 900 });
    for (const rest of from) {
      await open(page, server, rest);
      // The visible text is the name (the "Home" is for the icon).
      await expect(
        page.getByRole("link", { name: "haskell-reviewer", exact: true }),
      ).toBeVisible();
      if (rest === from[0]) {
        // The tip on the name text; Esc hides it (D-300).
        const tip = () =>
          link.evaluate((el) => getComputedStyle(el, "::after").display);
        await link.hover();
        await expect.poll(tip).toBe("block");
        await page.keyboard.press("Escape");
        await expect.poll(tip).toBe("none");
      }
      await link.click();
      await expect(home).toBeVisible();
      expect(new URL(page.url()).pathname).toBe("/" + server.token);
      if (mode === "diff") {
        await expect(
          page.getByRole("heading", { name: "Changed files" }),
        ).toBeVisible();
      }
      await expect(link).toBeFocused();
      expect(await page.evaluate(() => window.scrollY), rest).toBe(0);
    }
    // Home: the current page; a click adds no history entry.
    await expect(link).toHaveAttribute("aria-current", "page");
    const before = await page.evaluate(() => history.length);
    await link.click();
    expect(await page.evaluate(() => history.length)).toBe(before);
    // Narrow: the icon, named Home, a target of 24px at least.
    for (const width of [1024, 800, 320]) {
      await page.setViewportSize({ width, height: 900 });
      await open(page, server, `docs/${s}/A`);
      const icon = page.getByRole("link", { name: "Home", exact: true });
      await expect(icon).toBeVisible();
      const b = await icon.boundingBox();
      expect(b?.width ?? 0).toBeGreaterThanOrEqual(24);
      expect(b?.height ?? 0).toBeGreaterThanOrEqual(24);
      expect(
        await page.evaluate(
          () => document.documentElement.scrollWidth <= window.innerWidth,
        ),
        `${width}px: no sideways scroll`,
      ).toBe(true);
    }
    await page.setViewportSize({ width: 1024, height: 900 });
    await open(page, server, `docs/${s}/A`);
    const icon = page.getByRole("link", { name: "Home", exact: true });
    // Tab to the link (the sidebar button is before it), then Enter.
    await page.locator("header [data-slot=panel]").focus();
    await page.keyboard.press(tabKey(browserName));
    await expect(icon).toBeFocused();
    await page.keyboard.press("Enter");
    await expect(home).toBeVisible();
    // The tip, and Esc hides it (D-300).
    await icon.hover();
    await expect
      .poll(() =>
        icon.evaluate((el) => getComputedStyle(el, "::after").content),
      )
      .toContain("Home");
    await page.keyboard.press("Escape");
    await expect
      .poll(() =>
        icon.evaluate((el) => getComputedStyle(el, "::after").display),
      )
      .toBe("none");
  });
}

// 200% text the way users get it (D-426): the browser's default font
// size at 32px, so the root and the media queries both double. Chromium
// only (CDP). A root-only change (user styles) isn't supported in the
// header.
for (const mode of ["worktree", "long"] as const) {
  for (const width of [1024, 1280]) {
    test(`200% default font size, ${width}×800, ${mode}, wide font: the header fits`, async ({
      page,
      startServer,
      browserName,
    }) => {
      test.skip(
        browserName !== "chromium",
        "the default font size is set through a CDP session",
      );
      test.setTimeout(120_000);
      const server = await startServer({
        root: project.root,
        diff: startArgs[mode],
      });
      await server.waitForLog(/indexing: done/, 20_000);
      await page.setViewportSize({ width, height: 800 });
      await setDefaultFont32(page);
      const inside = async (what: string, loc: Locator) => {
        const b = await loc.boundingBox();
        expect(b, `${what}: a box`).not.toBeNull();
        expect(b!.x, `${what}: left`).toBeGreaterThanOrEqual(0);
        expect(b!.x + b!.width, `${what}: right`).toBeLessThanOrEqual(width);
      };
      for (const p of ["", "docs/head/A", "src/head/A.hs", "diff/A.hs"]) {
        await open(page, server, p, true, true);
        await expectRoot32(page, p);
        const l = await layout(page);
        expect(l.overflow, `${p}: header overflow`).toBe(false);
        await noSideways(page);
        // The search popup and the ⋯ menu stay inside the window.
        const search = page
          .locator(".frame-header")
          .getByRole("combobox", { name: "Search modules and names" });
        await search.fill("answer");
        const popup = page.locator(".frame-header .search-popup");
        await expect(popup).toBeVisible();
        await inside(`${p}: search popup`, popup);
        await search.press("Escape");
        await page.getByRole("button", { name: "Settings" }).click();
        const menu = page.getByRole("menu");
        await expect(menu).toBeVisible();
        await inside(`${p}: menu`, menu);
        await page.keyboard.press("Escape");
        await noSideways(page);
        if (p === "") await expectNoAxeViolations(page, `Home at ${width}px`);
      }
    });
  }
}
