// The header's slots don't move (D-363). For each session mode and
// window width, every header slot sits at the same place (x, y, width,
// height) on every page as on Home, the header keeps its height, and
// hiding the sidebar, the outside-ROOT dot or a stopped server move
// nothing. Compared within one browser only.
import type { Page } from "@playwright/test";
import { stubWriteText } from "./support/copy";
import { expect, test } from "./support/fixtures";
import {
  headerLongBranch,
  makeHeaderProject,
  type Project,
} from "./support/project";
import type { Server } from "./support/server";
import { settle } from "./support/settle";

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
      // display: none (the app name below 80rem).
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

// A wide font, the same on every machine: the header's letter-spacing
// is set so that a probe, "DocsSourceDiff" in bold (the view switch's
// labels, as wide as their bold copies), is as wide as DejaVu Sans
// Bold makes it on the Ubuntu CI runners (views slot 187.2 px at 1024
// minus padding, borders and gaps: 137.2 px). 0 when the page's own
// font is already that wide. A CSSOM write: the CSP blocks a style
// attribute or tag.
const wideProbe = "DocsSourceDiff";
const wideTarget = 137.2;

// Sets it; gives the letter-spacing in px.
function widen(page: Page): Promise<number> {
  return page.evaluate(
    ([text, target]) => {
      const header = document.querySelector<HTMLElement>(".frame-header");
      if (header === null) throw new Error("no header");
      const probe = document.createElement("span");
      probe.textContent = text;
      /* eslint-disable no-restricted-syntax -- test only, see above */
      probe.style.setProperty("font-weight", "600");
      probe.style.setProperty("white-space", "nowrap");
      probe.style.setProperty("letter-spacing", "0");
      header.append(probe);
      const w = probe.getBoundingClientRect().width;
      probe.remove();
      const ls = Math.max(0, (target - w) / text.length);
      header.style.setProperty("letter-spacing", `${ls}px`);
      /* eslint-enable no-restricted-syntax */
      return ls;
    },
    [wideProbe, wideTarget] as const,
  );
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
// font above.
async function open(
  page: Page,
  server: Server,
  rest: string,
  sidebar = true,
  wide = false,
): Promise<void> {
  await page.goto(server.base + rest);
  await expect(page.locator("#main h1").first()).toBeVisible();
  if (wide) {
    await page.evaluate(() => document.fonts.ready);
    const ls = await widen(page);
    if (process.env.HEADER_DUMP) console.log(`letter-spacing ${ls}px`);
  }
  if (sidebar) await settle(page);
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
    `src/${s}/data.bin`,
    // Not found.
    `docs/${s}/Nope`,
  ];
  return mode === "browse"
    ? common
    : [...common, "docs/base/A", "diff/A.hs", "diff/data.bin"];
}

// The slots each mode has (name: below 80rem).
const modeSlots: Record<Mode, string[]> = {
  browse: ["panel", "views", "search", "status", "reload", "copy", "menu"],
  diff: ["panel", "views", "revs", "sides", "search", "status", "copy", "menu"],
  long: ["panel", "views", "revs", "sides", "search", "status", "copy", "menu"],
  worktree: [
    "panel",
    "views",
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

const toggleSidebar = (page: Page) =>
  savePref(page, () => page.getByRole("button", { name: "Sidebar" }).click());

async function checkMode(page: Page, server: Server, mode: Mode, wide = false) {
  const go = (rest: string, sidebar = true) =>
    open(page, server, rest, sidebar, wide);
  for (const width of wide ? [1024, 768] : widths) {
    await page.setViewportSize({ width, height: 900 });
    await go("");
    const home = await layout(page);
    const where = (p: string) =>
      `${mode}${wide ? " wide" : ""} ${width}px ${p}`;
    const want = [...modeSlots[mode], ...(width >= 1280 ? ["name"] : [])];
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
    for (const p of pages(mode)) {
      await go(p);
      expect(diffs(home, await layout(page)), where(p)).toEqual([]);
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
    await page.locator("#main h1").first().click();
    await page.keyboard.press("f");
    await expect(page.locator(".code-find-bar input")).toBeFocused();
    await check("find open");
    await page.keyboard.press("Escape");
    await page.locator("#main h1").first().click();
    await page.keyboard.press("u");
    await check("u");
    await page.keyboard.press("u");
    // A status line.
    await page.getByRole("button", { name: "Copy location" }).click();
    await expect(page.locator(".keys-status")).not.toBeEmpty();
    await check("status");
    // The menu: open, shortcuts off, open again, close.
    const menu = page.getByRole("button", { name: "Settings" });
    await menu.click();
    await expect(page.getByRole("menu")).toBeVisible();
    await check("menu open");
    await page
      .getByRole("menuitemcheckbox", { name: "Single-key shortcuts" })
      .click();
    await expect(page.getByRole("menu")).toBeHidden();
    await check("shortcuts off");
    await menu.click();
    await savePref(page, () =>
      page
        .getByRole("menuitemcheckbox", { name: "Single-key shortcuts" })
        .click(),
    );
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
