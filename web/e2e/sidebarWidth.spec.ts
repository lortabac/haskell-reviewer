// The sidebar (D-417): the top stays while the trees scroll; a handle
// sets the width, saved as the sidebarWidth pref.
import type { Page } from "@playwright/test";
import { mkdir, writeFile } from "node:fs/promises";
import { join } from "node:path";
import { expect, sidebar, test } from "./support/fixtures";
import type { Server } from "./support/server";
import { settle } from "./support/settle";

const handle = (page: Page) =>
  page.getByRole("separator", { name: "Sidebar width" });

// The sidebar's width in rem (16px: no zoom here).
const navRem = (page: Page): Promise<number> =>
  page
    .locator("#frame-sidebar")
    .evaluate(
      (e) => Math.round((e.getBoundingClientRect().width / 16) * 16) / 16,
    );

// Half the frame in rem, to 1/16 (a scroll bar may take some width).
const halfRem = (page: Page): Promise<number> =>
  page
    .locator(".frame")
    .evaluate((e) => Math.round((e.clientWidth / 32) * 16) / 16);

function prefsPosts(page: Page): string[] {
  const posts: string[] = [];
  page.on("request", (r) => {
    if (r.url().endsWith("/api/prefs") && r.method() === "POST") {
      posts.push(r.postData() ?? "");
    }
  });
  return posts;
}

function prefsPostSaved(page: Page): Promise<unknown> {
  return page.waitForResponse(
    (r) => r.url().endsWith("/api/prefs") && r.request().method() === "POST",
  );
}

// Drag the handle by dx px.
async function drag(page: Page, dx: number): Promise<void> {
  const box = await handle(page).boundingBox();
  if (box === null) throw new Error("no handle");
  const x = box.x + box.width / 2;
  const y = box.y + 200;
  await page.mouse.move(x, y);
  await page.mouse.down();
  await page.mouse.move(x + dx / 2, y, { steps: 4 });
  await page.mouse.move(x + dx, y, { steps: 4 });
  await page.mouse.up();
}

async function open(page: Page, server: Server, width = 1400): Promise<void> {
  await page.setViewportSize({ width, height: 700 });
  await page.goto(server.base + "docs/tree/Shapes");
  await expect(page.locator("section.decl").first()).toBeVisible();
  await settle(page);
}

async function writeUiJson(stateHome: string, json: string): Promise<void> {
  const dir = join(stateHome, "haskell-reviewer");
  await mkdir(dir, { recursive: true });
  await writeFile(join(dir, "ui.json"), json);
}

test("scroll the tree: the toggle, Changed only and the legend stay", async ({
  page,
  startServer,
  sidesProject,
}) => {
  const server = await startServer({
    root: sidesProject.root,
    diff: "HEAD~1..HEAD",
  });
  // Tall enough that the top fits (it takes at most 40%).
  await page.setViewportSize({ width: 1200, height: 420 });
  await page.goto(server.base + "docs/head/A");
  await expect(page.locator("main")).toContainText("Two.");
  await settle(page);
  const nav = sidebar(page);
  const box = nav.getByRole("checkbox", { name: "Changed only" });
  const files = nav.getByRole("button", { name: "Files", exact: true });
  await files.click();
  const scroller = nav.locator(".sidebar-scroll");
  // A small tree: make it long, so it has to scroll.
  await scroller.evaluate((e) => {
    for (let i = 0; i < 40; i++) {
      const p = document.createElement("p");
      p.textContent = `filler ${String(i)}`;
      e.append(p);
    }
  });
  await expect
    .poll(() => scroller.evaluate((e) => e.scrollHeight > e.clientHeight))
    .toBe(true);
  const before = await box.boundingBox();
  await scroller.evaluate((e) => {
    e.scrollTop = e.scrollHeight;
  });
  await expect
    .poll(() => scroller.evaluate((e) => e.scrollTop))
    .toBeGreaterThan(0);
  expect(await box.boundingBox()).toEqual(before);
  await expect(box).toBeInViewport();
  await expect(files).toBeInViewport();
  await expect(nav.locator(".change-legend")).toBeInViewport();
  // The last tree row is under the top, not behind it.
  const top = await nav.locator(".sidebar-top").boundingBox();
  const last = await scroller.locator(":scope > p").last().boundingBox();
  if (top === null || last === null) throw new Error("no boxes");
  expect(last.y).toBeGreaterThanOrEqual(top.y + top.height);
});

test("drag: wider, one save; kept over a reload and a new server", async ({
  page,
  startServer,
  docsProject,
}) => {
  const a = await startServer({ root: docsProject.root });
  await open(page, a);
  expect(await navRem(page)).toBe(18);
  const posts = prefsPosts(page);
  const saved = prefsPostSaved(page);
  await drag(page, 100);
  await saved;
  expect(posts).toEqual(['{"sidebarWidth":24.25}']);
  expect(await navRem(page)).toBe(24.25);
  await expect(handle(page)).toHaveAttribute("aria-valuenow", "24.25");
  await page.reload();
  await expect(page.locator("section.decl").first()).toBeVisible();
  expect(await navRem(page)).toBe(24.25);
  // t twice: hidden, shown, same width.
  await page.locator("#main").focus();
  await page.keyboard.press("t");
  await expect(sidebar(page)).toBeHidden();
  await page.keyboard.press("t");
  await expect(sidebar(page)).toBeVisible();
  expect(await navRem(page)).toBe(24.25);
  await settle(page);
  await a.stop();

  const b = await startServer({ root: docsProject.root });
  await open(page, b);
  expect(await navRem(page)).toBe(24.25);
  // Double-click: back to 18, saved.
  const reset = prefsPostSaved(page);
  await handle(page).dblclick();
  await reset;
  expect(await navRem(page)).toBe(18);
});

test("keys: arrows, Shift, Home, End; one save after the last key", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await open(page, server, 1000);
  const h = handle(page);
  await h.focus();
  await expect(h).toHaveAttribute("aria-valuenow", "18");
  const half = String(await halfRem(page));
  await expect(h).toHaveAttribute("aria-valuemax", half);
  const posts = prefsPosts(page);
  const saved = prefsPostSaved(page);
  await page.keyboard.press("ArrowRight");
  await page.keyboard.press("ArrowRight");
  await page.keyboard.press("Shift+ArrowRight");
  await page.keyboard.press("ArrowLeft");
  await expect(h).toHaveAttribute("aria-valuenow", "23");
  await expect(h).toHaveAttribute("aria-valuetext", "23 rem");
  expect(await navRem(page)).toBe(23);
  await saved;
  expect(posts).toEqual(['{"sidebarWidth":23}']);
  await page.keyboard.press("Home");
  await expect(h).toHaveAttribute("aria-valuenow", "12");
  await page.keyboard.press("End");
  await expect(h).toHaveAttribute("aria-valuenow", half);
  expect(await navRem(page)).toBe(Number(half));
});

test("Esc during a drag puts the width back, no save", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await open(page, server);
  const posts = prefsPosts(page);
  const box = await handle(page).boundingBox();
  if (box === null) throw new Error("no handle");
  const x = box.x + box.width / 2;
  await page.mouse.move(x, 300);
  await page.mouse.down();
  await page.mouse.move(x + 150, 300, { steps: 5 });
  await expect.poll(() => navRem(page)).toBeGreaterThan(18);
  await page.keyboard.press("Escape");
  expect(await navRem(page)).toBe(18);
  await page.mouse.up();
  expect(await navRem(page)).toBe(18);
  // Longer than the key pause: a save would have been sent by now.
  await page.waitForTimeout(800);
  expect(posts).toEqual([]);
});

for (const bad of ["5", "1000", '"wide"']) {
  test(`ui.json sidebarWidth ${bad}: the default`, async ({
    page,
    startServer,
    docsProject,
    xdg,
  }) => {
    await writeUiJson(xdg.stateHome, `{"version":1,"sidebarWidth":${bad}}\n`);
    const server = await startServer({ root: docsProject.root });
    await open(page, server);
    expect(await navRem(page)).toBe(18);
    const prefs = await page.request.get(server.base + "api/prefs");
    expect(
      ((await prefs.json()) as { sidebarWidth: number }).sidebarWidth,
    ).toBe(18);
  });
}

// Short windows, also 1366×768 at 200% zoom: the top never spills
// out of the sidebar and the tree keeps most of the room.
const shortWindows: [number, number][] = [
  [720, 450],
  [683, 384],
];
for (const [w, h] of shortWindows) {
  test(`a short window, ${String(w)}×${String(h)}: the tree keeps its room`, async ({
    page,
    startServer,
    sidesProject,
  }) => {
    const server = await startServer({
      root: sidesProject.root,
      diff: "HEAD~1..HEAD",
    });
    await page.setViewportSize({ width: w, height: h });
    await page.goto(server.base + "docs/head/A");
    await expect(page.locator("main")).toContainText("Two.");
    await settle(page);
    const m = await page.evaluate(() => {
      const box = (sel: string) => {
        const el = document.querySelector(sel);
        if (el === null) throw new Error(sel);
        return el.getBoundingClientRect();
      };
      return {
        content: box(".frame-sidebar-content"),
        top: box(".sidebar-top"),
        scroll: box(".sidebar-scroll"),
        vh: window.innerHeight,
      };
    });
    expect(m.top.bottom).toBeLessThanOrEqual(m.content.bottom + 0.5);
    expect(m.scroll.bottom).toBeLessThanOrEqual(m.content.bottom + 0.5);
    expect(m.content.bottom).toBeLessThanOrEqual(m.vh + 0.5);
    expect(m.scroll.height).toBeGreaterThanOrEqual(m.content.height * 0.55);
    // Whatever is cut off in the top can still be reached.
    const box = sidebar(page).getByRole("checkbox", { name: "Changed only" });
    await box.focus();
    await expect(box).toBeInViewport();
  });
}

test("a narrow window shows half; the saved width comes back", async ({
  page,
  startServer,
  docsProject,
  xdg,
}) => {
  await writeUiJson(xdg.stateHome, '{"version":1,"sidebarWidth":40}\n');
  const server = await startServer({ root: docsProject.root });
  await open(page, server, 1000);
  expect(await navRem(page)).toBe(await halfRem(page));
  await page.setViewportSize({ width: 1600, height: 700 });
  await expect.poll(() => navRem(page)).toBe(40);
});

test("below 40em: no handle; the sidebar is a block", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await open(page, server, 600);
  await expect(handle(page)).toBeHidden();
  const widths = await page.evaluate(() => [
    document.querySelector("#frame-sidebar")?.getBoundingClientRect().width,
    document.querySelector(".frame")?.getBoundingClientRect().width,
  ]);
  expect(widths[0]).toBe(widths[1]);
});
