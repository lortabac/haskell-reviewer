// Preferences (D-197…D-205): themes, "exported only", sidebar memory,
// saved via api/prefs and read back on restart.
import type { Page } from "@playwright/test";
import { mkdir, writeFile } from "node:fs/promises";
import { join } from "node:path";
import { expect, test } from "./support/fixtures";
import { expectNoAxeViolations as axe } from "./support/a11y";
import { settle } from "./support/settle";

async function writeConfig(configHome: string, toml: string): Promise<void> {
  const dir = join(configHome, "haskell-reviewer");
  await mkdir(dir, { recursive: true });
  await writeFile(join(dir, "config.toml"), toml);
}

// The theme is in the ⋯ menu (D-364).
const settings = (page: Page) => page.getByRole("button", { name: "Settings" });
const themeItem = (page: Page, name: string) =>
  page.getByRole("menuitemradio", { name, exact: true });

async function pickTheme(page: Page, name: string): Promise<void> {
  await settings(page).click();
  await themeItem(page, name).click();
}

async function expectTheme(page: Page, name: string): Promise<void> {
  await settings(page).click();
  await expect(themeItem(page, name)).toHaveAttribute("aria-checked", "true");
  await page.keyboard.press("Escape");
}

// Set up before the action that triggers the POST (a response can
// arrive before a wait started after it): the save has reached the
// server (and been written) before the caller stops it (C5).
function prefsPostSaved(page: Page): Promise<unknown> {
  return page.waitForResponse(
    (r) => r.url().endsWith("/api/prefs") && r.request().method() === "POST",
  );
}

test("restart persistence: theme and exported only survive a restart", async ({
  page,
  startServer,
  docsProject,
}) => {
  const a = await startServer({ root: docsProject.root });
  await page.goto(a.base + "docs/tree/Shapes");
  const darkSaved = prefsPostSaved(page);
  await pickTheme(page, "Dark");
  await darkSaved;
  await expect(page.locator("html")).toHaveAttribute("data-theme", "dark");
  await expect(page.locator("body")).toHaveCSS(
    "background-color",
    "rgb(13, 17, 23)",
  );
  const box = page.getByRole("checkbox", { name: "Exported only" });
  const exportedOnlySaved = prefsPostSaved(page);
  await box.check();
  await exportedOnlySaved;
  await expect(page.locator("main")).not.toContainText("helper");
  await settle(page);
  await a.stop();

  // A new server, same state dir (the xdg fixture): a fresh port and
  // token, so this is really reading ui.json back, not the same page.
  const b = await startServer({ root: docsProject.root });
  await page.goto(b.base + "docs/tree/Shapes");
  await expect(page.locator("html")).toHaveAttribute("data-theme", "dark");
  await expect(page.locator("body")).toHaveCSS(
    "background-color",
    "rgb(13, 17, 23)",
  );
  await expect(
    page.getByRole("checkbox", { name: "Exported only" }),
  ).toBeChecked();
  await expect(page.locator("main")).not.toContainText("helper");
});

test("config default: Light wins over it, and survives a restart", async ({
  page,
  startServer,
  docsProject,
  xdg,
}) => {
  await writeConfig(xdg.configHome, '[ui]\ntheme = "dark"\n');
  const a = await startServer({ root: docsProject.root });
  await page.goto(a.base);
  await expect(page.locator("html")).toHaveAttribute("data-theme", "dark");
  const lightSaved = prefsPostSaved(page);
  await pickTheme(page, "Light");
  await lightSaved;
  await expect(page.locator("html")).toHaveAttribute("data-theme", "light");
  await settle(page);
  await a.stop();

  const b = await startServer({ root: docsProject.root });
  await page.goto(b.base);
  await expect(page.locator("html")).toHaveAttribute("data-theme", "light");
});

test("diff follows focus: config off; a click wins and survives a restart", async ({
  page,
  startServer,
  semanticProject,
  xdg,
}) => {
  await writeConfig(xdg.configHome, "[ui]\ndiff-follows-focus = false\n");
  const opts = { root: semanticProject.root, diff: "HEAD~1..HEAD" };
  const box = page.getByRole("checkbox", { name: "Diff follows focus" });
  const a = await startServer(opts);
  await a.waitForLog(/indexing: done/, 20_000);
  await page.goto(a.base + "changes");
  await expect(box).not.toBeChecked();
  const saved = prefsPostSaved(page);
  await box.check();
  await saved;
  await expect(box).toBeChecked();
  await settle(page);
  await a.stop();

  const b = await startServer(opts);
  await b.waitForLog(/indexing: done/, 20_000);
  await page.goto(b.base + "changes");
  await expect(box).toBeChecked();
  const prefs: unknown = await page.evaluate(() =>
    fetch("api/prefs").then((r) => r.json()),
  );
  expect(prefs).toMatchObject({ diffFollowsFocus: true });
});

test("System follows the OS live, no override", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.emulateMedia({ colorScheme: "light" });
  await page.goto(server.base);
  await expectTheme(page, "System");
  await expect(page.locator("body")).toHaveCSS(
    "background-color",
    "rgb(255, 255, 255)",
  );
  await page.emulateMedia({ colorScheme: "dark" });
  await expect(page.locator("body")).toHaveCSS(
    "background-color",
    "rgb(13, 17, 23)",
  );
  await expect(page.locator("html")).not.toHaveAttribute("data-theme");
});

test("a good POST from the page saves right away, no restart needed", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base);
  const saved = prefsPostSaved(page);
  await pickTheme(page, "Dark");
  await saved;
  await expect(page.locator("html")).toHaveAttribute("data-theme", "dark");
  const prefs: unknown = await page.evaluate(() =>
    fetch("api/prefs").then((r) => r.json()),
  );
  expect(prefs).toMatchObject({ theme: "dark" });
  // No "couldn't save" status.
  await expect(page.locator(".prefs-status")).toHaveText("");
});

test("the theme menu is keyboard operable", async ({
  page,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base);
  await settings(page).focus();
  await page.keyboard.press("Enter");
  await expect(themeItem(page, "System")).toBeFocused();
  await page.keyboard.press("ArrowDown");
  await page.keyboard.press("ArrowDown");
  await expect(themeItem(page, "Dark")).toBeFocused();
  // Space checks it and the menu stays open.
  const darkSaved = prefsPostSaved(page);
  await page.keyboard.press(" ");
  await darkSaved;
  await expect(themeItem(page, "Dark")).toHaveAttribute("aria-checked", "true");
  await expect(page.locator("html")).toHaveAttribute("data-theme", "dark");
  // Enter checks it and closes the menu, focus back on ⋯.
  await page.keyboard.press("ArrowUp");
  const lightSaved = prefsPostSaved(page);
  await page.keyboard.press("Enter");
  await lightSaved;
  await expect(page.getByRole("menu")).toBeHidden();
  await expect(settings(page)).toBeFocused();
  await expect(page.locator("html")).toHaveAttribute("data-theme", "light");
  await expectTheme(page, "Light");
});

test("a POST with a foreign Origin: 403, nothing written", async ({
  request,
  startServer,
  docsProject,
}) => {
  const server = await startServer({ root: docsProject.root });
  const res = await request.post(server.base + "api/prefs", {
    headers: {
      Origin: "http://evil.example",
      "Content-Type": "application/json",
    },
    data: { theme: "dark" },
  });
  expect(res.status()).toBe(403);
  const prefs: unknown = await (
    await request.get(server.base + "api/prefs")
  ).json();
  expect(prefs).toMatchObject({ theme: "system" });
});

test("bad config.toml: a warning, the page still works", async ({
  page,
  startServer,
  docsProject,
  xdg,
}) => {
  await writeConfig(xdg.configHome, "not valid toml ===\n[ui\n");
  const server = await startServer({ root: docsProject.root });
  await page.goto(server.base + "docs/tree/Shapes");
  await expect(page.locator("section.decl").first()).toBeVisible();
  // Built-in defaults, since the bad file is ignored (D-199).
  await expectTheme(page, "System");
  await expect(
    page.getByRole("checkbox", { name: "Exported only" }),
  ).not.toBeChecked();
  expect(
    server.log.some((l) => /config\.toml:\d+:\d+:/.test(l)),
    server.log.join("\n"),
  ).toBe(true);
});

for (const [button, bg] of [
  ["Dark", "rgb(13, 17, 23)"],
  ["Light", "rgb(255, 255, 255)"],
] as const) {
  test(`axe: theme forced to ${button} under the opposite OS`, async ({
    page,
    startServer,
    docsProject,
  }) => {
    const server = await startServer({ root: docsProject.root });
    await page.emulateMedia({
      colorScheme: button === "Dark" ? "light" : "dark",
    });
    await page.goto(server.base + "docs/tree/Shapes");
    await pickTheme(page, button);
    await expect(page.locator("body")).toHaveCSS("background-color", bg);
    await expect(page.locator("section.decl").first()).toBeVisible();
    await axe(page, `theme forced to ${button}`);
  });
}
