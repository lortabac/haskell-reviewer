// The module tree in the sidebar, the project notices and the file
// banners: on the main fixture (an implicit package) and on a cabal
// project.
import type { Locator, Page } from "@playwright/test";
import { expect, showFiles, sidebar, tabKey, test } from "./support/fixtures";
import { expectNoAxeViolations as axe, themes } from "./support/a11y";
import {
  dotsChain,
  dotsLong,
  makeDotsProject,
  type Project,
} from "./support/project";
import { settle } from "./support/settle";
import { widen } from "./support/wideFont";

const texts = {
  implicit:
    "No cabal.project or .cabal file: ROOT is read as one implicit package, with module names from file paths (GHC2021).",
  hpack:
    "Hpack isn't supported: package.yaml without a .cabal file in hp. Run hpack and commit the .cabal file; until then it's a plain directory.",
  generated: "Generated from this file by alex: shown as text, not indexed.",
  preprocessed: "Preprocessed by hspec-discover: shown as text, not indexed.",
};

function toggle(page: Page, name: "Modules" | "Files"): Locator {
  return sidebar(page).getByRole("button", { name, exact: true });
}

function group(page: Page, name: string): Locator {
  return sidebar(page).getByRole("button", { name, exact: true });
}

function link(page: Page, name: string): Locator {
  return sidebar(page).getByRole("link", { name, exact: true });
}

// Opens the groups, in order, and waits for each.
async function open(page: Page, ...names: string[]): Promise<void> {
  for (const name of names) {
    const b = group(page, name);
    await b.click();
    await expect(b).toHaveAttribute("aria-expanded", "true");
  }
}

test.describe("implicit package", () => {
  test("Modules by default, the notice, open a module", async ({
    page,
    server,
  }) => {
    await page.goto(server.base);
    await expect(toggle(page, "Modules")).toHaveAttribute(
      "aria-pressed",
      "true",
    );
    await expect(toggle(page, "Files")).toHaveAttribute(
      "aria-pressed",
      "false",
    );
    await expect(page.locator("main .project-notice")).toHaveText([
      texts.implicit,
    ]);
    await open(page, "Implicit package");
    for (const path of [
      "src/Data/Deep/Nested/Mod.hs",
      "src/Main.hs",
      "xss/Evil.hs",
    ]) {
      await expect(link(page, path)).toBeVisible();
    }
    // Non-Haskell files are in the file tree only.
    await expect(link(page, "README.md")).toHaveCount(0);

    // Modules open the docs view.
    await link(page, "src/Main.hs").click();
    await expect(page).toHaveURL(server.base + "docs/tree/Main");
    await expect(page.locator("main h1")).toHaveText("Main");
    await expect(link(page, "src/Main.hs")).toHaveAttribute(
      "aria-current",
      "page",
    );
    // A plain module: no banner.
    await expect(page.locator(".docs-banner")).toHaveCount(0);
  });

  test("deep link opens the group", async ({ page, server }) => {
    await page.goto(server.base + "src/tree/xss/Evil.hs");
    await expect(group(page, "Implicit package")).toHaveAttribute(
      "aria-expanded",
      "true",
    );
    await expect(link(page, "xss/Evil.hs")).toHaveAttribute(
      "aria-current",
      "page",
    );
  });

  test("toggle by keyboard; the pick survives navigation", async ({
    page,
    server,
    browserName,
  }) => {
    const tab = tabKey(browserName);
    const back = tab.replace("Tab", "Shift+Tab");
    await page.goto(server.base);
    await expect(group(page, "Implicit package")).toBeVisible();
    // The ⋯ button is the header's last stop, right before the
    // sidebar in tab order: focus it, then one more Tab reaches the
    // toggle, with no header-content Tab count to keep in sync (C7).
    await page.getByRole("button", { name: "Settings" }).focus();
    await page.keyboard.press(tab);
    await expect(toggle(page, "Modules")).toBeFocused();
    await page.keyboard.press(tab);
    await expect(toggle(page, "Files")).toBeFocused();
    await page.keyboard.press(" ");
    await expect(toggle(page, "Files")).toHaveAttribute("aria-pressed", "true");
    await expect(group(page, "Implicit package")).toBeHidden();
    await expect(link(page, "README.md")).toBeVisible();
    await page.keyboard.press(back);
    await expect(toggle(page, "Modules")).toBeFocused();
    await page.keyboard.press("Enter");
    await expect(toggle(page, "Modules")).toHaveAttribute(
      "aria-pressed",
      "true",
    );
    await expect(link(page, "README.md")).toBeHidden();

    await showFiles(page);
    await link(page, "README.md").click();
    await expect(page.locator("main h1")).toHaveText("README.md");
    await expect(toggle(page, "Files")).toHaveAttribute("aria-pressed", "true");
  });
});

test.describe("cabal project", () => {
  test("packages, components, modules, markers", async ({
    page,
    startServer,
    cabalProject,
  }) => {
    const server = await startServer({ root: cabalProject.root });
    await page.goto(server.base);
    await expect(toggle(page, "Modules")).toHaveAttribute(
      "aria-pressed",
      "true",
    );
    await expect(page.locator("main .project-notice")).toHaveText([
      texts.hpack,
    ]);
    const warnings = page.locator("main details");
    await expect(warnings.locator("summary")).toHaveText("1 project warning");

    const top = sidebar(page).locator(".module-tree > li > :first-child");
    await expect(top).toHaveText([
      "pkg 0.1.0",
      "bad/bad.cabal broken",
      "Other files",
    ]);
    await expect(link(page, "bad/bad.cabal broken")).toHaveAttribute(
      "href",
      /\/src\/tree\/bad\/bad\.cabal$/,
    );
    await expect(sidebar(page).locator(".tree-problem")).toContainText(
      "can't parse: bad/bad.cabal",
    );

    await open(page, "pkg 0.1.0");
    for (const name of ["lib", "exe:app", "test:spec"]) {
      await expect(group(page, name)).toBeVisible();
    }
    await expect(group(page, "bench:slow not buildable")).toBeVisible();

    await open(page, "lib");
    await expect(link(page, "Foo")).toBeVisible();
    await expect(link(page, "Sig signature")).toBeVisible();
    // Generated: the docs page too, it says why it's text only.
    await expect(link(page, "Lexer generated (alex)")).toHaveAttribute(
      "href",
      /\/docs\/tree\/Lexer$/,
    );
    const paths = sidebar(page).locator(".tree-entry");
    await expect(paths).toHaveText(["Paths_pkg listed, no source (autogen)"]);
    await expect(paths.locator("a")).toHaveCount(0);

    await open(page, "test:spec");
    await expect(
      link(page, "Main preprocessed (hspec-discover)"),
    ).toBeVisible();
    await open(page, "Other files");
    await expect(link(page, "scripts/Tool.hs")).toBeVisible();
  });

  test("file banners", async ({ page, startServer, cabalProject }) => {
    const server = await startServer({ root: cabalProject.root });
    const cases: [string, string | null][] = [
      ["pkg/src/Lexer.x", texts.generated],
      ["pkg/test/Spec.hs", texts.preprocessed],
      ["pkg/src/Foo.hs", null],
    ];
    for (const [path, text] of cases) {
      await page.goto(server.base + "src/tree/" + path);
      await expect(page.locator("main .code-view")).toBeVisible();
      // Wait for the tree, so a missing banner means no banner.
      await expect(
        sidebar(page).locator('.module-tree [aria-current="page"]'),
      ).toBeVisible();
      if (text === null) {
        await expect(page.locator(".file-banner")).toHaveCount(0);
      } else {
        await expect(page.locator("main .copy-host + .file-banner")).toHaveText(
          text,
        );
      }
    }
  });
});

// D-416: modules by the dots of their names.
test.describe("module tree by name", () => {
  let dots: Project;
  test.beforeAll(async () => {
    dots = await makeDotsProject();
  });
  test.afterAll(async () => {
    await dots.remove();
  });

  // Opens every closed group of the module tree.
  async function openAll(page: Page): Promise<void> {
    const closed = sidebar(page).locator(
      '.module-tree [aria-expanded="false"]',
    );
    while ((await closed.count()) > 0) {
      // A handle: the locator would move on to the next closed one.
      const b = await closed.first().elementHandle();
      await b?.click();
      await expect.poll(() => b?.getAttribute("aria-expanded")).toBe("true");
    }
  }

  test("rows: last part, one line each, wide font too; tip when cut", async ({
    page,
    startServer,
  }) => {
    const server = await startServer({ root: dots.root, diff: "HEAD~1..HEAD" });
    await page.goto(server.base + "docs/head/Top.App");
    await expect(page.locator("main h1")).toHaveText("Top.App");
    await settle(page);
    // The path to the current module is open; Top is on the
    // component row.
    await expect(group(page, "lib · Top")).toHaveAttribute(
      "aria-expanded",
      "true",
    );
    await expect(link(page, "Top.App")).toHaveAttribute("aria-current", "page");
    // Closed, with changes inside: the dot, and its words.
    const twisty = sidebar(page).getByRole("button", {
      name: "Modules under Top.Core, changes inside",
    });
    await expect(twisty).toHaveAttribute("aria-expanded", "false");
    await expect(sidebar(page).locator(".tree-ghost")).toHaveCount(1);
    await widen(page, ".frame-sidebar");
    await openAll(page);
    await expect(link(page, `${dotsLong} modified`)).toBeVisible();
    await expect(link(page, dotsChain)).toBeVisible();
    // No row wraps: each is as tall as the shortest of its kind.
    const heights = await sidebar(page)
      .locator(".module-tree")
      .evaluate((tree) => {
        const h = (sel: string) =>
          [...tree.querySelectorAll(sel)].map(
            (el) => el.getBoundingClientRect().height,
          );
        return { folders: h(".tree-folder"), rows: h(".tree-row") };
      });
    for (const hs of [heights.folders, heights.rows]) {
      expect(hs.length).toBeGreaterThan(1);
      const one = Math.min(...hs);
      for (const x of hs) expect(x).toBeLessThanOrEqual(one + 1);
    }
    // The long ones are cut; the tip has the full name.
    const long = link(page, `${dotsLong} modified`);
    expect(
      await long
        .locator(".tree-label")
        .evaluate((el) => el.scrollWidth > el.clientWidth),
    ).toBe(true);
    await long.hover();
    await expect(long).toHaveAttribute("data-tip", dotsLong);
    // Copy gives the full name.
    await expect(link(page, dotsChain)).toHaveAttribute("data-copy", dotsChain);
  });

  for (const t of themes) {
    test(`axe, a module with modules under it open, ${t.scheme}`, async ({
      page,
      startServer,
    }) => {
      await page.emulateMedia({ colorScheme: t.scheme });
      const server = await startServer({
        root: dots.root,
        diff: "HEAD~1..HEAD",
      });
      await page.goto(server.base + "docs/head/Top.Core.Lex");
      await expect(page.locator("main h1")).toHaveText("Top.Core.Lex");
      await settle(page);
      await expect(
        sidebar(page).getByRole("button", { name: "Modules under Top.Core" }),
      ).toHaveAttribute("aria-expanded", "true");
      await expect(link(page, "Top.Core.Lex modified")).toHaveAttribute(
        "aria-current",
        "page",
      );
      await axe(page, "module tree by name");
    });
  }
});

for (const scheme of ["light", "dark"] as const) {
  test(`axe, ${scheme} theme`, async ({
    page,
    server,
    startServer,
    cabalProject,
  }, testInfo) => {
    testInfo.setTimeout(60_000);
    await page.emulateMedia({ colorScheme: scheme });

    await page.goto(server.base);
    await open(page, "Implicit package");
    await axe(page, "implicit, open");

    const cabal = await startServer({ root: cabalProject.root });
    await page.goto(cabal.base + "src/tree/pkg/src/Lexer.x");
    await expect(page.locator(".file-banner")).toHaveText(texts.generated);
    // The deep link opened pkg and lib.
    await expect(link(page, "Foo")).toBeVisible();
    await open(page, "exe:app", "test:spec", "bench:slow not buildable");
    await open(page, "Other files");
    await page.locator("main details summary").click();
    await expect(page.locator("main details li")).toBeVisible();
    await axe(page, "cabal, generated file, groups and warnings open");

    await showFiles(page);
    await axe(page, "Files view");
  });
}
