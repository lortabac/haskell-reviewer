import { defineConfig, devices } from "@playwright/test";

// End-to-end tests against the real binary. Run with `make e2e`: it
// builds the binary and sets HASKELL_REVIEWER_EXE. Each test starts its
// own server (e2e/support/fixtures.ts), so there is no webServer and no
// baseURL.
const ci = process.env.CI !== undefined && process.env.CI !== "";

// What can only go wrong in a given engine's own code: fonts and text
// metrics (the layout specs), focus and selection (keys, links, hover,
// cursor), the clipboard (copy, diffCopy), tab order and axe. Those run
// on all three engines; everything else (the wire, the diff model, the
// notes, our own components) runs once, on chromium. D-374. Bare file
// names: e2e/ is flat, and testMatch is relative to testDir.
const engineOnly = [
  "a11y.spec.ts",
  "changesAffected.spec.ts",
  "changesHeads.spec.ts",
  "changesKeys.spec.ts",
  "changesView.spec.ts",
  "codeFill.spec.ts",
  "copy.spec.ts",
  "cursorLine.spec.ts",
  "diff.spec.ts",
  "diffCopy.spec.ts",
  "diffLayout.spec.ts",
  "docsChanges.spec.ts",
  "firstLine.spec.ts",
  "headerLayout.spec.ts",
  "headerLook.spec.ts",
  "hover.spec.ts",
  "instanceKeys.spec.ts",
  "keys.spec.ts",
  "links.spec.ts",
  "outline.spec.ts",
  "search.spec.ts",
  "sidebarWidth.spec.ts",
  "source.spec.ts",
  "sourceMarks.spec.ts",
  "toolbarLayout.spec.ts",
];

export default defineConfig({
  testDir: "e2e",
  fullyParallel: true,
  forbidOnly: ci,
  retries: ci ? 1 : 0,
  workers: ci ? 2 : undefined,
  // "github" shows flaky tests (passed on retry) as annotations.
  reporter: ci ? [["list"], ["github"], ["html", { open: "never" }]] : "list",
  outputDir: "test-results",
  use: {
    trace: "retain-on-failure",
  },
  projects: [
    { name: "chromium", use: { ...devices["Desktop Chrome"] } },
    {
      name: "firefox",
      use: { ...devices["Desktop Firefox"] },
      testMatch: engineOnly,
    },
    {
      name: "webkit",
      use: { ...devices["Desktop Safari"] },
      testMatch: engineOnly,
    },
  ],
});
