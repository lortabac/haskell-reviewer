// @vitest-environment node
// One code size, one chrome size (D-425): rem and em only, and the
// code and chrome rules use the tokens. Also the header gap token.
import { readdirSync, readFileSync } from "node:fs";
import { join } from "node:path";
import { expect, it } from "vitest";

const dir = import.meta.dirname;
const files = readdirSync(dir).filter((f) => f.endsWith(".css"));
const all = new Map(
  files.map((f) => [
    f,
    readFileSync(join(dir, f), "utf-8").replace(/\/\*[^]*?\*\//g, ""),
  ]),
);
const text = [...all.values()].join("\n");

// The body of the first rule whose selector list has `sel`.
function rule(sel: string): string {
  for (const css of all.values()) {
    const re = /([^{}]+)\{([^{}]*)\}/g;
    for (const m of css.matchAll(re)) {
      const sels = m[1]!.split(",").map((s) => s.trim());
      if (sels.includes(sel) && /font-size/.test(m[2]!)) return m[2]!;
    }
  }
  return "";
}

it("no font-size in px", () => {
  expect(text).not.toMatch(/font-size:\s*[\d.]+px/);
});

it("no 0.85rem or 0.85em is left", () => {
  expect(text).not.toMatch(/font-size:\s*0\.85(rem|em)/);
});

it.each([
  ".code-wrap",
  ".sig",
  ".code",
  ".src",
  ".dd-table",
  ".refs-snippet",
  ".doc pre",
  ".change-glyph",
  ".change-elide",
  ".refs-line",
  ".decl-shared code",
  ".search-results a.search-hit",
])("%s is the code size", (sel) => {
  expect(rule(sel)).toMatch(/font-size:\s*var\(--code-size\)/);
});

it.each([
  ".frame-header",
  ".frame-sidebar",
  ".docs-toolbar",
  ".file-steps",
  ".rev-text",
  ".menu-group-label",
  ".decl-badges",
  ".tree-marker",
])("%s is the chrome size", (sel) => {
  expect(rule(sel)).toMatch(/font-size:\s*var\(--ui-size\)/);
});

// One header gap for items, view groups and end controls (D-425).
it("the header gap is one token", () => {
  const css = all.get("header.css")!;
  expect(css).toMatch(/\.frame-header \{[^}]*--header-gap: 0\.625rem;/);
  for (const sel of [
    ".frame-header",
    ".header-end",
    ".header-controls",
    ".view-switch",
  ]) {
    const re = new RegExp(
      `(^|\\n)${sel.replace(".", "\\.")} \\{[^}]*gap: var\\(--header-gap\\)`,
    );
    expect(css, sel).toMatch(re);
  }
});
