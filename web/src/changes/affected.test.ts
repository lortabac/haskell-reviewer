import { describe, expect, it } from "vitest";
import type { AffectedUse, AffectedUser } from "../api/affected";
import type { ChangeEntry } from "../api/changes";
import { groupUsers, hasTargets, useText, whyText } from "./affected";
import { affectedCountText } from "./words";

const ref = {
  modules: ["M"],
  path: "src/M.hs",
  id: "val:f",
  kind: "value" as const,
  lines: [1, 2] as [number, number],
  code: null,
  marks: [],
};

const entry = (e: Partial<ChangeEntry>): ChangeEntry => ({
  change: "body",
  docsAlso: false,
  moved: false,
  renamed: false,
  link: null,
  base: ref,
  head: ref,
  ...e,
});

const user = (u: Partial<AffectedUser>): AffectedUser => ({
  side: "head",
  modules: ["Callers"],
  path: "src/Callers.hs",
  id: "val:u",
  kind: "value",
  lines: [3, 4],
  line: 4,
  guess: false,
  uses: [],
  ...u,
});

const use = (u: Partial<AffectedUse>): AffectedUse => ({
  id: "val:f",
  module: "M",
  why: "signature",
  entry: { module: "M", id: "val:f" },
  ...u,
});

const name = (r: string) => `${r}!`;

describe("Affected", () => {
  it("has targets: signature, removed, moved or renamed only", () => {
    expect(hasTargets([])).toBe(false);
    expect(
      hasTargets([
        entry({ change: "body" }),
        entry({ change: "added", base: null }),
        entry({ change: "docs" }),
        entry({ change: "formatting" }),
      ]),
    ).toBe(false);
    expect(hasTargets([entry({ change: "signature" })])).toBe(true);
    expect(hasTargets([entry({ change: "removed", head: null })])).toBe(true);
    expect(hasTargets([entry({ change: "body", moved: true })])).toBe(true);
    expect(
      hasTargets([entry({ change: "moved-or-renamed", renamed: true })]),
    ).toBe(true);
  });

  it("groups by module in rank order; head wins the module's side", () => {
    const rank = (r: string) => ({ B: 0, A: 1 })[r] ?? 9;
    const a1 = user({ modules: ["A"], side: "base", path: "a-base" });
    const a2 = user({ modules: ["A"], side: "head", path: "a-head" });
    const b = user({ modules: ["B"], side: "base", path: null });
    const c = user({ modules: ["C"] });
    const g = groupUsers([a1, b, a2, c], rank);
    const k = (u: AffectedUser) => JSON.stringify([u.side, u.modules[0], u.id]);
    expect(
      g.map((m) => [m.key, m.side, m.path, m.users.map((u) => u.key)]),
    ).toEqual([
      ["B", "base", null, [k(b)]],
      ["A", "head", "a-head", [k(a1), k(a2)]],
      ["C", "head", "src/Callers.hs", [k(c)]],
    ]);
    expect(g[1]?.users[1]).toEqual({ ...a2, key: k(a2) });
  });

  it("words: each why", () => {
    expect(useText(use({}), name)).toBe("f (signature changed)");
    expect(whyText(use({ why: "removed" }), name)).toBe("removed");
    expect(
      whyText(
        use({ why: "moved", entry: { module: "To", id: "val:f" } }),
        name,
      ),
    ).toBe("moved to To!");
    expect(
      whyText(
        use({ why: "renamed", entry: { module: "M", id: "val:g" } }),
        name,
      ),
    ).toBe("renamed to g");
    expect(
      whyText(
        use({ why: "renamed", entry: { module: "To", id: "type:G" } }),
        name,
      ),
    ).toBe("renamed to G, moved to To!");
    expect(useText(use({ id: "val:<+>" }), name)).toBe(
      "(<+>) (signature changed)",
    );
  });

  it("count words", () => {
    expect(affectedCountText(1, 1)).toBe("1 declaration uses a changed one.");
    expect(affectedCountText(12, 12)).toBe(
      "12 declarations use a changed one.",
    );
    expect(affectedCountText(1000, 1067)).toBe("Showing 1,000 of 1,067.");
  });
});
