// The api/changes answer of fixtures/repos/<name>.api.json (written by
// the Haskell tests): one JSON value per line, "-- entries", "--
// notices" and "-- others" before each list.
import { readFileSync } from "node:fs";
import { join } from "node:path";

export function changesFixture(name: string): Record<string, unknown> {
  const text = readFileSync(
    join(import.meta.dirname, `../../fixtures/repos/${name}.api.json`),
    "utf-8",
  );
  const lines = text.split("\n").filter((l) => l !== "");
  const out = JSON.parse(lines[0] ?? "{}") as Record<string, unknown>;
  let list: unknown[] | undefined;
  for (const l of lines.slice(1)) {
    const m = /^-- (\w+)$/.exec(l);
    if (m !== null) {
      list = [];
      out[m[1] ?? ""] = list;
    } else list?.push(JSON.parse(l));
  }
  return out;
}
