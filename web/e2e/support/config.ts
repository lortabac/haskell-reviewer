// Write config.toml in the test's config home (before the server starts).
import { mkdir, writeFile } from "node:fs/promises";
import { join } from "node:path";

export async function writeConfig(
  configHome: string,
  toml: string,
): Promise<void> {
  const dir = join(configHome, "haskell-reviewer");
  await mkdir(dir, { recursive: true });
  await writeFile(join(dir, "config.toml"), toml);
}

// The [ui] table that turns "diff follows focus" on (D-409).
export const followOn = "[ui]\ndiff-follows-focus = true\n";
