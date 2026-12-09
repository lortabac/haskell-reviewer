// Affected (not modified) on the Changes view (D-393): the users from
// api/changes/affected, grouped by module, and their words. Pure.
import type { AffectedSide, AffectedUse, AffectedUser } from "../api/affected";
import type { ChangeEntry } from "../api/changes";
import { idName } from "./entries";
import { affectedTexts, movedTo, renamedTo } from "./words";

// Only these entries can have users (D-393). None: no section (Q9).
export function hasTargets(entries: readonly ChangeEntry[]): boolean {
  return entries.some(
    (e) =>
      e.change === "signature" ||
      e.change === "removed" ||
      e.moved ||
      e.renamed,
  );
}

// A user with its key on the page: side, first module ref and id.
export type ShownUser = AffectedUser & { key: string };

export interface UserModule {
  // The users' first module ref; also its key on the page.
  key: string;
  ref: string;
  // Head if any user is on head: its docs link goes there.
  side: AffectedSide;
  path: string | null;
  users: ShownUser[];
}

function byText(a: string, b: string): number {
  return a < b ? -1 : a > b ? 1 : 0;
}

// By module, in sidebar order (moduleRank); users keep the answer's
// order. A module's base and head users go together.
export function groupUsers(
  users: readonly AffectedUser[],
  rank: (ref: string) => number,
): UserModule[] {
  const by = new Map<string, UserModule>();
  for (const u of users) {
    const ref = u.modules[0] ?? "";
    let m = by.get(ref);
    if (m === undefined) {
      m = { key: ref, ref, side: u.side, path: u.path, users: [] };
      by.set(ref, m);
    }
    if (u.side === "head" && m.side === "base") {
      m.side = "head";
      m.path = u.path;
    }
    m.users.push({ ...u, key: JSON.stringify([u.side, ref, u.id]) });
  }
  return [...by.values()].sort(
    (a, b) => rank(a.ref) - rank(b.ref) || byText(a.ref, b.ref),
  );
}

// What happened to a used name: "signature changed", "removed",
// "renamed to newName", "moved to MoveTo". moduleName: a head module
// ref's name.
export function whyText(
  use: AffectedUse,
  moduleName: (ref: string) => string,
): string {
  switch (use.why) {
    case "signature":
      return affectedTexts.signature;
    case "removed":
      return affectedTexts.removed;
    case "moved":
      return movedTo(moduleName(use.entry.module));
    case "renamed": {
      const to = renamedTo(idName(use.entry.id));
      return use.entry.module === use.module
        ? to
        : `${to}, ${movedTo(moduleName(use.entry.module))}`;
    }
  }
}

// "sigF (signature changed)": one use's link text.
export function useText(
  use: AffectedUse,
  moduleName: (ref: string) => string,
): string {
  return `${idName(use.id)} (${whyText(use, moduleName)})`;
}
