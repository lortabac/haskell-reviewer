// The lines of Other changes as places to go (D-429): 3 lands on a
// file's line, j / k stop on each, 1 / 2 / 4 leave from it. Pure.
import type { OtherChange } from "../api/changes";
import { docsHref } from "../api/module";
import { diffHref } from "../diff/urls";
import { isMarkdownPath, mdHref, hrefFor, lineHref } from "../files/paths";
import type { MainSide } from "./entries";
import { otherPath } from "./otherOrder";
import type { Place } from "./uiState";

// data-key of its element. Never an entry's key (no space there first).
// One path can have two lines: a module that changed component is
// removed and added. Lines with the same key say the same.
export function otherKey(o: OtherChange): string {
  switch (o.kind) {
    case "settings":
      return ` settings ${o.package ?? ""}:${o.component ?? ""}`;
    case "file":
      return ` file ${o.status} ${o.path}`;
    case "not-parsed": {
      const has = `${o.basePath === null ? "" : "b"}${o.headPath === null ? "" : "h"}`;
      return ` not-parsed ${has} ${otherPath(o) ?? ""}`;
    }
    default:
      return ` ${o.kind} ${o.headPath}`;
  }
}

// /changes#file:<path>. An entry's hash has a bare "@", this one never.
const filePrefix = "#file:";

export function otherHash(o: OtherChange): string | undefined {
  const p = otherPath(o);
  return p === undefined ? undefined : filePrefix + encodeURIComponent(p);
}

export function parseOtherHash(hash: string): string | undefined {
  if (!hash.startsWith(filePrefix)) return undefined;
  try {
    return decodeURIComponent(hash.slice(filePrefix.length));
  } catch {
    return undefined;
  }
}

// Its path on a side. Undefined: not there.
function pathOn(o: OtherChange, side: MainSide): string | undefined {
  switch (o.kind) {
    case "file":
      if (side === "head") return o.status === "removed" ? undefined : o.path;
      return o.status === "added" ? undefined : (o.oldPath ?? o.path);
    case "settings":
      return undefined;
    default:
      return (side === "head" ? o.headPath : o.basePath) ?? undefined;
  }
}

// The file's line in Other changes, if it has one.
export function otherAt(
  others: readonly OtherChange[],
  side: MainSide,
  path: string,
): OtherChange | undefined {
  return others.find((o) => pathOn(o, side) === path);
}

// Where 1, 2 and 4 go from the line: the first changed area, else the
// file's top. Head, or base for a file only there. refAt: the module of
// a path (a file line has none of its own).
export function otherPlaces(
  o: OtherChange,
  refAt: (side: MainSide, path: string) => string | undefined,
): {
  docs?: Place;
  source?: Place;
  diff?: Place;
} {
  const shown = otherPath(o);
  if (shown === undefined) return {};
  const area = o.kind === "outside" ? o.areas[0] : undefined;
  const main = pathOn(o, "head") === undefined ? "base" : "head";
  const side = area?.side ?? main;
  const path = pathOn(o, side) ?? shown;
  const ref = "modules" in o ? o.modules[0] : refAt(main, path);
  const docs = isMarkdownPath(path)
    ? mdHref(side, path)
    : ref === undefined
      ? undefined
      : docsHref(main, ref);
  const jump = { codeJump: true };
  return {
    ...(docs === undefined ? {} : { docs: { href: docs } }),
    source:
      area === undefined
        ? { href: hrefFor(side, path) }
        : { href: lineHref(side, path, area.line), state: jump },
    diff:
      area === undefined
        ? { href: diffHref(shown) }
        : {
            href: diffHref(shown, { at: { side, line: area.line } }),
            state: jump,
          },
  };
}
