// Other changes in file tree order (SPEC §4.1), like Home's list. A
// rename's base path counts as its head path. Settings lines have no
// path: they go last. Pure.
import type { OtherChange } from "../api/changes";
import { sortTreeBy } from "../files/tree";

// The path an item is listed by, if it has one.
export function otherPath(o: OtherChange): string | undefined {
  switch (o.kind) {
    case "file":
      return o.path;
    case "outside":
    case "too-slow":
      return o.headPath;
    case "not-parsed":
      return o.headPath ?? o.basePath ?? undefined;
    case "settings":
      return undefined;
  }
}

// heads: a rename's base path -> its head path (diff-files, when it is
// loaded).
export function sortOthers(
  others: readonly OtherChange[],
  heads?: ReadonlyMap<string, string>,
): OtherChange[] {
  const withPath: OtherChange[] = [];
  const rest: OtherChange[] = [];
  for (const o of others) {
    (otherPath(o) === undefined ? rest : withPath).push(o);
  }
  const key = (o: OtherChange): string => {
    const p = otherPath(o) ?? "";
    return heads?.get(p) ?? p;
  };
  return [...sortTreeBy(withPath, key), ...rest];
}
