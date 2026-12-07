// The Changes view (GET api/changes), CBOR. Shape: see Note [Changes
// view] in HaskellReviewer.Server.Wire.Changes.
import { decodeCode, type TokenClass } from "./code";
import {
  array,
  bool,
  DecodeError,
  field,
  nat,
  nullable,
  object,
  oneOf,
  positive,
  str,
} from "./decode";
import { statuses as fileStatuses, type FileStatus } from "./diffFiles";

export const entryChanges = [
  "added",
  "removed",
  "signature",
  "body",
  "docs",
  "formatting",
  "moved-or-renamed",
] as const;

export type EntryChange = (typeof entryChanges)[number];

export const unitKinds = [
  "type",
  "class",
  "method",
  "faminst",
  "instance",
  "patsyn",
  "value",
] as const;

export type UnitKind = (typeof unitKinds)[number];

export const linkKinds = ["by-key", "inferred", "follows"] as const;

export const noticeKinds = [
  "shared-keys",
  "renames-skipped",
  "module-moved",
] as const;

export const otherKinds = [
  "not-parsed",
  "outside",
  "too-slow",
  "settings",
  "file",
] as const;

export const notParsedOn = ["base", "head", "both"] as const;

export const areas = [
  "file-pragmas",
  "header",
  "export-list",
  "imports",
  "splice",
  "other",
  "no-token",
] as const;

export type Area = (typeof areas)[number];

export const sideNames = ["base", "head"] as const;

// A head token: no links on this page.
export type HeadToken = [TokenClass, string];

// A declaration on one side.
export interface DeclRef {
  // Module refs; more than one for a file in several components.
  modules: string[];
  path: string;
  id: string;
  kind: UnitKind;
  // First and last line, docs included.
  lines: [number, number];
  // The head, for the entry's main side and both sides of a signature
  // change; else null. Empty for a value with no signature.
  code: HeadToken[] | null;
  // Indexes in code of the tokens that differ.
  marks: number[];
}

// A declaration named by module and id.
export interface DeclName {
  module: string;
  id: string;
}

export type EntryLink =
  | { kind: "by-key" }
  // 0 to 100.
  | { kind: "inferred"; score: number }
  | { kind: "follows"; renames: { base: DeclName; head: DeclName }[] };

export interface ChangeEntry {
  change: EntryChange;
  // Only with signature or body.
  docsAlso: boolean;
  moved: boolean;
  renamed: boolean;
  // null for added and removed.
  link: EntryLink | null;
  base: DeclRef | null;
  head: DeclRef | null;
}

export type ChangesNotice =
  | {
      kind: "shared-keys";
      module: string;
      id: string;
      base: number;
      head: number;
    }
  | { kind: "renames-skipped"; unitKind: UnitKind; base: number; head: number }
  | {
      kind: "module-moved";
      base: string;
      head: string;
      entries: ChangeEntry[];
    };

export interface AreaChange {
  area: Area;
  side: (typeof sideNames)[number];
  line: number;
}

export type OtherChange =
  | {
      kind: "not-parsed";
      module: string;
      on: (typeof notParsedOn)[number];
      basePath: string | null;
      headPath: string | null;
    }
  | {
      kind: "outside";
      module: string;
      basePath: string;
      headPath: string;
      areas: AreaChange[];
    }
  | { kind: "too-slow"; module: string; basePath: string; headPath: string }
  // package and component null: loose modules.
  | {
      kind: "settings";
      package: string | null;
      component: string | null;
      count: number;
    }
  // path: the head path, the base path for removed.
  | { kind: "file"; status: FileStatus; path: string; oldPath: string | null };

export type Changes =
  | { generation: number; kind: "pending"; ready: number; total: number }
  | {
      generation: number;
      kind: "ready";
      entries: ChangeEntry[];
      notices: ChangesNotice[];
      others: OtherChange[];
    };

function decodeHead(value: unknown, path: string): HeadToken[] {
  return decodeCode(value, path).map((t, i): HeadToken => {
    if (t.length !== 2) {
      throw new DecodeError(`${path}[${i}]`, "a token with no link");
    }
    return [t[0], t[1]];
  });
}

function decodeLines(value: unknown, path: string): [number, number] {
  if (!Array.isArray(value) || value.length !== 2) {
    throw new DecodeError(path, "[first, last]");
  }
  return [positive(value[0], `${path}[0]`), positive(value[1], `${path}[1]`)];
}

function decodeRef(value: unknown, path: string): DeclRef {
  const o = object(value, path);
  return {
    modules: field(o, "modules", path, array(str)),
    path: field(o, "path", path, str),
    id: field(o, "id", path, str),
    kind: field(o, "kind", path, oneOf(unitKinds)),
    lines: field(o, "lines", path, decodeLines),
    code: field(o, "code", path, nullable(decodeHead)),
    marks: field(o, "marks", path, array(nat)),
  };
}

function decodeName(value: unknown, path: string): DeclName {
  const o = object(value, path);
  return {
    module: field(o, "module", path, str),
    id: field(o, "id", path, str),
  };
}

function decodeRename(
  value: unknown,
  path: string,
): { base: DeclName; head: DeclName } {
  const o = object(value, path);
  return {
    base: field(o, "base", path, decodeName),
    head: field(o, "head", path, decodeName),
  };
}

function decodeLink(value: unknown, path: string): EntryLink {
  const o = object(value, path);
  const kind = field(o, "kind", path, oneOf(linkKinds));
  switch (kind) {
    case "by-key":
      return { kind };
    case "inferred": {
      const score = field(o, "score", path, nat);
      if (score > 100) throw new DecodeError(`${path}.score`, "0 to 100");
      return { kind, score };
    }
    case "follows":
      return { kind, renames: field(o, "renames", path, array(decodeRename)) };
  }
}

function decodeEntry(value: unknown, path: string): ChangeEntry {
  const o = object(value, path);
  return {
    change: field(o, "change", path, oneOf(entryChanges)),
    docsAlso: field(o, "docsAlso", path, bool),
    moved: field(o, "moved", path, bool),
    renamed: field(o, "renamed", path, bool),
    link: field(o, "link", path, nullable(decodeLink)),
    base: field(o, "base", path, nullable(decodeRef)),
    head: field(o, "head", path, nullable(decodeRef)),
  };
}

function decodeNotice(value: unknown, path: string): ChangesNotice {
  const o = object(value, path);
  const kind = field(o, "kind", path, oneOf(noticeKinds));
  switch (kind) {
    case "shared-keys":
      return {
        kind,
        module: field(o, "module", path, str),
        id: field(o, "id", path, str),
        base: field(o, "base", path, nat),
        head: field(o, "head", path, nat),
      };
    case "renames-skipped":
      return {
        kind,
        unitKind: field(o, "unitKind", path, oneOf(unitKinds)),
        base: field(o, "base", path, nat),
        head: field(o, "head", path, nat),
      };
    case "module-moved":
      return {
        kind,
        base: field(o, "base", path, str),
        head: field(o, "head", path, str),
        entries: field(o, "entries", path, array(decodeEntry)),
      };
  }
}

function decodeArea(value: unknown, path: string): AreaChange {
  const o = object(value, path);
  return {
    area: field(o, "area", path, oneOf(areas)),
    side: field(o, "side", path, oneOf(sideNames)),
    line: field(o, "line", path, positive),
  };
}

function decodeOther(value: unknown, path: string): OtherChange {
  const o = object(value, path);
  const kind = field(o, "kind", path, oneOf(otherKinds));
  switch (kind) {
    case "not-parsed":
      return {
        kind,
        module: field(o, "module", path, str),
        on: field(o, "on", path, oneOf(notParsedOn)),
        basePath: field(o, "basePath", path, nullable(str)),
        headPath: field(o, "headPath", path, nullable(str)),
      };
    case "outside":
      return {
        kind,
        module: field(o, "module", path, str),
        basePath: field(o, "basePath", path, str),
        headPath: field(o, "headPath", path, str),
        areas: field(o, "areas", path, array(decodeArea)),
      };
    case "too-slow":
      return {
        kind,
        module: field(o, "module", path, str),
        basePath: field(o, "basePath", path, str),
        headPath: field(o, "headPath", path, str),
      };
    case "settings":
      return {
        kind,
        package: field(o, "package", path, nullable(str)),
        component: field(o, "component", path, nullable(str)),
        count: field(o, "count", path, positive),
      };
    case "file":
      return {
        kind,
        status: field(o, "status", path, oneOf(fileStatuses)),
        path: field(o, "path", path, str),
        oldPath: field(o, "oldPath", path, nullable(str)),
      };
  }
}

const answerKinds = ["pending", "ready"] as const;

export function decodeChanges(value: unknown): Changes {
  const path = "$";
  const o = object(value, path);
  const generation = field(o, "generation", path, nat);
  const kind = field(o, "kind", path, oneOf(answerKinds));
  switch (kind) {
    case "pending":
      return {
        generation,
        kind,
        ready: field(o, "ready", path, nat),
        total: field(o, "total", path, nat),
      };
    case "ready":
      return {
        generation,
        kind,
        entries: field(o, "entries", path, array(decodeEntry)),
        notices: field(o, "notices", path, array(decodeNotice)),
        others: field(o, "others", path, array(decodeOther)),
      };
  }
}

// The Changes API URL, relative to the token.
export function changesUrl(): string {
  return "/api/changes";
}
