// GET api/changes/affected (D-393): the unchanged declarations that use
// a changed one, JSON. Shape: see Note [Affected answer] in
// HaskellReviewer.Server.Wire.Affected.
import { unitKinds, type UnitKind } from "./changes";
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

export const affectedSides = ["base", "head"] as const;

export type AffectedSide = (typeof affectedSides)[number];

export const whys = ["signature", "removed", "moved", "renamed"] as const;

export type Why = (typeof whys)[number];

// One changed name a user uses.
export interface AffectedUse {
  // The name used, on the user's side (a constructor for a nested name).
  id: string;
  module: string;
  why: Why;
  // The /changes entry, as its hash has it.
  entry: { module: string; id: string };
}

export interface AffectedUser {
  // Where it was found: head if both.
  side: AffectedSide;
  // Module refs on that side; more than one for a file in several
  // components.
  modules: string[];
  path: string | null;
  id: string;
  kind: UnitKind;
  lines: [number, number];
  // Its first use.
  line: number;
  // Every use was a guess.
  guess: boolean;
  uses: AffectedUse[];
}

export type Affected =
  | { generation: number; kind: "pending"; ready: number; total: number }
  | {
      generation: number;
      kind: "ready";
      // Still indexing, or a module read wasn't ready: ask again later.
      partial: boolean;
      // All users; users has the first 1000 at most.
      total: number;
      users: AffectedUser[];
    };

function decodeLines(value: unknown, path: string): [number, number] {
  if (!Array.isArray(value) || value.length !== 2) {
    throw new DecodeError(path, "[first, last]");
  }
  return [positive(value[0], `${path}[0]`), positive(value[1], `${path}[1]`)];
}

function decodeEntry(
  value: unknown,
  path: string,
): { module: string; id: string } {
  const o = object(value, path);
  return {
    module: field(o, "module", path, str),
    id: field(o, "id", path, str),
  };
}

function decodeUse(value: unknown, path: string): AffectedUse {
  const o = object(value, path);
  return {
    id: field(o, "id", path, str),
    module: field(o, "module", path, str),
    why: field(o, "why", path, oneOf(whys)),
    entry: field(o, "entry", path, decodeEntry),
  };
}

function decodeUser(value: unknown, path: string): AffectedUser {
  const o = object(value, path);
  const user = {
    side: field(o, "side", path, oneOf(affectedSides)),
    modules: field(o, "modules", path, array(str)),
    path: field(o, "path", path, nullable(str)),
    id: field(o, "id", path, str),
    kind: field(o, "kind", path, oneOf(unitKinds)),
    lines: field(o, "lines", path, decodeLines),
    line: field(o, "line", path, positive),
    guess: field(o, "guess", path, bool),
    uses: field(o, "uses", path, array(decodeUse)),
  };
  if (user.modules.length === 0) {
    throw new DecodeError(`${path}.modules`, "at least one module");
  }
  if (user.uses.length === 0) {
    throw new DecodeError(`${path}.uses`, "at least one use");
  }
  return user;
}

const answerKinds = ["pending", "ready"] as const;

export function decodeAffected(value: unknown): Affected {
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
    case "ready": {
      const a = {
        generation,
        kind,
        partial: field(o, "partial", path, bool),
        total: field(o, "total", path, nat),
        users: field(o, "users", path, array(decodeUser)),
      };
      if (a.users.length > a.total) {
        throw new DecodeError(path, "users.length <= total");
      }
      return a;
    }
  }
}

// The route, relative to the token.
export function affectedUrl(): string {
  return "/api/changes/affected";
}
