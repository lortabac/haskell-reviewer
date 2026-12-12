// The page's api/changes/decl answers (D-404): k back to an entry, or
// a diff shown again, doesn't fetch again. Keyed by generation and URL.
// Past max, the least recently used goes. An error or a pending answer
// isn't kept: the next try fetches again.
import { type DeclAnswer, decodeDeclAnswer } from "../api/changes";
import { getCbor, type Result } from "../api/client";
import type { FetchDecl } from "./DeclDiff";

export function createDeclCache(
  get: (url: string) => Promise<Result<DeclAnswer>> = (url) =>
    getCbor(url, decodeDeclAnswer),
  max = 300,
): FetchDecl {
  const kept = new Map<string, Promise<Result<DeclAnswer>>>();
  return (url, generation) => {
    const k = `${generation} ${url}`;
    const old = kept.get(k);
    if (old !== undefined) {
      kept.delete(k);
      kept.set(k, old);
      return old;
    }
    const p = get(url);
    kept.set(k, p);
    void p.then((r) => {
      const keep =
        r.kind === "ok" ? r.value.kind !== "pending" : r.kind !== "error";
      if (!keep && kept.get(k) === p) kept.delete(k);
    });
    for (const first of kept.keys()) {
      if (kept.size <= max) break;
      kept.delete(first);
    }
    return p;
  };
}
