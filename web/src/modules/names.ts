// Module names as the sidebar sorts and groups them (D-416). Pure.
import { compareCodePoints } from "../files/tree";

const dot = ".".charCodeAt(0);

// Part by part (split on "."), each in code point order; a name before
// the names under it: A.B, A.B.C, A.B'. The same as comparing code
// points with "." below every other character, so no split.
export function compareModuleNames(a: string, b: string): number {
  if (a === b) return 0;
  const n = Math.min(a.length, b.length);
  for (let i = 0; i < n; i++) {
    const ca = a.charCodeAt(i);
    const cb = b.charCodeAt(i);
    if (ca === cb) continue;
    if (ca === dot) return -1;
    if (cb === dot) return 1;
    return compareCodePoints(a.charAt(i), b.charAt(i));
  }
  return a.length - b.length;
}

// The groups a name is under: A.B.C -> A, A.B.
export function namePrefixes(name: string): string[] {
  const out: string[] = [];
  for (let i = name.indexOf("."); i >= 0; i = name.indexOf(".", i + 1)) {
    out.push(name.slice(0, i));
  }
  return out;
}
