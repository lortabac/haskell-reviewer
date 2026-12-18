// File paths in URLs. Each segment is encoded on its own, so "/" stays a
// separator and "#", "?" and "%" in names stay part of the name.
//
// Every URL helper takes the side first, with no default (D-332): a
// link never changes side by accident.
import type { Side } from "../sides";

export function encodePath(path: string): string {
  return path.split("/").map(encodeURIComponent).join("/");
}

// The file view URL, relative to the token.
export function hrefFor(side: Side, path: string): string {
  return `/src/${side}/` + encodePath(path);
}

// The file view URL at a line, relative to the token.
export function lineHref(side: Side, path: string, line: number): string {
  return hrefFor(side, path) + "#L" + String(line);
}

// A Markdown file: it has a rendered view (as the server's
// isMarkdownPath).
export function isMarkdownPath(path: string): boolean {
  return /\.(md|markdown)$/i.test(path);
}

// A Haskell module file, which gets an outline: .hs, .lhs, .hsig,
// .lhsig (not .hs-boot: text only).
export function isHaskellPath(path: string): boolean {
  return /\.l?(hs|hsig)$/.test(path);
}

// The rendered view of a Markdown file, relative to the token.
export function mdHref(
  side: Side,
  path: string,
  fragment: string | null = null,
): string {
  return (
    `/md/${side}/` +
    encodePath(path) +
    (fragment === null ? "" : "#" + encodeURIComponent(fragment))
  );
}

// The Markdown API URL, relative to the token.
export function apiMarkdownUrl(side: Side, path: string): string {
  return `/api/markdown/${side}/` + encodePath(path);
}

// The file API URL, relative to the token.
export function apiFileUrl(side: Side, path: string): string {
  return `/api/file/${side}/` + encodePath(path);
}

// The source view API URL (highlighting, links), relative to the token.
export function apiSourceUrl(side: Side, path: string): string {
  return `/api/source/${side}/` + encodePath(path);
}

// The file list API URL, relative to the token.
export function apiFilesUrl(side: Side): string {
  return `/api/files/${side}`;
}

// The decoded segments of "/<token>/<prefix…>/<rest…>" after prefix.
// Undefined if the prefix doesn't match, there is no rest, or a
// segment is bad: empty, ".", "..", a "/" inside, or broken percent
// encoding.
export function segmentsAfter(
  pathname: string,
  prefix: string[],
): string[] | undefined {
  const [, , ...parts] = pathname.split("/");
  if (prefix.some((p, i) => parts[i] !== p)) return undefined;
  const rest = parts.slice(prefix.length);
  if (rest.length === 0) return undefined;
  const segments: string[] = [];
  for (const raw of rest) {
    let s: string;
    try {
      s = decodeURIComponent(raw);
    } catch {
      return undefined;
    }
    if (s === "" || s === "." || s === ".." || s.includes("/")) {
      return undefined;
    }
    segments.push(s);
  }
  return segments;
}

// The file path in a full pathname "/<token>/src/<side>/<path>".
// Undefined if it is not a file view URL on that side or the path is
// bad (segmentsAfter).
export function pathFromPathname(
  pathname: string,
  side: Side,
): string | undefined {
  return segmentsAfter(pathname, ["src", side])?.join("/");
}

// The file path in a full pathname "/<token>/md/<side>/<path>", as
// pathFromPathname.
export function mdPathFromPathname(
  pathname: string,
  side: Side,
): string | undefined {
  return segmentsAfter(pathname, ["md", side])?.join("/");
}

// The hash of marked lines: #L<n> or #L<n>-L<m>.
export function lineHash(from: number, to = from): string {
  return from === to ? `#L${from}` : `#L${from}-L${to}`;
}

// Lines to mark, from a hash like "#L3" or "#L3-L7". Undefined for
// anything else, line 0, or a range that goes backwards.
export function parseLineHash(
  hash: string,
): { from: number; to: number } | undefined {
  const m = /^#L([1-9]\d{0,8})(?:-L([1-9]\d{0,8}))?$/.exec(hash);
  if (m === null) return undefined;
  const from = Number(m[1]);
  const to = m[2] === undefined ? from : Number(m[2]);
  return to < from ? undefined : { from, to };
}

// base + rel, where base is the router base ("/<token>"). A base of "/"
// or "" gives rel as is, never "//src/...", which would be a host.
export function withBase(base: string | undefined, rel: string): string {
  return (base ?? "").replace(/\/+$/, "") + rel;
}
