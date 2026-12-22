// The order of ] and [ (D-350): changed files in sidebar order. Pure.
import type { ChangedFile, DiffFiles } from "../api/diffFiles";
import type { FileMarks } from "../files/changes";
import { compareTreePaths, sortTreeBy, sortTreePaths } from "../files/tree";
import {
  type FileStep,
  lowerBound,
  type Place,
  stepIndex,
} from "../keys/fileSteps";
import { memoBy } from "../memo";
import { fileStepTexts } from "./words";

// The step from path in a list in file tree order.
export function stepPath(
  paths: readonly string[],
  path: string,
  dir: 1 | -1,
): number | undefined {
  return stepIndex(
    paths.length,
    (i) => compareTreePaths(paths[i] ?? "", path),
    dir,
  );
}

// The place of path in paths, or undefined if it is not there.
export function filePlace(
  paths: readonly string[],
  path: string,
): Place | undefined {
  const i = lowerBound(paths.length, (k) =>
    compareTreePaths(paths[k] ?? "", path),
  );
  return paths[i] === path ? { at: i + 1, total: paths.length } : undefined;
}

export interface DiffOrder {
  // The listed files in file tree order (SPEC §4.1): Home's list.
  files: readonly ChangedFile[];
  // Every listed file at its head path (base path if removed).
  paths: readonly string[];
  // A rename's base path -> its head path.
  heads: ReadonlyMap<string, string>;
}

// The diff view's order: what the sidebar shows on head, ghosts too.
// Made once per answer: a list can have 100k files.
export const diffOrder = memoBy((files: DiffFiles): DiffOrder => {
  const heads = new Map<string, string>();
  for (const f of files.files) {
    if (f.oldPath !== null) heads.set(f.oldPath, f.path);
  }
  const sorted = sortTreeBy(files.files, (f) => f.path);
  return { files: sorted, paths: sorted.map((f) => f.path), heads };
});

// The source view's order: this side's own marked files. No ghosts:
// they are on the other side (no silent side switch).
export const sourceOrder = memoBy((marks: FileMarks): readonly string[] =>
  sortTreePaths(marks.marks.keys()),
);

// ] or [ from path over paths (in tree order): the file there, or why
// not.
export function fileStep(
  paths: readonly string[],
  path: string,
  dir: 1 | -1,
  href: (path: string) => string,
): FileStep {
  if (paths.length === 0) return fileStepTexts.noFiles;
  const i = stepPath(paths, path, dir);
  const to = i === undefined ? undefined : paths[i];
  if (i === undefined || to === undefined) return fileStepTexts.noMoreFiles;
  return {
    href: href(to),
    words: `${to}, changed file ${i + 1} of ${paths.length}.`,
  };
}
