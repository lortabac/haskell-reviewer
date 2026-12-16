// Keys of the disclosure groups in the module tree.
// JSON, since paths and component names can hold ":".
export const packageKey = (cabalFile: string): string =>
  JSON.stringify(["p", cabalFile]);
export const componentKey = (cabalFile: string, comp: string): string =>
  JSON.stringify(["c", cabalFile, comp]);
export const otherKey = "other";
// A group of modules under a name prefix (D-416): "Core" in lib.
export const prefixKey = (
  cabalFile: string,
  comp: string,
  prefix: string,
): string => JSON.stringify(["n", cabalFile, comp, prefix]);
