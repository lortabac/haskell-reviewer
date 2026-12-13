// Instance ids: inst:<Class>:<Head> (SPEC §4.1). The class can carry a
// module (D-407): inst:Data.OpenApi.ToSchema:T, inst:Data.Comp.:<::f g.

// The characters of an operator, for a regex class.
const symbol = String.raw`!#$%&*+./<=>?@\\^|~:\p{S}-`;

// A module qualifier at the start of a name: "Data.Map." in
// "Data.Map.Map", "M." in "M.:+:".
const qualifier = new RegExp(
  String.raw`^(?:\p{Lu}[\p{L}\p{N}_']*\.)+(?=[\p{L}_${symbol}])`,
  "u",
);

// A run of operator characters at the start.
const symbolRun = new RegExp(`^[${symbol}]+`, "u");

// The name without its module: "Data.Map.Map" -> "Map".
export function unqualified(name: string): string {
  return name.replace(qualifier, "");
}

// The class (or family) and the head of an instance id. A symbolic
// class is its run of symbols up to the last ":" in it, after any
// module: "inst::<::f g" -> ":<:" and "f g", "inst:M.:<::f g" ->
// "M.:<:" and "f g".
export function splitInst(
  id: string,
): { cls: string; head: string } | undefined {
  if (!id.startsWith("inst:")) return undefined;
  const rest = id.slice("inst:".length);
  const q = qualifier.exec(rest)?.[0].length ?? 0;
  const sym = symbolRun.exec(rest.slice(q))?.[0];
  const c =
    sym !== undefined && sym.lastIndexOf(":") > 0
      ? q + sym.lastIndexOf(":")
      : rest.indexOf(":", q);
  if (c === -1) return { cls: rest, head: "" };
  return { cls: rest.slice(0, c), head: rest.slice(c + 1) };
}
