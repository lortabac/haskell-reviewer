import { createSignal } from "solid-js";
import { render } from "solid-js/web";
import { describe, expect, it } from "vitest";
import type { DeclRef, HeadToken } from "../api/changes";
import { type Links, LinksContext } from "../docs/links";
import { ChangeHead } from "./ChangeHead";
import type { ShownEntry } from "./entries";

const links: Links = {
  decl: () => undefined,
  module: () => "",
  outer: () => undefined,
  live: false,
  token: (t) => t,
  name: (n) => n,
};

// data Big = Big { f1 :: Int, ..., f20 :: Int }, f7's type as given.
function code(t7: string): HeadToken[] {
  const out: HeadToken[] = [
    ["kw", "data"],
    ["sp", " "],
    ["con", "Big"],
    ["sp", " "],
    ["pun", "="],
    ["sp", " "],
    ["con", "Big"],
    ["sp", " "],
    ["pun", "{"],
  ];
  for (let i = 1; i <= 20; i++) {
    if (i > 1) out.push(["pun", ","]);
    out.push(
      ["sp", " "],
      ["var", `f${i}`],
      ["sp", " "],
      ["pun", "::"],
      ["sp", " "],
      ["con", i === 7 ? t7 : "Int"],
    );
  }
  out.push(["sp", " "], ["pun", "}"]);
  return out;
}

function decl(t7: string): DeclRef {
  const c = code(t7);
  return {
    modules: ["A"],
    path: "A.hs",
    id: "type:Big",
    kind: "type",
    lines: [1, 22],
    code: c,
    // f7's type: 4 tokens after its name.
    marks: [c.findIndex((t, i) => i > 0 && c[i - 4]?.[1] === "f7")],
  };
}

const entry = (): ShownEntry => ({
  change: "signature",
  docsAlso: false,
  moved: false,
  renamed: false,
  link: { kind: "by-key" },
  base: decl("Int"),
  head: decl("Bool"),
});

describe("ChangeHead (D-418)", () => {
  it("a new answer starts with every run closed", async () => {
    const [e, setE] = createSignal(entry());
    const root = document.createElement("div");
    document.body.append(root);
    render(
      () => (
        <LinksContext.Provider value={links}>
          <ChangeHead entry={e()} />
        </LinksContext.Provider>
      ),
      root,
    );
    const elisions = () => root.querySelectorAll(".change-elide");
    expect(elisions()).toHaveLength(2);
    root.querySelector<HTMLElement>(".change-elide")!.click();
    expect(elisions()).toHaveLength(1);
    await Promise.resolve();
    // The same data again, as a reload gives it: closed again.
    setE(entry());
    expect(elisions()).toHaveLength(2);
    root.remove();
  });
});
