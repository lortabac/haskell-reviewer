import { render } from "solid-js/web";
import { describe, expect, it } from "vitest";
import type { Code } from "../api/code";
import { Signature } from "./Code";
import { type Links, LinksContext } from "./links";

const links: Links = {
  decl: () => undefined,
  module: () => "",
  outer: () => undefined,
  live: false,
  token: (t) => t,
  name: (n) => n,
};

function draw(code: Code, marks?: ReadonlySet<Code[number]>): HTMLElement {
  const root = document.createElement("div");
  render(
    () => (
      <LinksContext.Provider value={links}>
        <Signature code={code} marks={marks} />
      </LinksContext.Provider>
    ),
    root,
  );
  return root;
}

describe("Signature marks", () => {
  const code: Code = [
    ["var", "f"],
    ["sp", " "],
    ["pun", "::"],
    ["sp", " "],
    ["con", "Int"],
    ["sp", " "],
    ["pun", "->"],
    ["sp", " "],
    ["con", "Integer"],
  ];

  it("none: no mark element", () => {
    const root = draw(code);
    expect(root.querySelector("mark")).toBeNull();
    expect(root.textContent).toBe("f :: Int -> Integer");
  });

  it("marks the given tokens, across the wrap parts", () => {
    const root = draw(code, new Set([code[4]!, code[8]!]));
    expect(
      [...root.querySelectorAll("mark.head-mark")].map((m) => m.textContent),
    ).toEqual(["Int", "Integer"]);
    expect(root.querySelectorAll(".sig-part")).toHaveLength(2);
  });
});
