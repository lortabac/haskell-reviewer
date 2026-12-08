import { describe, expect, it } from "vitest";
import { plainPieces, styledPieces } from "../source/display";
import { markedNodes, markPieces } from "./marks";

const text = (ps: { text: string; mark: boolean }[]) =>
  ps.map((p) => (p.mark ? `[${p.text}]` : p.text)).join("");

describe("markPieces", () => {
  it("no marks: the pieces as they are", () => {
    const ps = plainPieces("f x = 1");
    expect(text(markPieces("f x = 1", ps, []))).toBe("f x = 1");
  });

  it("cuts styled pieces at the marks, columns from 1", () => {
    const line = "f :: Int -> Integer";
    const ps = styledPieces(line, [
      { from: 1, to: 2, cls: "variable", link: 0 },
      { from: 6, to: 9, cls: "type", link: 0 },
      { from: 13, to: 20, cls: "type", link: 0 },
    ]);
    const out = markPieces(line, ps, [
      [3, 7],
      [13, 20],
    ]);
    // A mark over two pieces: each piece marked on its own.
    expect(text(out)).toBe("f [:: ][I]nt -> [Integer]");
    // A cut keeps the piece's class.
    expect(out.find((p) => p.text === "I")?.cls).toBe("type");
  });

  it("an astral character is one column, two units", () => {
    const line = 's = "😀" ++ x';
    expect(text(markPieces(line, plainPieces(line), [[5, 8]]))).toBe(
      's = ["😀"] ++ x',
    );
  });

  it("a tab is one column", () => {
    const line = "f =\tx + 1";
    expect(text(markPieces(line, plainPieces(line), [[5, 6]]))).toBe(
      "f =\t[x] + 1",
    );
  });

  it("control glyphs keep their width", () => {
    const line = "a\u0007b c";
    const out = markPieces(line, plainPieces(line), [[3, 4]]);
    expect(text(out)).toBe("a␇[b] c");
  });

  it("marked runs go in one <mark>", () => {
    const line = "x = y";
    const nodes = markedNodes(markPieces(line, plainPieces(line), [[5, 6]]));
    const mark = nodes.find((n) => n instanceof HTMLElement);
    expect(nodes.map((n) => n.textContent)).toEqual(["x = ", "y"]);
    expect([
      (mark as HTMLElement).tagName,
      (mark as HTMLElement).className,
    ]).toEqual(["MARK", "dd-mark"]);
  });
});
