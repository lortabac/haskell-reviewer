import { describe, expect, it } from "vitest";
import { plainPieces, type StyledPiece, styledPieces } from "../source/display";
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

  const linked = (text: string, link: number): StyledPiece => ({
    text,
    cls: null,
    link,
    ctrl: false,
  });

  it("hover: words with a card go in a span", () => {
    const ps = [linked("f ", 0), linked("Int", 2), linked(" -> ", 0)].map(
      (p) => ({ ...p, mark: false }),
    );
    const nodes = markedNodes(ps, (k) => k === 2);
    expect(nodes.map((n) => n.textContent)).toEqual(["f ", "Int", " -> "]);
    const span = nodes[1] as HTMLElement;
    expect([span.className, span.dataset.link]).toEqual(["code-hover", "2"]);
  });

  it("hover: no card, no span", () => {
    const ps = [linked("Int", 2)].map((p) => ({ ...p, mark: false }));
    expect(markedNodes(ps, () => false)[0]).toBeInstanceOf(Text);
    expect(markedNodes(ps)[0]).toBeInstanceOf(Text);
  });

  it("hover: a word cut by a mark has a span on each side", () => {
    const ps = [
      { ...linked("In", 1), mark: false },
      { ...linked("t", 1), mark: true },
    ];
    const nodes = markedNodes(ps, () => true);
    expect((nodes[0] as HTMLElement).className).toBe("code-hover");
    const mark = nodes[1] as HTMLElement;
    expect(mark.className).toBe("dd-mark");
    expect((mark.firstChild as HTMLElement).className).toBe("code-hover");
  });
});
