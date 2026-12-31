import { afterEach, describe, expect, it } from "vitest";
import {
  emptyUi,
  readUi,
  searchWithoutOnly,
  uiState,
  writeUi,
} from "./uiState";

afterEach(() => window.history.replaceState(null, ""));

describe("Changes ui in history state", () => {
  it("round-trips, odd values dropped", () => {
    const ui = {
      open: { formatting: true, added: false },
      expanded: ["a"],
      split: ["b"],
      focus: "c",
      user: "u",
      affected: true,
      last: "l",
      from: {
        hash: "#A@val%3Af",
        diff: { href: "/diff/a#head-L3", state: { origin: { col: 2 } } },
      },
    };
    expect(readUi(uiState(ui))).toEqual(ui);
    expect(readUi(null)).toBeUndefined();
    expect(readUi({ other: 1 })).toBeUndefined();
    expect(
      readUi({
        changesUi: {
          open: { nope: true, body: "x" },
          expanded: [1, "k"],
          affected: "yes",
          user: 3,
          last: 1,
          from: { diff: { href: "/x" } },
        },
      }),
    ).toEqual({ ...emptyUi, expanded: ["k"] });
    expect(
      readUi({ changesUi: { from: { hash: "", docs: 1, diff: { href: 2 } } } }),
    ).toEqual({ ...emptyUi, from: { hash: "" } });
  });

  it("writes into the current entry, keeping its other state", () => {
    window.history.replaceState({ _depth: 3 }, "");
    writeUi({ ...emptyUi, split: ["s"] });
    expect(window.history.state).toEqual({
      _depth: 3,
      changesUi: { ...emptyUi, split: ["s"] },
    });
  });

  it("drops the old ?only= (D-402)", () => {
    expect(searchWithoutOnly("")).toBeUndefined();
    expect(searchWithoutOnly("?x=1")).toBeUndefined();
    expect(searchWithoutOnly("?only=movements&x=1")).toBe("?x=1");
    expect(searchWithoutOnly("?only=movements")).toBe("");
  });
});
