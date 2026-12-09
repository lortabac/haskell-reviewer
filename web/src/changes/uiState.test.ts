import { afterEach, describe, expect, it } from "vitest";
import {
  emptyUi,
  movementsFromSearch,
  readUi,
  searchWithMovements,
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
      affected: true,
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
        },
      }),
    ).toEqual({ ...emptyUi, expanded: ["k"] });
  });

  it("writes into the current entry, keeping its other state", () => {
    window.history.replaceState({ _depth: 3 }, "");
    writeUi({ ...emptyUi, split: ["s"] });
    expect(window.history.state).toEqual({
      _depth: 3,
      changesUi: { ...emptyUi, split: ["s"] },
    });
  });

  it("?only=movements", () => {
    expect(movementsFromSearch("?only=movements")).toBe(true);
    expect(movementsFromSearch("?only=flagged")).toBe(false);
    expect(searchWithMovements("", true)).toBe("?only=movements");
    expect(searchWithMovements("?only=movements&x=1", false)).toBe("?x=1");
    expect(searchWithMovements("?only=movements", false)).toBe("");
  });
});
