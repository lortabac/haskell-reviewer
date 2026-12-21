import { describe, expect, it } from "vitest";
import type { OutlineEntry } from "../api/source";
import { currentEntry, typeAhead, typeAheadDelay, typed } from "./outlineNav";

const entries: OutlineEntry[] = [
  ["value", "val:a", "a", 3, 3, 5],
  ["value", "val:b", "b", 8, 8, 12],
  ["value", "val:c", "c", 10, 10, 11],
];

describe("currentEntry", () => {
  it("the entry around the line, the smallest", () => {
    expect(currentEntry(entries, 4)).toBe(0);
    expect(currentEntry(entries, 10)).toBe(2);
    expect(currentEntry(entries, 12)).toBe(1);
  });

  it("between entries: the one above", () => {
    expect(currentEntry(entries, 6)).toBe(0);
  });

  it("no cursor, or above all: the first", () => {
    expect(currentEntry(entries, undefined)).toBe(0);
    expect(currentEntry(entries, 1)).toBe(0);
  });
});

describe("typed", () => {
  it("adds the key, or starts again after a pause", () => {
    expect(typed("b", 1000, "r", 1000 + typeAheadDelay)).toBe("br");
    expect(typed("b", 1000, "r", 1001 + typeAheadDelay)).toBe("r");
  });
});

describe("typeAhead", () => {
  const labels = ["alpha", "Beta", "bravo", "gamma", "brown"];

  it("one letter: the next with it, round the end, any case", () => {
    expect(typeAhead(labels, 0, "b")).toBe(1);
    expect(typeAhead(labels, 1, "B")).toBe(2);
    expect(typeAhead(labels, 4, "b")).toBe(1);
    expect(typeAhead(labels, 3, "a")).toBe(0);
  });

  it("the same letter again: the next one", () => {
    expect(typeAhead(labels, 1, "bb")).toBe(2);
  });

  it("a word: from the current one on", () => {
    expect(typeAhead(labels, 2, "br")).toBe(2);
    expect(typeAhead(labels, 2, "bro")).toBe(4);
    expect(typeAhead(labels, 0, "ga")).toBe(3);
  });

  it("no match, nothing typed, no entries: none", () => {
    expect(typeAhead(labels, 0, "z")).toBeUndefined();
    expect(typeAhead(labels, 0, "")).toBeUndefined();
    expect(typeAhead([], 0, "a")).toBeUndefined();
  });
});
