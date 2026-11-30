import { describe, expect, it } from "vitest";
import { keyHint } from "./keyHint";

describe("keyHint (D-365)", () => {
  it("one key: a tip and aria-keyshortcuts", () => {
    expect(keyHint("reload", true)).toEqual({
      tip: "Key: r",
      shortcuts: "r",
    });
  });

  it("a sequence: a tip only", () => {
    expect(keyHint("references", true)).toEqual({
      tip: "Keys: g then r",
      shortcuts: undefined,
    });
  });

  it("shortcuts off: nothing, or the reason alone", () => {
    expect(keyHint("reload", false)).toEqual({
      tip: undefined,
      shortcuts: undefined,
    });
    expect(keyHint("otherSide", false, "Only on head.")).toEqual({
      tip: "Only on head.",
      shortcuts: undefined,
    });
  });

  it("with a reason: the reason first", () => {
    expect(keyHint("otherSide", true, "Only on head.")).toEqual({
      tip: "Only on head. Key: b",
      shortcuts: "b",
    });
  });
});
