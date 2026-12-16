import { describe, expect, it } from "vitest";
import {
  clampRem,
  fromDrag,
  maxRem,
  minRem,
  round16,
  stepRem,
} from "./sidebarWidth";

describe("sidebarWidth", () => {
  it("maxRem: half the frame, never below 12", () => {
    expect(maxRem(1440, 16)).toBe(45);
    expect(maxRem(800, 16)).toBe(25);
    expect(maxRem(800, 32)).toBe(12.5);
    expect(maxRem(300, 16)).toBe(minRem);
    expect(maxRem(0, 16)).toBe(minRem);
    expect(maxRem(1000, 0)).toBe(minRem);
    // Never above what the server takes.
    expect(maxRem(20000, 16)).toBe(400);
    // Down to 1/16, never over half: 985px is 30.78125rem.
    expect(maxRem(985, 16)).toBe(30.75);
  });

  it("clampRem: between 12 and the max", () => {
    expect(clampRem(5, 30)).toBe(12);
    expect(clampRem(40, 30)).toBe(30);
    expect(clampRem(20, 30)).toBe(20);
    // A max below 12: 12 wins, as in CSS clamp().
    expect(clampRem(20, 10)).toBe(12);
    expect(clampRem(500, Number.POSITIVE_INFINITY)).toBe(400);
  });

  it("round16: to 1/16 rem", () => {
    expect(round16(22.49999)).toBe(22.5);
    expect(round16(18.03)).toBe(18.0);
    expect(round16(18.04)).toBe(18.0625);
  });

  it("stepRem: 1rem (4 with Shift), to a whole rem", () => {
    expect(stepRem(18, 1, false, 45)).toBe(19);
    expect(stepRem(18, -1, false, 45)).toBe(17);
    expect(stepRem(22.5, 1, false, 45)).toBe(23);
    expect(stepRem(22.5, -1, false, 45)).toBe(22);
    expect(stepRem(18, 1, true, 45)).toBe(22);
    expect(stepRem(22.5, -1, true, 45)).toBe(19);
    // Pixel noise doesn't skip a step.
    expect(stepRem(18.0001, -1, false, 45)).toBe(17);
    // The limits, also a max that isn't whole.
    expect(stepRem(12, -1, false, 45)).toBe(12);
    expect(stepRem(37, 1, false, 37.3)).toBe(37.3);
    expect(stepRem(37.3, 1, true, 37.3)).toBe(37.3);
  });

  it("fromDrag: start plus the move, rounded, within the limits", () => {
    expect(fromDrag(18, 100, 16, 45)).toBe(24.25);
    expect(fromDrag(18, 101, 16, 45)).toBe(24.3125);
    expect(fromDrag(18, -500, 16, 45)).toBe(12);
    expect(fromDrag(18, 5000, 16, 45)).toBe(45);
    expect(fromDrag(18, 100, 32, 45)).toBe(21.125);
    // A max that isn't a 1/16 step, and a move of half a pixel.
    expect(fromDrag(30.78125, 0, 16, 30.78125)).toBe(30.78125);
    expect(fromDrag(30, 12.5, 16, 30.78125)).toBe(30.78125);
    expect(fromDrag(20, 0.5, 16, 45)).toBe(20.0625);
  });
});
