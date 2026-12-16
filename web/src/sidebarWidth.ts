// The sidebar's width, in rem (D-417). Pure: the numbers for the
// handle (SidebarHandle.tsx). The CSS shows
// clamp(12rem, saved, 50% of the frame); these use the same limits.

export const minRem = 12;
export const defaultRem = 18;
// The biggest value the server takes. Only a guard against nonsense:
// the page never shows more than half the window.
export const savedMaxRem = 400;

// To 1/16 rem.
export function round16(rem: number): number {
  return Math.round(rem * 16) / 16;
}

// The widest it can be now: half the frame, down to 1/16 rem (so never
// over half), never below the minimum, never above what the server
// takes.
export function maxRem(framePx: number, remPx: number): number {
  if (!(framePx > 0) || !(remPx > 0)) return minRem;
  const half = Math.floor((framePx / 2 / remPx) * 16) / 16;
  return Math.min(savedMaxRem, Math.max(minRem, half));
}

export function clampRem(rem: number, max: number): number {
  const top = Math.min(savedMaxRem, Math.max(minRem, max));
  return Math.min(Math.max(rem, minRem), top);
}

// An arrow key: 1rem (4 with Shift), to a whole rem. From 22.5, right
// gives 23 and left 22.
export function stepRem(
  shown: number,
  dir: 1 | -1,
  big: boolean,
  max: number,
): number {
  const step = big ? 4 : 1;
  const from = round16(shown);
  const next = dir > 0 ? Math.floor(from) + step : Math.ceil(from) - step;
  return clampRem(next, max);
}

// A drag: the start width plus the move, rounded to 1/16 rem (the
// limits win over the rounding).
export function fromDrag(
  startRem: number,
  dxPx: number,
  remPx: number,
  max: number,
): number {
  return clampRem(round16(startRem + dxPx / remPx), max);
}
