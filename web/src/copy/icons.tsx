// The copy icon, the check and the house (SPEC §5.7, D-421, D-424).
// Inline SVG in the text colour, so hover, off and forced colours just
// work. Same box, so nothing moves when one swaps for the other.
import type { JSX } from "solid-js";

const common = {
  class: "icon",
  width: "1rem",
  height: "1rem",
  viewBox: "0 0 16 16",
  fill: "none",
  stroke: "currentColor",
  "stroke-width": 1.5,
  "stroke-linecap": "round",
  "stroke-linejoin": "round",
  "aria-hidden": "true",
  focusable: "false",
} as const;

// Two overlapping squares.
export function CopyIcon(): JSX.Element {
  return (
    <svg {...common} data-icon="copy">
      <path d="M10.5 5.5V4A1.5 1.5 0 0 0 9 2.5H4A1.5 1.5 0 0 0 2.5 4v5A1.5 1.5 0 0 0 4 10.5h1.5" />
      <rect x="5.5" y="5.5" width="8" height="8" rx="1.5" />
    </svg>
  );
}

export function CheckIcon(): JSX.Element {
  return (
    <svg {...common} data-icon="check">
      <path d="M3 8.5l3.25 3.25L13 5" stroke-width="1.75" />
    </svg>
  );
}

// A house, for the header's Home link (D-424).
export function HomeIcon(): JSX.Element {
  return (
    <svg {...common} data-icon="home">
      <path d="M2.5 7.5L8 2.5l5.5 5M4 6.5v6.5h8V6.5M6.75 13V9.5h2.5V13" />
    </svg>
  );
}
