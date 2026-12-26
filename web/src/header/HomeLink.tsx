// The project name, a link to Home (SPEC §4.1, D-424). From 80rem up
// it shows the name, below it a house icon (header.css swaps them).
// Each shows its own name to screen readers: the visible text.
// A plain <a>: the router's <A> decodes the path and throws on a bad
// %-escape (docs/tree/%E0). The router still takes the click.
import { useLocation, useResolvedPath } from "@solidjs/router";
import type { JSX } from "solid-js";
import { HomeIcon } from "../copy/icons";

export function HomeLink(): JSX.Element {
  const base = useResolvedPath(() => "/");
  const loc = useLocation();
  const href = () => (base() ?? "").replace(/\/+$/, "");
  const here = () => loc.pathname.replace(/\/+$/, "") === href();
  // On Home a plain click does nothing, as in the view switch (the
  // URL may have a trailing slash, so the router would push it).
  // Native: before the router's own handler. Not plainClick: that
  // would stop the jump from other pages too.
  const onClick = (e: MouseEvent) => {
    const plain =
      e.button === 0 && !(e.ctrlKey || e.metaKey || e.shiftKey || e.altKey);
    if (plain && here()) e.preventDefault();
  };
  return (
    <a
      class="app-name"
      data-slot="name"
      data-tip="Home"
      href={href()}
      aria-current={here() ? "page" : undefined}
      on:click={onClick}
    >
      <span class="app-name-text">haskell-reviewer</span>
      <span class="app-name-home">
        <HomeIcon />
        <span class="sr-only">Home</span>
      </span>
    </a>
  );
}
