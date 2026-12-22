import {
  createEffect,
  type JSX,
  onCleanup,
  type ParentProps,
  Show,
} from "solid-js";
import { ConnectionNotice } from "./events/ConnectionNotice";
import { IndexingStatus } from "./events/IndexingStatus";
import { SidebarHandle } from "./SidebarHandle";
import { defaultRem } from "./sidebarWidth";
import { setVar } from "./ui/cssom";

// The sidebar's id, for the sidebar button's aria-controls.
export const sidebarId = "frame-sidebar";

// The page frame (SPEC §4.1): header, sidebar, main view.
// No router hooks here, so tests can render it alone. The parts come in
// as props.
//
// The header has fixed slots (D-363), left to right: sidebar button,
// project name (a link to Home, D-424), views (two groups in diff
// mode, D-419), revisions, sides, search, status lines, then at the
// right Reload, Copy location and the ⋯ menu. Each part carries its
// own data-slot. A part that doesn't apply on a page is off, not gone,
// so the others keep their place. Revisions, sides and Reload depend
// only on the session's mode: the caller leaves them out when they
// don't apply. The connection notices are at the top of main, not in
// the header: they are long and rare, and must be read in full.
export function Frame(
  props: ParentProps<{
    sidebar?: JSX.Element;
    sidebarHidden?: boolean;
    // In rem (D-417). With onSidebarWidth, the sidebar gets a handle.
    sidebarWidth?: number;
    onSidebarWidth?: (rem: number) => void;
    panel?: JSX.Element;
    // The project name, a link to Home (data-slot name).
    home?: JSX.Element;
    views?: JSX.Element;
    revisions?: JSX.Element;
    sides?: JSX.Element;
    search?: JSX.Element;
    // More status lines (prefs, keys).
    status?: JSX.Element;
    // Reload, Copy location, the menu.
    controls?: JSX.Element;
    notices?: JSX.Element;
  }>,
): JSX.Element {
  // Move focus by hand: following "#main" only scrolls, and the router
  // would also put the hash in the URL. A native listener runs before
  // the router's one on document.
  const skip = (event: MouseEvent): void => {
    event.preventDefault();
    document.getElementById("main")?.focus();
  };
  // The sidebar's height leaves room for the header, which can take two
  // rows (narrow windows): measure it. This callback resizes the
  // sidebar, so the sidebar handle has no ResizeObserver of its own
  // (WebKit reports a loop).
  let frame!: HTMLDivElement;
  const watchHeader = (header: HTMLElement): void => {
    // None (old browsers, tests): the CSS default stays.
    if (typeof ResizeObserver === "undefined") return;
    const ro = new ResizeObserver(() => {
      const h = header.getBoundingClientRect().height;
      if (h > 0) setVar(frame, "--header-height", `${h}px`);
    });
    ro.observe(header);
    onCleanup(() => ro.disconnect());
  };
  // The width the CSS uses (frame.css clamps it).
  createEffect(() => {
    const w = props.sidebarWidth;
    if (w !== undefined) setVar(frame, "--sidebar-width", `${String(w)}rem`);
  });
  return (
    <div
      class="frame"
      classList={{ "frame-no-sidebar": props.sidebarHidden === true }}
      ref={(el) => (frame = el)}
    >
      <a class="skip-link" href="#main" on:click={skip}>
        Skip to main content
      </a>
      <header class="frame-header" ref={watchHeader}>
        {props.panel}
        {props.home}
        {props.views}
        {props.revisions}
        {props.sides}
        <div class="header-search" data-slot="search">
          {props.search}
        </div>
        <div class="header-end">
          <div class="header-status" data-slot="status">
            <IndexingStatus />
            {props.status}
          </div>
          <div class="header-controls">{props.controls}</div>
        </div>
      </header>
      <nav
        id={sidebarId}
        class="frame-sidebar"
        aria-label="Project"
        hidden={props.sidebarHidden === true}
      >
        <div class="frame-sidebar-content">
          {props.sidebar}
          <Show when={props.onSidebarWidth}>
            {(onChange) => (
              <SidebarHandle
                frame={() => frame}
                sidebar={sidebarId}
                width={props.sidebarWidth ?? defaultRem}
                hidden={props.sidebarHidden === true}
                onChange={(w) => onChange()(w)}
              />
            )}
          </Show>
        </div>
      </nav>
      <main id="main" class="frame-main" tabindex="-1">
        <ConnectionNotice />
        {props.notices}
        {props.children}
      </main>
    </div>
  );
}
