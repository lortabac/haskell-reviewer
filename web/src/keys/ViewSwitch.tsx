// Docs / Source in the header, and Changes / Diff in diff mode (SPEC
// §4.1, D-298, D-348, D-363, D-379). On every page: a view this page
// has none of (on Home and text search, all but Changes) is muted
// text, said "(not available)". A plain click goes to the same place
// in the other view, like 1, 2, 3 and 4; the href itself is the page's
// top (for a new tab).
// A plain click on the current one does nothing. data-label: a hidden
// bold copy keeps the width the same, bold or not.
import { useResolvedPath } from "@solidjs/router";
import { For, type JSX, Show } from "solid-js";
import { withBase } from "../files/paths";
import { usePrefs } from "../prefs/store";
import { useSession } from "../session";
import type { ActionId } from "./keymap";
import { keyHint } from "./keyHint";
import { type ToView, useKeys } from "./KeysProvider";
import { plainClick } from "./plainClick";

interface Item {
  to: ToView;
  label: string;
  action: ActionId;
}

const views: Item[] = [
  { to: "docs", label: "Docs", action: "docsView" },
  { to: "source", label: "Source", action: "sourceView" },
];

// Changes and Diff only in diff mode.
const diffViews: Item[] = [
  { to: "changes", label: "Changes", action: "changesView" },
  { to: "diff", label: "Diff", action: "diffView" },
];

export function ViewSwitch(): JSX.Element {
  const session = useSession();
  const list = () =>
    session.mode === "diff" ? [...views, ...diffViews] : views;
  return (
    <nav class="view-switch" aria-label="View" data-slot="views">
      <For each={list()}>{(v) => <ViewItem {...v} />}</For>
    </nav>
  );
}

function ViewItem(props: Item): JSX.Element {
  const keys = useKeys();
  const prefs = usePrefs();
  const base = useResolvedPath(() => "/");
  const links = () => keys?.links();
  const current = () => links()?.current === props.to;
  const hint = () => keyHint(props.action, prefs.singleKeyShortcuts());
  // Native: before the router's own click handler. The current view:
  // nothing (no jump to the page's top).
  const onClick = (e: MouseEvent) => {
    if (plainClick(e) && !current()) keys?.goView(props.to);
  };
  return (
    <Show
      when={keys?.viewHref(props.to)}
      fallback={
        <span class="view-missing" data-label={props.label}>
          {props.label}
          <span class="sr-only"> (not available)</span>
        </span>
      }
    >
      {(href) => (
        <a
          class="view-link"
          data-label={props.label}
          href={withBase(base(), href())}
          aria-current={current() ? "page" : undefined}
          aria-keyshortcuts={current() ? undefined : hint().shortcuts}
          data-tip={current() ? undefined : hint().tip}
          on:click={onClick}
        >
          {props.label}
        </a>
      )}
    </Show>
  );
}
