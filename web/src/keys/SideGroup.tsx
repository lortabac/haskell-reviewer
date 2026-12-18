// base / head in the header (diff mode; D-349, D-363). The page's side
// is a link marked current (a plain click does nothing). The other one
// goes to the same place on that side, like b, or is off: aria-disabled
// but focusable, the reason in a tip and said on use. Home and other
// pages with no side: both off. The diff page shows both sides: both
// off, b works there. The Changes view: both off, b says why.
// On those two (both sides shown) both get data-both: painted filled
// and joined (D-419). Only the paint: still off.
import { useLocation, useResolvedPath } from "@solidjs/router";
import { createUniqueId, For, type JSX, Match, Switch } from "solid-js";
import { withBase } from "../files/paths";
import { usePrefs } from "../prefs/store";
import { type DiffSessionSide, otherSide } from "../sides";
import { Reason } from "../ui/Reason";
import { keyHint } from "./keyHint";
import { bothSidesText, noOtherSide, useKeys } from "./KeysProvider";
import { plainClick } from "./plainClick";

type ItemState =
  | { kind: "current" }
  | { kind: "go"; href: string }
  | { kind: "off"; why: string; key: boolean; both?: boolean };

const groupSides: DiffSessionSide[] = ["base", "head"];

export function SideGroup(): JSX.Element {
  const keys = useKeys();
  const state = (s: DiffSessionSide): ItemState => {
    const t = keys?.sideTarget()?.();
    if (t === undefined) return { kind: "off", why: noOtherSide, key: false };
    if (t.kind === "here")
      return { kind: "off", why: bothSidesText, key: true, both: true };
    if (t.kind === "both-off")
      return { kind: "off", why: t.why, key: false, both: true };
    if (s === otherSide(t.side)) return { kind: "current" };
    return t.kind === "go"
      ? { kind: "go", href: t.top }
      : { kind: "off", why: t.why, key: false };
  };
  return (
    <div class="side-group" role="group" aria-label="Side" data-slot="sides">
      <For each={groupSides}>
        {(s) => <SideItem side={s} state={state(s)} />}
      </For>
    </div>
  );
}

function SideItem(props: {
  side: DiffSessionSide;
  state: ItemState;
}): JSX.Element {
  const keys = useKeys();
  const prefs = usePrefs();
  const location = useLocation();
  const base = useResolvedPath(() => "/");
  const id = createUniqueId();
  const on = () => prefs.singleKeyShortcuts();
  const hint = () => keyHint("otherSide", on());
  const go = () => (props.state.kind === "go" ? props.state : undefined);
  const off = () => (props.state.kind === "off" ? props.state : undefined);
  // The key only where b does something.
  const offHint = (o: { why: string; key: boolean }) =>
    keyHint("otherSide", o.key && on(), o.why);
  // Native: before the router's own click handler.
  const goClick = (e: MouseEvent) => {
    if (plainClick(e)) keys?.goSide();
  };
  // Already has the base.
  const here = () => location.pathname + location.search + location.hash;
  return (
    <Switch>
      <Match when={props.state.kind === "current"}>
        <a
          class="side-item"
          data-label={props.side}
          href={here()}
          aria-current="page"
          on:click={plainClick}
        >
          {props.side}
        </a>
      </Match>
      <Match when={go()}>
        {(g) => (
          <a
            class="side-item"
            data-label={props.side}
            href={withBase(base(), g().href)}
            aria-keyshortcuts={hint().shortcuts}
            data-tip={hint().tip}
            on:click={goClick}
          >
            {props.side}
          </a>
        )}
      </Match>
      <Match when={off()}>
        {(o) => (
          <>
            <button
              type="button"
              class="side-item"
              data-label={props.side}
              data-both={o().both === true ? "" : undefined}
              aria-disabled="true"
              aria-describedby={id}
              aria-keyshortcuts={offHint(o()).shortcuts}
              data-tip={offHint(o()).tip}
              onClick={() => keys?.say(o().why)}
            >
              {props.side}
            </button>
            <Reason id={id} why={o().why} />
          </>
        )}
      </Match>
    </Switch>
  );
}
