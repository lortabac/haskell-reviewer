// Other changes (SPEC §4.6, D-389): what no entry shows, one line
// per item, in file tree order (otherOrder.ts, D-422). Each line links to
// the file diff; an area links to its line. A settings line has no file:
// no link. Each line can have focus: j / k stop there (D-429).
import { A } from "@solidjs/router";
import { For, type JSX, Match, Switch } from "solid-js";
import type { OtherChange } from "../api/changes";
import { otherPath } from "./otherOrder";
import { otherKey } from "./otherStops";
import { diffHref } from "../diff/urls";
import { ChangeSign } from "../ui/ChangeSign";
import { Disclosure } from "../ui/Disclosure";
import {
  areaText,
  changesTexts,
  notParsedText,
  renamedFromText,
  settingsText,
} from "./words";

export function OtherChanges(props: { others: OtherChange[] }): JSX.Element {
  return (
    <section class="changes-others">
      <Disclosure
        level={2}
        open={true}
        title={`${changesTexts.others} (${props.others.length})`}
      >
        <ul class="change-other-list">
          <For each={props.others}>{(o) => <OtherLine other={o} />}</For>
        </ul>
      </Disclosure>
    </section>
  );
}

function PathLink(props: { path: string }): JSX.Element {
  return (
    <A class="change-other-path" href={diffHref(props.path)}>
      {props.path}
    </A>
  );
}

function OtherLine(props: { other: OtherChange }): JSX.Element {
  // Narrowed views of the item, one per kind.
  const of = <K extends OtherChange["kind"]>(k: K) => {
    const o = props.other;
    return o.kind === k ? (o as Extract<OtherChange, { kind: K }>) : undefined;
  };
  let line: HTMLLIElement | undefined;
  return (
    // data-copy: what y copies.
    <li
      class="change-other"
      tabindex="-1"
      data-key={otherKey(props.other)}
      data-path={otherPath(props.other)}
      data-copy={otherPath(props.other)}
      data-location={otherPath(props.other)}
      ref={(el) => (line = el)}
      onKeyDown={(ev) => {
        // Enter on the line itself: the file's diff.
        if (ev.key !== "Enter" || ev.target !== line) return;
        if (ev.altKey || ev.ctrlKey || ev.metaKey || ev.shiftKey) return;
        const a = line?.querySelector<HTMLElement>("a.change-other-path");
        if (a == null) return;
        ev.preventDefault();
        a.click();
      }}
    >
      <Switch>
        <Match when={of("not-parsed")}>
          {(o) => (
            <>
              <PathLink path={o().headPath ?? o().basePath ?? ""} />:{" "}
              {notParsedText(o().on)}
            </>
          )}
        </Match>
        <Match when={of("outside")}>
          {(o) => (
            <>
              <PathLink path={o().headPath} />:{" "}
              <For each={o().areas}>
                {(a, i) => (
                  <>
                    {i() > 0 ? ", " : ""}
                    <A
                      href={diffHref(o().headPath, {
                        at: { side: a.side, line: a.line },
                      })}
                    >
                      {areaText(a.area, a.side, a.line)}
                    </A>
                  </>
                )}
              </For>
            </>
          )}
        </Match>
        <Match when={of("too-slow")}>
          {(o) => (
            <>
              <PathLink path={o().headPath} />: {changesTexts.tooSlow}
            </>
          )}
        </Match>
        <Match when={of("settings")}>
          {(o) => settingsText(o().package, o().component, o().count)}
        </Match>
        <Match when={of("file")}>
          {(o) => (
            <>
              <ChangeSign
                change={o().status}
                word={
                  o().oldPath === null
                    ? undefined
                    : renamedFromText(o().oldPath ?? "")
                }
              />{" "}
              <PathLink path={o().path} />
            </>
          )}
        </Match>
      </Switch>
    </li>
  );
}
