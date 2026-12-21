// "Outline (N) ▾" in the source toolbar (D-420): a popup list of the
// top-level declarations, each with its docs and its line. A
// disclosure, not a menu: two links per entry. It opens on the entry
// around the cursor. Keys in the list: up / down (same column),
// left / right (the other link), Home / End, first letters. Esc, a
// press outside, Tab out: closed (ui/popup.ts). No entries: off, with
// the reason (D-363).
import { useLocation } from "@solidjs/router";
import {
  createEffect,
  createSignal,
  createUniqueId,
  For,
  type JSX,
  on,
  onMount,
  Show,
} from "solid-js";
import type { OutlineEntry } from "../api/source";
import { useKeys } from "../keys/KeysProvider";
import { createPopup } from "../ui/popup";
import { Reason } from "../ui/Reason";
import { currentEntry, typeAhead, typed } from "./outlineNav";

export const noOutline = "No outline for this file.";
// A Haskell file before its highlight comes.
export const outlineLoading = "The outline isn't in yet.";

export function OutlineButton(props: {
  // Undefined or empty: off.
  entries: readonly OutlineEntry[] | undefined;
  // Why it is off (default: noOutline).
  why?: string;
  // The docs href of an entry's id, if any.
  docs: (id: string) => string | undefined;
  // The href of line n.
  line: (n: number) => string;
  // Where the cursor is: the list opens there.
  cursorLine: () => number | undefined;
  // A plain click on a line link (the popup is closed already).
  onLine?: (n: number, e: MouseEvent, a: HTMLAnchorElement) => void;
}): JSX.Element {
  const popup = createPopup();
  const keys = useKeys();
  const location = useLocation();
  const panelId = createUniqueId();
  const whyId = createUniqueId();
  const [current, setCurrent] = createSignal(0);
  let wrap!: HTMLDivElement;
  let button!: HTMLButtonElement;
  let panel!: HTMLDivElement;
  onMount(() => popup.attach(wrap, button, panel));
  // Another page or line: done.
  createEffect(
    on(
      () => [location.pathname, location.hash],
      () => popup.close(),
      { defer: true },
    ),
  );
  const list = () => {
    const e = props.entries;
    return e === undefined || e.length === 0 ? undefined : e;
  };
  createEffect(() => {
    if (list() === undefined) popup.close();
  });
  const off = () => list() === undefined;
  const why = () => (off() ? (props.why ?? noOutline) : undefined);

  const items = (): HTMLLIElement[] => [...panel.querySelectorAll("li")];
  // Column 0: the name's link, 1: the line's. A name with no docs has
  // no link: the line then.
  const linkIn = (li: HTMLLIElement, col: 0 | 1): HTMLAnchorElement | null =>
    (col === 0 ? li.querySelector<HTMLAnchorElement>(".outline-name") : null) ??
    li.querySelector<HTMLAnchorElement>(".outline-line");
  // Only the list scrolls: never the code box or the page.
  const keepInList = (li: HTMLLIElement, center: boolean): void => {
    const top = li.offsetTop;
    const h = li.offsetHeight;
    const view = panel.clientHeight;
    if (center) panel.scrollTop = top - (view - h) / 2;
    else if (top < panel.scrollTop) panel.scrollTop = top;
    else if (top + h > panel.scrollTop + view) panel.scrollTop = top + h - view;
  };
  const goTo = (i: number, col: 0 | 1, center = false): void => {
    const li = items()[i];
    if (li === undefined) return;
    keepInList(li, center);
    linkIn(li, col)?.focus({ preventScroll: true });
  };

  const show = (): void => {
    const es = list();
    if (es === undefined) {
      keys?.say(why() ?? noOutline);
      return;
    }
    const i = currentEntry(es, props.cursorLine());
    setCurrent(i);
    popup.show();
    goTo(i, 1, true);
  };
  const toggle = (): void => {
    if (popup.open()) popup.closeToButton();
    else show();
  };
  const onButtonKey = (e: KeyboardEvent): void => {
    if (e.key !== "ArrowDown" || popup.open()) return;
    e.preventDefault();
    show();
  };

  let word = "";
  let wordAt = 0;
  const onListKey = (e: KeyboardEvent): void => {
    if (e.isComposing || e.ctrlKey || e.metaKey || e.altKey) return;
    const all = items();
    const a = document.activeElement;
    const li = a instanceof Element ? a.closest("li") : null;
    const at = li === null ? -1 : all.indexOf(li);
    if (at < 0) return;
    const col: 0 | 1 = a?.classList.contains("outline-line") ? 1 : 0;
    const n = all.length;
    let to: number | undefined;
    let toCol = col;
    switch (e.key) {
      case "ArrowDown":
        to = (at + 1) % n;
        break;
      case "ArrowUp":
        to = (at - 1 + n) % n;
        break;
      case "Home":
        to = 0;
        break;
      case "End":
        to = n - 1;
        break;
      case "ArrowLeft":
        to = at;
        toCol = 0;
        break;
      case "ArrowRight":
        to = at;
        toCol = 1;
        break;
      default: {
        // One printable letter: type-ahead.
        if ([...e.key].length !== 1 || e.key === " ") return;
        const now = Date.now();
        word = typed(word, wordAt, e.key, now);
        wordAt = now;
        const labels = (list() ?? []).map((x) => x[2]);
        to = typeAhead(labels, at, word);
        if (to === undefined) {
          e.preventDefault();
          return;
        }
      }
    }
    e.preventDefault();
    goTo(to, toCol);
  };

  const onLinkClick = (e: MouseEvent, n: number): void => {
    if (e.button !== 0 || e.ctrlKey || e.metaKey || e.altKey || e.shiftKey) {
      return;
    }
    popup.close();
    if (e.currentTarget instanceof HTMLAnchorElement) {
      props.onLine?.(n, e, e.currentTarget);
    }
  };

  return (
    <div class="menu outline" ref={(el) => (wrap = el)}>
      <button
        ref={(el) => (button = el)}
        type="button"
        class="outline-button"
        aria-expanded={popup.open()}
        aria-controls={panelId}
        aria-disabled={off() ? "true" : undefined}
        aria-describedby={off() ? whyId : undefined}
        data-tip={why()}
        onClick={toggle}
        onKeyDown={onButtonKey}
      >
        Outline {/* Room kept: the button never changes width. */}
        <span class="outline-count">
          <Show when={list()}>{(es) => `(${es().length})`}</Show>
        </span>{" "}
        <span aria-hidden="true">▾</span>
      </button>
      <Reason id={whyId} why={why()} />
      <div
        ref={(el) => (panel = el)}
        id={panelId}
        class="popup outline-popup"
        hidden={!popup.open()}
        onKeyDown={onListKey}
      >
        <nav aria-label="Outline">
          <ul class="outline-list">
            <For each={list() ?? []}>
              {(e, i) => (
                <li
                  class="outline-entry"
                  classList={{ "outline-current": i() === current() }}
                >
                  <Show
                    when={props.docs(e[1])}
                    fallback={<span class="outline-label">{e[2]}</span>}
                  >
                    {(href) => (
                      <a class="outline-name" href={href()}>
                        {e[2]}
                      </a>
                    )}
                  </Show>{" "}
                  <a
                    class="outline-line"
                    href={props.line(e[3])}
                    aria-current={i() === current() ? "location" : undefined}
                    on:click={(ev) => onLinkClick(ev, e[3])}
                  >
                    line {e[3]}
                  </a>
                </li>
              )}
            </For>
          </ul>
        </nav>
      </div>
    </div>
  );
}
