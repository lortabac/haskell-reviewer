// The revisions in the header (SPEC §4.1, §5.7; D-335, D-338, D-363):
// a button with the --diff spec, cut when long, and a popover with the
// full spec, both ends (full hashes, copy buttons) and the changed
// files outside ROOT. A dot on the button says there are some. Diff
// mode only (the Show narrows the session type).
import { A, useLocation } from "@solidjs/router";
import {
  createEffect,
  createUniqueId,
  For,
  type JSX,
  on,
  onMount,
  Show,
} from "solid-js";
import type { SessionEnd } from "../api/session";
import { CopyButton } from "../copy/CopyButton";
import { useDiffFiles } from "../diff/store";
import { outsideLine, outsidePaths } from "../home/summary";
import { useSession } from "../session";
import type { Side } from "../sides";
import { createPopup } from "../ui/popup";
import { Reason } from "../ui/Reason";
import { mergeBaseCount, mergeBaseText } from "./revText";

// The button's text: the spec as typed; with the working tree as head,
// "<spec>..worktree" (short: HEAD..worktree fits the button).
export function revisionsText(spec: string, head: SessionEnd<string | null>) {
  return head.commit === null ? `${spec}..worktree` : spec;
}

export function RevisionInfo(): JSX.Element {
  const session = useSession();
  return (
    <Show when={session.mode === "diff" ? session : undefined}>
      {(s) => (
        <Revisions
          spec={s().spec}
          base={s().base}
          head={s().head}
          mergeBases={s().mergeBases}
        />
      )}
    </Show>
  );
}

function Revisions(props: {
  spec: string;
  base: SessionEnd<string>;
  head: SessionEnd<string | null>;
  mergeBases: number | null;
}): JSX.Element {
  const popup = createPopup();
  const diff = useDiffFiles();
  const location = useLocation();
  const panelId = createUniqueId();
  const markId = createUniqueId();
  let wrap!: HTMLDivElement;
  let button!: HTMLButtonElement;
  let panel!: HTMLDivElement;
  onMount(() => popup.attach(wrap, button, panel));
  // A new page: the popover was about the old one's place.
  createEffect(
    on(
      () => location.pathname,
      () => popup.close(),
      { defer: true },
    ),
  );
  const text = () => revisionsText(props.spec, props.head);
  const outside = () => {
    const o = diff.files()?.outside;
    return o !== undefined && o !== null && o.total > 0 ? o : undefined;
  };
  const words = () => {
    const o = outside();
    return o === undefined ? undefined : outsideLine(o);
  };
  const toggle = () => {
    if (popup.open()) popup.closeToButton();
    else popup.show();
  };
  return (
    <div class="revisions" data-slot="revs" ref={(el) => (wrap = el)}>
      <button
        ref={(el) => (button = el)}
        type="button"
        class="rev-button"
        aria-label={`Revisions: ${text()}`}
        aria-expanded={popup.open()}
        aria-controls={panelId}
        aria-describedby={words() !== undefined ? markId : undefined}
        data-tip={words()}
        onClick={toggle}
      >
        <code class="rev-text">{text()}</code>
        {/* Room kept when there is none: the button never changes width. */}
        <span
          class="rev-mark"
          classList={{ "rev-mark-on": words() !== undefined }}
          aria-hidden="true"
        />
        <span class="rev-caret" aria-hidden="true">
          ▾
        </span>
      </button>
      <Reason id={markId} why={words()} />
      <div
        ref={(el) => (panel = el)}
        id={panelId}
        class="popup rev-popup"
        role="group"
        aria-label="Revisions"
        hidden={!popup.open()}
      >
        <p class="rev-line">
          <span class="rev-key">Diff</span> <code>{props.spec}</code>
        </p>
        <Base
          base={props.base}
          headLabel={props.head.label}
          mergeBases={props.mergeBases}
        />
        <Head end={props.head} />
        <Show when={outside()}>
          {(o) => (
            <div class="rev-outside">
              {/* Home has the list: the popover is done (the path may
                  not change, so close it here). */}
              <A
                href="/"
                end
                class="outside-count"
                onClick={() => popup.close()}
              >
                {outsideLine(o())}
              </A>
              <ul class="rev-outside-paths">
                <For each={outsidePaths(o())}>{(p) => <li>{p}</li>}</For>
              </ul>
            </div>
          )}
        </Show>
      </div>
    </div>
  );
}

// mergeBases: set for "...": base is then the merge base.
function Base(props: {
  base: SessionEnd<string>;
  headLabel: string;
  mergeBases: number | null;
}): JSX.Element {
  const many = () => mergeBaseCount(props.mergeBases);
  return (
    <p class="rev-line">
      <span class="rev-key">base:</span>{" "}
      <Show
        when={props.mergeBases !== null}
        fallback={<code>{props.base.label}</code>}
      >
        {mergeBaseText(props.base.label, props.headLabel)}
      </Show>
      <Show when={many()}>{(n) => <> ({n()})</>}</Show>{" "}
      <Hash side="base" commit={props.base.commit} />
    </p>
  );
}

// No commit: the working tree, with no hash.
function Head(props: { end: SessionEnd<string | null> }): JSX.Element {
  return (
    <p class="rev-line">
      <span class="rev-key">head:</span> <code>{props.end.label}</code>
      <Show when={props.end.commit}>
        {(c) => (
          <>
            {" "}
            <Hash side="head" commit={c()} />
          </>
        )}
      </Show>
    </p>
  );
}

function Hash(props: { side: Side; commit: string }): JSX.Element {
  return (
    <>
      <code class="rev-hash">{props.commit}</code>
      <CopyButton
        text={() => props.commit}
        label={`Copy ${props.side} commit hash`}
      />
    </>
  );
}
