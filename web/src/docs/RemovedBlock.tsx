// "Removed in this change" (D-391): on a head page, what the base
// module had and head no longer has here. Closed at first.
import { useResolvedPath } from "@solidjs/router";
import { For, type JSX, Show } from "solid-js";
import { docsHref } from "../api/module";
import { entryTitle } from "../changes/entries";
import { badgeTexts } from "../changes/words";
import { withBase } from "../files/paths";
import { ChangeLink } from "./ChangeBadge";
import type { RemovedItem } from "./changeBadges";
import { Signature } from "./Code";

export function RemovedBlock(props: { items: RemovedItem[] }): JSX.Element {
  const base = useResolvedPath(() => "/");
  return (
    <Show when={props.items.length > 0}>
      <details class="docs-removed">
        <summary>
          <h2>
            {badgeTexts.removedTitle} ({props.items.length})
          </h2>
        </summary>
        <ul class="docs-removed-list">
          <For each={props.items}>
            {(it) => (
              <li data-change-hash={it.hash}>
                <a
                  href={withBase(
                    base(),
                    docsHref("base", it.base.modules[0] ?? "", it.base.id),
                  )}
                >
                  {entryTitle(it.base)}
                </a>{" "}
                <ChangeLink badge={it} />
                <Show when={it.base.code !== null && it.base.code.length > 0}>
                  <div class="decl-lines">
                    <Signature code={it.base.code ?? []} />
                  </div>
                </Show>
              </li>
            )}
          </For>
        </ul>
      </details>
    </Show>
  );
}
