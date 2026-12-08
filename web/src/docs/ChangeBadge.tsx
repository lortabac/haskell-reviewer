// A change badge in a declaration's head (D-391): a link to its
// /changes entry. Text and colour.
import { type JSX, Show } from "solid-js";
import { badgeTexts } from "../changes/words";
import type { Handle } from "../api/module";
import type { Badge } from "./changeBadges";
import { usePage } from "./context";

export function ChangeLink(props: { badge: Badge }): JSX.Element {
  const page = usePage();
  return (
    <a
      class="decl-change"
      data-tone={props.badge.tone}
      href={page.changeHref(props.badge)}
      data-tip={badgeTexts.tip}
    >
      {props.badge.label}
      <span class="sr-only">{badgeTexts.where}</span>
    </a>
  );
}

export function ChangeBadge(props: { n: Handle | undefined }): JSX.Element {
  const page = usePage();
  const badge = () =>
    props.n === undefined ? undefined : page.changeOf(props.n);
  return <Show when={badge()}>{(b) => <ChangeLink badge={b()} />}</Show>;
}
