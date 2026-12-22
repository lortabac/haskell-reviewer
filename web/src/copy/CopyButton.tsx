// A copy button (SPEC §5.7, D-299, D-421), shown on hover and focus.
// An icon, no text. text is read when pressed.
import type { JSX } from "solid-js";
import type { KeyHint } from "../keys/keyHint";
import { useKeys } from "../keys/KeysProvider";
import { copyText } from "./clipboard";
import { createCopied } from "./copied";
import { CheckIcon, CopyIcon } from "./icons";

export function CopyButton(props: {
  text: () => string | undefined;
  // Its accessible name, e.g. "Copy Data.Foo.bar". Keep it short.
  label: string;
  // Not a Tab stop, not in the accessibility tree (the trees: the
  // keyboard has y).
  mouseOnly?: boolean;
  // Its key (D-365): the tip and aria-keyshortcuts.
  keyHint?: KeyHint | undefined;
}): JSX.Element {
  const keys = useKeys();
  const [done, flash] = createCopied();
  const onClick = () => {
    const t = props.text();
    if (t === undefined) return;
    // At once, in the click (WebKit).
    void copyText(t, keys?.say).then((ok) => {
      if (ok) flash();
    });
  };
  return (
    <button
      type="button"
      class="copy-button"
      aria-label={props.label}
      // The name is the tip (D-300), the key on a second line (D-365).
      data-tip={
        props.keyHint?.tip === undefined
          ? props.label
          : `${props.label}\n${props.keyHint.tip}`
      }
      aria-keyshortcuts={props.keyHint?.shortcuts}
      tabindex={props.mouseOnly === true ? -1 : undefined}
      aria-hidden={props.mouseOnly === true ? "true" : undefined}
      data-state={done() ? "copied" : undefined}
      // No focus on a press: y must still see the row's link.
      on:mousedown={(e) => {
        if (props.mouseOnly === true) e.preventDefault();
      }}
      onClick={onClick}
    >
      <CopyIcon />
      <CheckIcon />
    </button>
  );
}
