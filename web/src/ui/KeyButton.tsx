// A button with its key in the tip and in aria-keyshortcuts (D-365),
// only while single-key shortcuts are on. No key in the label.
import type { JSX } from "solid-js";
import type { ActionId } from "../keys/keymap";
import { useKeyHint } from "../keys/useKeyHint";

export function KeyButton(props: {
  action: ActionId;
  onClick: () => void;
  ref?: (el: HTMLButtonElement) => void;
  children: JSX.Element;
}): JSX.Element {
  // eslint-disable-next-line solid/reactivity -- the action never changes
  const hint = useKeyHint(props.action);
  return (
    <button
      ref={(el) => props.ref?.(el)}
      type="button"
      aria-keyshortcuts={hint().shortcuts}
      data-tip={hint().tip}
      onClick={() => props.onClick()}
    >
      {props.children}
    </button>
  );
}
