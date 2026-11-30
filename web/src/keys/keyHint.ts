// Key tips (D-365): the key of an action, for a control's tip and its
// aria-keyshortcuts. Only while single-key shortcuts are on. No key in
// labels.
import { type ActionId, keymap } from "./keymap";

export interface KeyHint {
  // "Key: n", "Keys: g then r", on a line after the reason if there is
  // one.
  tip: string | undefined;
  // One key only: aria-keyshortcuts has no sequences (a space there
  // means "or").
  shortcuts: string | undefined;
}

// on: the singleKeyShortcuts pref. reason: a tip the control has
// anyway (why it is off), put first, as is. The key goes on its own
// line: the tips in the page show two lines (white-space: pre), the
// header's one (normal).
export function keyHint(id: ActionId, on: boolean, reason?: string): KeyHint {
  const keys = on ? keymap.find((r) => r.id === id)?.keys : undefined;
  if (keys === undefined || keys.length === 0) {
    return { tip: reason, shortcuts: undefined };
  }
  const words =
    keys.length === 1 ? `Key: ${keys[0]}` : `Keys: ${keys.join(" then ")}`;
  return {
    tip: reason === undefined ? words : `${reason}\n${words}`,
    shortcuts: keys.length === 1 ? keys[0] : undefined,
  };
}
