// keyHint (D-365) with the singleKeyShortcuts pref, read again when it
// changes. keyHint.ts stays pure.
import type { ActionId } from "./keymap";
import { type KeyHint, keyHint } from "./keyHint";
import { usePrefs } from "../prefs/store";

export function useKeyHint(
  action: ActionId,
  reason?: () => string | undefined,
): () => KeyHint {
  const prefs = usePrefs();
  return () => keyHint(action, prefs.singleKeyShortcuts(), reason?.());
}
