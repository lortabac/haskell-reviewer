// "Copied" for 1.5 s (D-421): the copy icon shows a check. One timer,
// shared by CopyButton and CopyLocation.
import { createSignal, onCleanup } from "solid-js";

export function createCopied(): [() => boolean, () => void] {
  const [done, setDone] = createSignal(false);
  let timer: ReturnType<typeof setTimeout> | undefined;
  let disposed = false;
  onCleanup(() => {
    disposed = true;
    clearTimeout(timer);
  });
  const flash = () => {
    // A copy that ends after unmount starts no timer.
    if (disposed) return;
    setDone(true);
    clearTimeout(timer);
    timer = setTimeout(() => setDone(false), 1500);
  };
  return [done, flash];
}
