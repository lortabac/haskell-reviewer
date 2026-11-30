// "Copy location" in the header (SPEC §4.1, D-299, D-363). Always
// there; off (aria-disabled, the reason in a tip and said on use) on
// pages with no location to give. Below 80rem it shows "Copy" only.
import { createUniqueId, type JSX } from "solid-js";
import { noLocation, useKeys } from "../keys/KeysProvider";
import { Reason } from "../ui/Reason";

export function CopyLocation(): JSX.Element {
  const keys = useKeys();
  const id = createUniqueId();
  const off = () => keys?.location() === undefined;
  return (
    <>
      <button
        type="button"
        class="copy-location"
        data-slot="copy"
        // The name stays whole when the label is short (below 80rem,
        // header.css).
        aria-label="Copy location"
        aria-disabled={off() ? "true" : undefined}
        aria-describedby={off() ? id : undefined}
        data-tip={off() ? noLocation : undefined}
        // Keep focus and the selection where they are (WebKit moves
        // them on a press). Keyboard and click still work.
        on:mousedown={(e) => e.preventDefault()}
        onClick={() => keys?.copyLocation()}
      >
        Copy<span class="copy-location-more"> location</span>
      </button>
      <Reason id={id} why={off() ? noLocation : undefined} />
    </>
  );
}
