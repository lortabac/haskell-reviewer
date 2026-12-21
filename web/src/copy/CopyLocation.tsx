// "Copy location" in the header (SPEC §4.1, D-299, D-363). Always
// there; off (aria-disabled, the reason in a tip and said on use) on
// pages with no location to give. An icon (D-421).
import { createUniqueId, type JSX } from "solid-js";
import { noLocation, useKeys } from "../keys/KeysProvider";
import { Reason } from "../ui/Reason";
import { createCopied } from "./copied";
import { CheckIcon, CopyIcon } from "./icons";

export function CopyLocation(): JSX.Element {
  const keys = useKeys();
  const id = createUniqueId();
  const [done, flash] = createCopied();
  const off = () => keys?.location() === undefined;
  return (
    <>
      <button
        type="button"
        class="copy-location"
        data-slot="copy"
        aria-label="Copy location"
        aria-disabled={off() ? "true" : undefined}
        aria-describedby={off() ? id : undefined}
        data-tip={off() ? `Copy location\n${noLocation}` : "Copy location"}
        data-state={done() ? "copied" : undefined}
        // Keep focus and the selection where they are (WebKit moves
        // them on a press). Keyboard and click still work.
        on:mousedown={(e) => e.preventDefault()}
        onClick={() => {
          void keys?.copyLocation().then((ok) => {
            if (ok) flash();
          });
        }}
      >
        <CopyIcon />
        <CheckIcon />
      </button>
      <Reason id={id} why={off() ? noLocation : undefined} />
    </>
  );
}
