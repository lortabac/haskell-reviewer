// Previous file / Next file by the page heading, like [ and ] (D-350,
// D-367). On every docs, source and diff page, diff mode only. It
// reads the session, the prefs and the keys itself.
//
// After a press, the page changes and these buttons with it. The same
// button on the new page takes focus back (KeysProvider's takeRefocus)
// when it mounts, if focus is nowhere or on the page's heading. So the
// box must mount once per page: outside anything that swaps the h1.
import { type JSX, onMount, Show } from "solid-js";
import { useKeys } from "../keys/KeysProvider";
import { useSession } from "../session";
import { focusLost } from "../ui/focus";
import { KeyButton } from "../ui/KeyButton";
import { fileStepTexts } from "./words";

// Nothing has focus, or only the heading the new page focused.
function noRealFocus(): boolean {
  return focusLost() || document.activeElement?.matches("#main h1") === true;
}

function StepButton(props: { dir: 1 | -1 }): JSX.Element {
  const keys = useKeys();
  let el!: HTMLButtonElement;
  onMount(() => {
    if (keys?.takeRefocus(props.dir) === true && noRealFocus()) {
      el.focus({ preventScroll: true });
    }
  });
  return (
    <KeyButton
      ref={(e) => (el = e)}
      action={props.dir === 1 ? "nextFile" : "prevFile"}
      onClick={() => keys?.stepFile(props.dir, true)}
    >
      {props.dir === 1 ? fileStepTexts.nextFile : fileStepTexts.prevFile}
    </KeyButton>
  );
}

// Put it right before the h1 (it floats right).
export function FileStepButtons(): JSX.Element {
  const session = useSession();
  return (
    <Show when={session.mode === "diff"}>
      <div class="file-steps">
        <StepButton dir={-1} />
        <StepButton dir={1} />
      </div>
    </Show>
  );
}
