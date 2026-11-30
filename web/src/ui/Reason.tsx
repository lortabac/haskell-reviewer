// The hidden text an off control points to with aria-describedby
// (D-363). Nothing when there is no reason. Hidden: only read as the
// description, not twice.
import { type JSX, Show } from "solid-js";

export function Reason(props: {
  id: string;
  why: string | undefined;
}): JSX.Element {
  return (
    <Show when={props.why}>
      {(w) => (
        <span id={props.id} hidden>
          {w()}
        </span>
      )}
    </Show>
  );
}
