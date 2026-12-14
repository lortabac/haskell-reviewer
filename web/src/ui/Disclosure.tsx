// A section that opens and closes (D-408), the APG accordion: the
// heading holds the button, then the panel. Not a heading inside a
// <summary>: some screen readers drop that one from heading navigation.
// No link or button in the button (D-388).
// Closed, the panel is hidden="until-found" where the browser has it:
// find in page still opens it (beforematch). Else plain hidden.
import {
  createRenderEffect,
  createSignal,
  createUniqueId,
  type JSX,
  onCleanup,
  untrack,
} from "solid-js";
import { Dynamic } from "solid-js/web";

const panelClass = "disclosure-panel";

// Read each time: tests stub the prototype.
const untilFound = () =>
  typeof HTMLElement !== "undefined" &&
  "onbeforematch" in HTMLElement.prototype;

export interface DisclosureProps {
  level: 2 | 3 | 4 | 5 | 6;
  // Open at first. Read once: then it's the reader's.
  open: boolean;
  // After each change: the panel is already shown or hidden (when
  // called from an event, not inside a batch).
  onToggle?: (open: boolean) => void;
  // The button's text.
  title: JSX.Element;
  headingClass?: string;
  headingRef?: (el: HTMLElement) => void;
  // E.g. a tip: data-tip and aria-describedby (ui/tips.ts).
  buttonAttrs?: JSX.ButtonHTMLAttributes<HTMLButtonElement> &
    Record<`data-${string}`, string | undefined>;
  panelClass?: string;
  children?: JSX.Element;
}

// Gives the heading, then the panel: the caller owns the wrapper.
export function Disclosure(props: DisclosureProps): JSX.Element {
  const id = createUniqueId();
  const [open, setOpen] = createSignal(untrack(() => props.open));
  const set = (o: boolean) => {
    if (o === untrack(open)) return;
    setOpen(o);
    props.onToggle?.(o);
  };
  const found = () => set(true);
  return (
    <>
      <Dynamic
        component={`h${props.level}`}
        class={props.headingClass}
        ref={props.headingRef}
      >
        <button
          type="button"
          class="disclosure-button"
          {...props.buttonAttrs}
          aria-expanded={open()}
          aria-controls={id}
          onClick={() => set(!untrack(open))}
        >
          {props.title}
        </button>
      </Dynamic>
      <div
        id={id}
        class={
          props.panelClass === undefined
            ? panelClass
            : `${panelClass} ${props.panelClass}`
        }
        ref={(el) => {
          // The attribute, not the property: some DOMs make the
          // property a boolean.
          createRenderEffect(() => {
            if (open()) el.removeAttribute("hidden");
            else el.setAttribute("hidden", untilFound() ? "until-found" : "");
          });
          el.addEventListener("beforematch", found);
          onCleanup(() => el.removeEventListener("beforematch", found));
        }}
      >
        {props.children}
      </div>
    </>
  );
}

// Opens every closed panel around el, outermost last, by clicking its
// button (so the state stays in sync). From el's panel up: a bundle
// landed on never opens itself (D-405), its panel is inside it.
export function openEnclosing(el: Element): void {
  for (
    let p = el.closest(`.${panelClass}`);
    p !== null;
    p = p.parentElement?.closest(`.${panelClass}`) ?? null
  ) {
    if (!p.hasAttribute("hidden")) continue;
    p.parentElement
      ?.querySelector<HTMLButtonElement>(
        `:scope > * > button[aria-controls="${p.id}"]`,
      )
      ?.click();
  }
}

// The button of the disclosure right inside el (a wrapper), if any.
export function buttonIn(el: Element): HTMLButtonElement | null {
  return el.querySelector<HTMLButtonElement>(
    `:scope > * > button[aria-controls]`,
  );
}
