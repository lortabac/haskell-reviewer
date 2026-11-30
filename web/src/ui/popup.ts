// A popup under a button (D-364): the revisions popover and the menus.
// The wrapper holds the button and then the panel, so Tab goes from
// one to the other. While open:
// - a press outside the wrapper closes it (focus stays where it went);
// - Esc anywhere closes it, focus back to the button if it was inside
//   (preventDefault: the dispatcher's Esc leaves it alone). Listened
//   for on the document: Safari doesn't focus a clicked button;
// - focus leaving the wrapper closes it;
// - a change of the window's width closes it (its place would be
//   wrong). Not a height-only resize: phones fire those when their
//   toolbar hides during a scroll;
// - the wrapper has data-popup-open: the dispatcher's single keys skip
//   it, and the button's tip is off (header.css).
// The panel sits under the button, moved sideways when it would leave
// the window (--popup-shift).
import { type Accessor, createSignal, onCleanup } from "solid-js";
import { setVar } from "./cssom";

export interface Popup {
  open: Accessor<boolean>;
  show: () => void;
  // Focus stays where it is.
  close: () => void;
  // Focus goes back to the button if it was in the wrapper.
  closeToButton: () => void;
  // Call once, when all three are in the DOM (onMount).
  attach: (wrap: HTMLElement, button: HTMLElement, panel: HTMLElement) => void;
}

// Keep this far from the window's edges.
const margin = 8;

export function createPopup(): Popup {
  const [open, setOpen] = createSignal(false);
  let wrap: HTMLElement | undefined;
  let button: HTMLElement | undefined;
  let panel: HTMLElement | undefined;
  let frame = 0;

  const outside = (e: Event): void => {
    if (e.target instanceof Node && wrap?.contains(e.target) === true) return;
    close();
  };

  const onKey = (e: KeyboardEvent): void => {
    // 229: Safari's end of a composition.
    if (e.key !== "Escape" || e.isComposing || e.keyCode === 229) return;
    // A modal dialog over the page (the ? overlay): its Esc.
    if (e.target instanceof Element && e.target.closest("dialog[open]")) return;
    // One Esc closes one thing: not also the find bar or the search box
    // where focus is.
    e.preventDefault();
    e.stopPropagation();
    closeToButton();
  };

  // The window's width when it opened.
  let width = 0;
  const onResize = (): void => {
    if (window.innerWidth !== width) closeToButton();
  };

  const place = (): void => {
    if (panel === undefined) return;
    const p = panel;
    setVar(p, "--popup-shift", "0px");
    cancelAnimationFrame(frame);
    frame = requestAnimationFrame(() => {
      const r = p.getBoundingClientRect();
      const width = document.documentElement.clientWidth;
      let dx = 0;
      if (r.right > width - margin) dx = width - margin - r.right;
      if (r.left + dx < margin) dx = margin - r.left;
      setVar(p, "--popup-shift", `${Math.round(dx)}px`);
    });
  };

  // Capture keydown: before the dispatcher, a bubbling document
  // listener.
  const listen = (on: boolean): void => {
    if (on) {
      document.addEventListener("pointerdown", outside, true);
      document.addEventListener("keydown", onKey, true);
      window.addEventListener("resize", onResize);
    } else {
      document.removeEventListener("pointerdown", outside, true);
      document.removeEventListener("keydown", onKey, true);
      window.removeEventListener("resize", onResize);
    }
  };

  const show = (): void => {
    if (open()) return;
    setOpen(true);
    wrap?.setAttribute("data-popup-open", "");
    width = window.innerWidth;
    listen(true);
    place();
  };

  const hide = (back: boolean): void => {
    if (!open()) return;
    // Before the panel hides, or focus drops to body.
    if (back && wrap?.contains(document.activeElement) === true) {
      button?.focus();
    }
    setOpen(false);
    wrap?.removeAttribute("data-popup-open");
    listen(false);
    cancelAnimationFrame(frame);
  };
  const close = () => hide(false);
  const closeToButton = () => hide(true);

  onCleanup(() => {
    listen(false);
    cancelAnimationFrame(frame);
  });

  // WebKit doesn't focus a clicked button: no relatedTarget then, and
  // the outside press does the closing.
  const onFocusOut = (e: FocusEvent): void => {
    const to = e.relatedTarget;
    if (to instanceof Node && wrap?.contains(to) === false) close();
  };

  return {
    open,
    show,
    close,
    closeToButton,
    attach: (w, b, p) => {
      wrap = w;
      button = b;
      panel = p;
      w.addEventListener("focusout", onFocusOut);
      onCleanup(() => w.removeEventListener("focusout", onFocusOut));
    },
  };
}
