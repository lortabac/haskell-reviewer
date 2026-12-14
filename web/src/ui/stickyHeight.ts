// Keeps a CSS variable on a host at an element's height: the offsets
// of sticky headings (D-401). One ResizeObserver for the page. Without
// one (jsdom) it does nothing and the CSS fallbacks apply.
import { setVar } from "./cssom";

interface Target {
  host: HTMLElement;
  name: string;
}

const targets = new Map<Element, Target>();
let observer: ResizeObserver | undefined;

// Gives the cleanup.
export function trackHeight(
  el: HTMLElement,
  host: HTMLElement,
  name: string,
): () => void {
  if (typeof ResizeObserver === "undefined") return () => {};
  observer ??= new ResizeObserver((rs) => {
    // The observer's size: no layout read after a write.
    for (const r of rs) {
      const t = targets.get(r.target);
      const h = r.borderBoxSize[0]?.blockSize;
      if (t !== undefined && h !== undefined) setVar(t.host, t.name, `${h}px`);
    }
  });
  targets.set(el, { host, name });
  observer.observe(el, { box: "border-box" });
  return () => {
    observer?.unobserve(el);
    targets.delete(el);
  };
}

// A group closed from its stuck heading: the page shrinks above the
// view and the heading goes off the top. Bring it back.
// el: the section; open: its state now.
export function keepClosedInView(el: HTMLElement, open: boolean): void {
  if (!open && el.getBoundingClientRect().top < 0)
    el.scrollIntoView({ block: "start" });
}
