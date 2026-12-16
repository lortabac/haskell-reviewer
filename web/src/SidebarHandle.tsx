// The handle on the sidebar's edge (D-417): drag it, or focus it and
// use the keys. A separator with values in rem. While it moves we only
// set --sidebar-width on the frame; the pref is saved when the drag
// ends, or half a second after the last key.
import {
  createEffect,
  createSignal,
  type JSX,
  on,
  onCleanup,
  onMount,
} from "solid-js";
import {
  clampRem,
  defaultRem,
  fromDrag,
  maxRem,
  minRem,
  round16,
  stepRem,
} from "./sidebarWidth";
import { setVar } from "./ui/cssom";

// Keys are saved this long after the last one.
export const keySaveMs = 500;

// A drag starts after this many CSS px: a tap that drifts a little
// (touch, pen) is not a drag.
export const deadZonePx = 4;

function remPx(): number {
  const px = Number.parseFloat(
    getComputedStyle(document.documentElement).fontSize,
  );
  return px > 0 ? px : 16;
}

// "22.5 rem".
function remText(rem: number): string {
  return `${String(Math.round(rem * 100) / 100)} rem`;
}

export function SidebarHandle(props: {
  frame: () => HTMLElement | undefined;
  // The sidebar's id (Frame.tsx's sidebarId).
  sidebar: string;
  // The saved width.
  width: number;
  // The sidebar is hidden (t): nothing to measure then.
  hidden?: boolean;
  onChange: (rem: number) => void;
}): JSX.Element {
  let handle!: HTMLDivElement;
  // What the handle reads out. Measured when it can be; the saved width
  // until then (and in tests, with no layout).
  const [now, setNow] = createSignal<number>();
  const [max, setMax] = createSignal<number>();

  const nav = (): HTMLElement | null => document.getElementById(props.sidebar);
  const maxNow = (): number => {
    const f = props.frame();
    return f === undefined || f.clientWidth === 0
      ? Number.POSITIVE_INFINITY
      : maxRem(f.clientWidth, remPx());
  };
  // The width on screen, in rem, to 1/16 and within the max.
  const shown = (): number => {
    const w = nav()?.getBoundingClientRect().width ?? 0;
    return w > 0 ? Math.min(round16(w / remPx()), maxNow()) : props.width;
  };
  const measure = (): void => {
    const m = maxNow();
    setMax(Number.isFinite(m) ? round16(m) : undefined);
    setNow(shown());
  };
  // Shows a width now, without saving it.
  const show = (rem: number): void => {
    const f = props.frame();
    if (f !== undefined) setVar(f, "--sidebar-width", `${String(rem)}rem`);
    setNow(rem);
  };

  // Measured on resize, on focus, and when the saved width changes or
  // the sidebar shows again. Not a ResizeObserver: the header's one
  // (Frame.tsx) writes --header-height in its callback, which resizes
  // the sidebar, and WebKit then reports a loop.
  onMount(() => {
    measure();
    window.addEventListener("resize", measure);
    // A reload or a closed tab within the key pause: save now.
    window.addEventListener("pagehide", flush);
    onCleanup(() => {
      window.removeEventListener("resize", measure);
      window.removeEventListener("pagehide", flush);
    });
  });
  createEffect(
    on(
      () => [props.width, props.hidden],
      () => {
        const id = requestAnimationFrame(measure);
        onCleanup(() => cancelAnimationFrame(id));
      },
      { defer: true },
    ),
  );

  // Keys: saved after a pause, and on blur.
  let pending: number | undefined;
  let timer: ReturnType<typeof setTimeout> | undefined;
  const flush = (): void => {
    if (timer !== undefined) clearTimeout(timer);
    timer = undefined;
    if (pending !== undefined) props.onChange(pending);
    pending = undefined;
  };
  onCleanup(flush);
  const onKeyDown = (e: KeyboardEvent): void => {
    if (e.altKey || e.ctrlKey || e.metaKey || drag !== undefined) return;
    const m = maxNow();
    let next: number;
    switch (e.key) {
      case "ArrowLeft":
        next = stepRem(shown(), -1, e.shiftKey, m);
        break;
      case "ArrowRight":
        next = stepRem(shown(), 1, e.shiftKey, m);
        break;
      case "Home":
        next = minRem;
        break;
      case "End":
        next = Number.isFinite(m) ? round16(m) : props.width;
        break;
      default:
        return;
    }
    e.preventDefault();
    show(next);
    pending = next;
    if (timer !== undefined) clearTimeout(timer);
    timer = setTimeout(flush, keySaveMs);
  };

  // Dragging. One frame per move at most.
  let drag:
    | { id: number; startX: number; start: number; x: number; moved: boolean }
    | undefined;
  let frameReq: number | undefined;
  const html = document.documentElement;
  const stop = (save: boolean): void => {
    const d = drag;
    if (d === undefined) return;
    drag = undefined;
    if (frameReq !== undefined) cancelAnimationFrame(frameReq);
    frameReq = undefined;
    html.removeAttribute("data-resizing");
    document.removeEventListener("keydown", onEscape, true);
    if (handle.hasPointerCapture(d.id)) handle.releasePointerCapture(d.id);
    // Only a real move counts: a click or a tap must not save the
    // width on screen over the saved one (a narrow window shows less).
    const to = fromDrag(d.start, d.x - d.startX, remPx(), maxNow());
    if (save && d.moved && to !== d.start) {
      show(to);
      props.onChange(to);
    } else show(props.width);
    measure();
  };
  const onEscape = (e: KeyboardEvent): void => {
    if (e.key !== "Escape") return;
    e.preventDefault();
    e.stopPropagation();
    stop(false);
  };
  onCleanup(() => stop(false));
  const onPointerDown = (e: PointerEvent): void => {
    if (e.button !== 0 || !e.isPrimary) return;
    // No text selection. Focus stays where it was: a focus() here
    // makes Chromium show the keyboard ring after a drag.
    e.preventDefault();
    flush();
    drag = {
      id: e.pointerId,
      startX: e.clientX,
      start: shown(),
      x: e.clientX,
      moved: false,
    };
    handle.setPointerCapture(e.pointerId);
    html.setAttribute("data-resizing", "");
    document.addEventListener("keydown", onEscape, true);
  };
  const onPointerMove = (e: PointerEvent): void => {
    if (drag === undefined || e.pointerId !== drag.id) return;
    drag.x = e.clientX;
    if (Math.abs(drag.x - drag.startX) >= deadZonePx) drag.moved = true;
    if (!drag.moved || frameReq !== undefined) return;
    frameReq = requestAnimationFrame(() => {
      frameReq = undefined;
      if (drag === undefined) return;
      show(fromDrag(drag.start, drag.x - drag.startX, remPx(), maxNow()));
    });
  };
  const onDoubleClick = (): void => {
    pending = undefined;
    flush();
    show(defaultRem);
    props.onChange(defaultRem);
  };

  const valueNow = (): number => {
    const n = now() ?? props.width;
    const m = max();
    return m === undefined ? n : clampRem(n, m);
  };
  return (
    <div
      ref={(el) => (handle = el)}
      class="frame-sidebar-handle"
      role="separator"
      aria-orientation="vertical"
      aria-label="Sidebar width"
      aria-controls={props.sidebar}
      tabindex="0"
      aria-valuemin={minRem}
      aria-valuemax={max()}
      aria-valuenow={valueNow()}
      aria-valuetext={remText(valueNow())}
      data-tip="Drag to resize. Double-click: default width."
      onKeyDown={onKeyDown}
      onFocus={measure}
      onBlur={flush}
      onPointerDown={onPointerDown}
      onPointerMove={onPointerMove}
      onPointerUp={() => stop(true)}
      onPointerCancel={() => stop(false)}
      onLostPointerCapture={() => stop(true)}
      onDblClick={onDoubleClick}
    />
  );
}
