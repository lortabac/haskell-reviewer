// A wide font, the same on every machine (headerLayout,
// toolbarLayout). CI's Ubuntu runners draw --font-sans with DejaVu
// Sans, wider than the Noto Sans of a dev machine, so a row that fits
// here may wrap there.
import type { Page } from "@playwright/test";

// The letter-spacing is set so that a probe, "DocsSourceDiff" in bold (the view switch's
// labels, as wide as their bold copies), is as wide as DejaVu Sans
// Bold makes it on the Ubuntu CI runners (measured on the old views
// slot, before D-419: 187.2 px at 1024 minus padding, borders and
// gaps: 137.2 px). 0 when the page's own
// font is already that wide. A CSSOM write: the CSP blocks a style
// attribute or tag.
const wideProbe = "DocsSourceDiff";
const wideTarget = 137.2;

// Sets the letter-spacing on `on` (default the header) and gives it in
// px. The probe is measured inside `on`, in its font size, and the
// target scales with that size (137.2 is for 16px).
export function widen(page: Page, on = ".frame-header"): Promise<number> {
  return page.evaluate(
    ([text, target, sel]) => {
      const el = document.querySelector<HTMLElement>(sel);
      if (el === null) throw new Error(`no ${sel}`);
      const probe = document.createElement("span");
      probe.textContent = text;
      /* eslint-disable no-restricted-syntax -- test only, see above */
      probe.style.setProperty("font-weight", "600");
      probe.style.setProperty("white-space", "nowrap");
      // Out of flow: shrink-to-fit even in a flex column (#main).
      probe.style.setProperty("position", "absolute");
      probe.style.setProperty("visibility", "hidden");
      probe.style.setProperty("letter-spacing", "0");
      el.append(probe);
      const w = probe.getBoundingClientRect().width;
      const scale = parseFloat(getComputedStyle(probe).fontSize) / 16;
      probe.remove();
      const ls = Math.max(0, (target * scale - w) / text.length);
      el.style.setProperty("letter-spacing", `${ls}px`);
      /* eslint-enable no-restricted-syntax */
      return ls;
    },
    [wideProbe, wideTarget, on] as const,
  );
}
