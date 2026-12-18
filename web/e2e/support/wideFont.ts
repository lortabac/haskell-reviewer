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
// px. The probe is measured in the header's font.
export function widen(page: Page, on = ".frame-header"): Promise<number> {
  return page.evaluate(
    ([text, target, sel]) => {
      const header = document.querySelector<HTMLElement>(".frame-header");
      const el = document.querySelector<HTMLElement>(sel);
      if (header === null) throw new Error("no header");
      if (el === null) throw new Error(`no ${sel}`);
      const probe = document.createElement("span");
      probe.textContent = text;
      /* eslint-disable no-restricted-syntax -- test only, see above */
      probe.style.setProperty("font-weight", "600");
      probe.style.setProperty("white-space", "nowrap");
      probe.style.setProperty("letter-spacing", "0");
      header.append(probe);
      const w = probe.getBoundingClientRect().width;
      probe.remove();
      const ls = Math.max(0, (target - w) / text.length);
      el.style.setProperty("letter-spacing", `${ls}px`);
      /* eslint-enable no-restricted-syntax */
      return ls;
    },
    [wideProbe, wideTarget, on] as const,
  );
}
