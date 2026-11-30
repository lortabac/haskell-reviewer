// The revisions button and popover in the header (D-363).
import { afterEach, describe, expect, it, vi } from "vitest";
import { stubFetch } from "../../test/fixtures";
import { mountAppAt, unmountApp } from "../../test/mount";
import { diffSession, worktreeSession } from "../../test/sessions";
import type { Session } from "../api/session";
import { revisionsText } from "./RevisionInfo";

function mount(session: Session): HTMLElement {
  stubFetch({});
  return mountAppAt("/tok/", undefined, undefined, null, session);
}

afterEach(() => {
  unmountApp();
  vi.unstubAllGlobals();
});

const button = (root: HTMLElement) =>
  root.querySelector<HTMLButtonElement>("header .rev-button");
const popup = (root: HTMLElement) =>
  root.querySelector<HTMLElement>("header .rev-popup");

// Each line of the popover, spaces as one.
const lines = (root: HTMLElement) =>
  [...(popup(root)?.querySelectorAll(".rev-line") ?? [])].map((e) =>
    e.textContent.replace(/\s+/g, " ").trim(),
  );

const copies = (root: HTMLElement) =>
  [...(popup(root)?.querySelectorAll("button.copy-button") ?? [])].map((b) =>
    b.getAttribute("aria-label"),
  );

// The diff branch, so a spread keeps its type.
const d = diffSession as Extract<Session, { mode: "diff" }>;

const hex40 = "0123456789abcdef0123456789abcdef01234567";

describe("revisionsText", () => {
  it("the spec as typed; the working tree added when it is head", () => {
    expect(revisionsText("a..b", d.head)).toBe("a..b");
    const w = worktreeSession as Extract<Session, { mode: "diff" }>;
    expect(revisionsText("HEAD", w.head)).toBe("HEAD..worktree");
  });
});

describe("RevisionInfo", () => {
  it("browse mode: nothing", () => {
    stubFetch({});
    const root = mountAppAt("/tok/");
    expect(root.querySelector("header .revisions")).toBeNull();
  });

  it("the button: the spec, its name, closed", () => {
    const root = mount(diffSession);
    const b = button(root);
    expect(b?.querySelector(".rev-text")?.textContent).toBe("main..feature");
    expect(b?.getAttribute("aria-label")).toBe("Revisions: main..feature");
    expect(b?.getAttribute("aria-expanded")).toBe("false");
    expect(b?.getAttribute("aria-controls")).toBe(popup(root)?.id);
    expect(popup(root)?.hidden).toBe(true);
  });

  it("a click opens the popover: spec, both ends, full hashes", () => {
    const root = mount(diffSession);
    button(root)?.click();
    expect(button(root)?.getAttribute("aria-expanded")).toBe("true");
    expect(popup(root)?.hidden).toBe(false);
    expect(lines(root)).toEqual([
      "Diff main..feature",
      `base: main ${"a".repeat(40)}`,
      `head: feature ${"b".repeat(40)}`,
    ]);
    expect(copies(root)).toEqual([
      "Copy base commit hash",
      "Copy head commit hash",
    ]);
    button(root)?.click();
    expect(popup(root)?.hidden).toBe(true);
  });

  it("Esc closes it, focus back on the button", () => {
    const root = mount(diffSession);
    button(root)?.click();
    const copy = popup(root)?.querySelector<HTMLElement>("button");
    copy?.focus();
    const e = new KeyboardEvent("keydown", {
      key: "Escape",
      bubbles: true,
      cancelable: true,
    });
    copy?.dispatchEvent(e);
    expect(e.defaultPrevented).toBe(true);
    expect(popup(root)?.hidden).toBe(true);
    expect(document.activeElement).toBe(button(root));
  });

  it("a press outside closes it", () => {
    const root = mount(diffSession);
    button(root)?.click();
    root
      .querySelector("main")
      ?.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    expect(popup(root)?.hidden).toBe(true);
  });

  it("three dots, one merge base: no count", () => {
    const root = mount({ ...d, spec: "main...feature", mergeBases: 1 });
    expect(lines(root)[1]).toBe(
      `base: merge base of main and feature ${"a".repeat(40)}`,
    );
  });

  it("three dots, two merge bases: (1 of 2)", () => {
    const root = mount({ ...d, mergeBases: 2 });
    expect(lines(root)[1]).toBe(
      `base: merge base of main and feature (1 of 2) ${"a".repeat(40)}`,
    );
  });

  it("working tree: the label, no head hash, no head copy", () => {
    const root = mount({
      mode: "diff",
      spec: "HEAD~1",
      base: { label: "HEAD~1", commit: "c".repeat(40) },
      head: { label: "working tree", commit: null },
      mergeBases: null,
    });
    expect(button(root)?.getAttribute("aria-label")).toBe(
      "Revisions: HEAD~1..worktree",
    );
    expect(lines(root)).toEqual([
      "Diff HEAD~1",
      `base: HEAD~1 ${"c".repeat(40)}`,
      "head: working tree",
    ]);
    expect(copies(root)).toEqual(["Copy base commit hash"]);
  });

  it("copy writes the full hash", () => {
    const writeText = vi.fn(() => Promise.resolve());
    vi.stubGlobal("navigator", { clipboard: { writeText } });
    const root = mount({ ...d, head: { label: "feature", commit: hex40 } });
    button(root)?.click();
    popup(root)
      ?.querySelector<HTMLButtonElement>(
        'button[aria-label="Copy head commit hash"]',
      )
      ?.click();
    expect(writeText).toHaveBeenCalledWith(hex40);
  });
});
