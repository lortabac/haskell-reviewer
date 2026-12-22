// The project name, a link to Home (D-424).
import { afterEach, describe, expect, it, vi } from "vitest";
import { fixture, stubFetch } from "../../test/fixtures";
import { mountAppAt, unmountApp } from "../../test/mount";

afterEach(() => {
  unmountApp();
  vi.restoreAllMocks();
});

const link = () =>
  document.querySelector<HTMLAnchorElement>('header [data-slot="name"]');

function mount(path: string): void {
  stubFetch({ "/tok/api/files/tree": [200, fixture("files")] });
  mountAppAt(path);
}

describe("HomeLink", () => {
  it("is a link to Home with the name, the icon and a tip", () => {
    mount("/tok/docs/tree/A");
    const a = link();
    expect(a?.tagName).toBe("A");
    expect(a?.getAttribute("href")).toBe("/tok");
    expect(a?.getAttribute("aria-current")).toBeNull();
    expect(a?.dataset.tip).toBe("Home");
    expect(a?.querySelector(".app-name-text")?.textContent).toBe(
      "haskell-reviewer",
    );
    expect(a?.querySelector("svg")?.getAttribute("aria-hidden")).toBe("true");
    expect(a?.querySelector(".sr-only")?.textContent).toBe("Home");
  });

  it("is the current page on Home", () => {
    mount("/tok/");
    expect(link()?.getAttribute("aria-current")).toBe("page");
  });

  it("a click from a docs page goes to Home", async () => {
    mount("/tok/docs/tree/A");
    link()?.click();
    await vi.waitFor(() => {
      expect(window.location.pathname).toBe("/tok");
      expect(document.querySelector("h1")?.textContent).toBe("Home");
    });
  });

  it("a click on Home does nothing", async () => {
    mount("/tok/");
    const len = window.history.length;
    link()?.click();
    await new Promise((r) => setTimeout(r, 20));
    expect(window.history.length).toBe(len);
    expect(window.location.pathname).toBe("/tok/");
  });

  it("a bad %-escape in the URL doesn't break it", () => {
    mount("/tok/docs/tree/%E0");
    expect(link()?.getAttribute("href")).toBe("/tok");
  });
});
