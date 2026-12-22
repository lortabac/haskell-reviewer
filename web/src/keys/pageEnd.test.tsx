import { Route, Router } from "@solidjs/router";
import { render } from "solid-js/web";
import { afterEach, describe, expect, it, vi } from "vitest";
import { defaultPrefs } from "../api/prefs";
import { PrefsProvider } from "../prefs/store";
import { KeysProvider, KeysStatus } from "./KeysProvider";

// g g / G on a page with no view handler: the h1, or the bottom.
let dispose: (() => void) | undefined;

afterEach(() => {
  dispose?.();
  dispose = undefined;
  document.body.replaceChildren();
  vi.restoreAllMocks();
});

function mount() {
  history.replaceState(null, "", "/a");
  const root = document.createElement("div");
  document.body.append(root);
  dispose = render(
    () => (
      <PrefsProvider initial={defaultPrefs}>
        <Router
          root={(p) => (
            <KeysProvider>
              <KeysStatus />
              {p.children}
            </KeysProvider>
          )}
        >
          <Route
            path="*"
            component={() => (
              <main id="main">
                <h1 tabindex="-1">Title</h1>
                <button id="b">b</button>
              </main>
            )}
          />
        </Router>
      </PrefsProvider>
    ),
    root,
  );
}

const press = (key: string, shiftKey = false) =>
  document.getElementById("b")?.dispatchEvent(
    new KeyboardEvent("keydown", {
      key,
      code: `Key${key.toUpperCase()}`,
      shiftKey,
      bubbles: true,
      cancelable: true,
    }),
  );
const said = () => document.querySelector(".keys-status")?.textContent;

describe("g g and G on a plain page", () => {
  it("g g: focus on the h1, page at the top, no words", () => {
    const to = vi.spyOn(window, "scrollTo").mockImplementation(() => undefined);
    mount();
    document.getElementById("b")?.focus();
    press("g");
    press("g");
    expect(document.activeElement?.tagName).toBe("H1");
    expect(to).toHaveBeenCalledWith({ top: 0 });
    expect(said()).toBe("");
  });

  it("G: scrolls down, focus stays, says it", async () => {
    const to = vi.spyOn(window, "scrollTo").mockImplementation(() => undefined);
    mount();
    document.getElementById("b")?.focus();
    press("G", true);
    expect(document.activeElement?.id).toBe("b");
    expect(to).toHaveBeenCalledTimes(1);
    await vi.waitFor(() => expect(said()).toBe("Bottom of the page."));
  });
});
