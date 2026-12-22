import { Router, Route } from "@solidjs/router";
import { render } from "solid-js/web";
import { afterEach, describe, expect, it, vi } from "vitest";
import { defaultPrefs } from "../api/prefs";
import { PrefsProvider } from "../prefs/store";
import {
  type KeysApi,
  KeysProvider,
  useCopyLocation,
  useKeys,
  type LocationText,
} from "./KeysProvider";

// KeysApi.copyLocation: true only when text went to the clipboard.
let dispose: (() => void) | undefined;
afterEach(() => {
  dispose?.();
  dispose = undefined;
  document.body.replaceChildren();
  vi.unstubAllGlobals();
});

function mount(loc: (() => LocationText | undefined) | undefined): KeysApi {
  history.replaceState(null, "", "/a");
  const root = document.createElement("div");
  document.body.append(root);
  let api: KeysApi | undefined;
  function Page() {
    if (loc !== undefined) useCopyLocation(loc);
    api = useKeys();
    return <div />;
  }
  dispose = render(
    () => (
      <PrefsProvider initial={defaultPrefs}>
        <Router root={(p) => <KeysProvider>{p.children}</KeysProvider>}>
          <Route path="*" component={Page} />
        </Router>
      </PrefsProvider>
    ),
    root,
  );
  if (api === undefined) throw new Error("no keys");
  return api;
}

describe("KeysApi.copyLocation", () => {
  it("true when the text is copied", async () => {
    const writeText = vi.fn(() => Promise.resolve());
    vi.stubGlobal("navigator", { clipboard: { writeText } });
    const api = mount(() => "a.hs:1");
    expect(await api.copyLocation()).toBe(true);
    expect(writeText).toHaveBeenCalledWith("a.hs:1");
  });

  it("false when the clipboard is blocked", async () => {
    vi.stubGlobal("navigator", {
      clipboard: { writeText: () => Promise.reject(new Error("no")) },
    });
    const api = mount(() => "a.hs:1");
    expect(await api.copyLocation()).toBe(false);
  });

  it("false for a { say } location", async () => {
    const api = mount(() => ({ say: "Nothing here." }));
    expect(await api.copyLocation()).toBe(false);
  });

  it("false with no location", async () => {
    const api = mount(undefined);
    expect(await api.copyLocation()).toBe(false);
  });
});
