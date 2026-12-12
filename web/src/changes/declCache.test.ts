import { describe, expect, it, vi } from "vitest";
import type { DeclAnswer } from "../api/changes";
import type { Result } from "../api/client";
import { createDeclCache } from "./declCache";

const ok: Result<DeclAnswer> = { kind: "not-found" };

describe("createDeclCache (D-404)", () => {
  it("one fetch per generation and URL", async () => {
    const get = vi.fn(() => Promise.resolve(ok));
    const fetch = createDeclCache(get);
    await fetch("/a", 1);
    await fetch("/a", 1);
    expect(get).toHaveBeenCalledTimes(1);
    await fetch("/a", 2);
    await fetch("/b", 2);
    expect(get).toHaveBeenCalledTimes(3);
  });

  it("past max, the least recently used goes", async () => {
    const get = vi.fn(() => Promise.resolve(ok));
    const fetch = createDeclCache(get, 2);
    await fetch("/a", 1);
    await fetch("/b", 1);
    await fetch("/a", 1); // a is newer than b now
    await fetch("/c", 1); // b goes
    expect(get).toHaveBeenCalledTimes(3);
    await fetch("/a", 1);
    expect(get).toHaveBeenCalledTimes(3);
    await fetch("/b", 1);
    expect(get).toHaveBeenCalledTimes(4);
  });

  it("a pending answer isn't kept", async () => {
    const get = vi.fn(() =>
      Promise.resolve<Result<DeclAnswer>>({
        kind: "ok",
        value: { generation: 1, kind: "pending", ready: 1, total: 2 },
      }),
    );
    const fetch = createDeclCache(get);
    await fetch("/a", 1);
    await fetch("/a", 1);
    expect(get).toHaveBeenCalledTimes(2);
  });

  it("an error isn't kept", async () => {
    const get = vi.fn(() =>
      Promise.resolve<Result<DeclAnswer>>({ kind: "error", message: "x" }),
    );
    const fetch = createDeclCache(get);
    await fetch("/a", 1);
    await fetch("/a", 1);
    expect(get).toHaveBeenCalledTimes(2);
  });
});
