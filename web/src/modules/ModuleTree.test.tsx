import { createSignal } from "solid-js";
import { render } from "solid-js/web";
import { afterEach, describe, expect, it, vi } from "vitest";
import { fixture, stubFetch } from "../../test/fixtures";
import { mountAppAt, unmountApp } from "../../test/mount";
import {
  decodeModuleTree,
  type ModuleChange,
  type ModuleEntry,
  type ModuleTree as Tree,
} from "../api/modules";
import { componentKey, packageKey, prefixKey } from "./keys";
import { type Current, ModuleTree } from "./ModuleTree";
import { indexRefs, indexSources } from "./store";
import { changedModules, type ModuleFilter, unionModules } from "./union";

// Mounts the app with a module tree, and waits for the tree.
async function panel(name: string, at = "/tok"): Promise<HTMLElement> {
  stubFetch({
    "/tok/api/files/tree": [200, fixture("files")],
    "/tok/api/modules/tree": [200, fixture(name)],
  });
  const p = mountAppAt(at).querySelector<HTMLElement>("nav .modules-panel");
  if (p === null) throw new Error("no modules panel");
  await vi.waitFor(() => {
    expect(p.querySelector(".module-tree")).not.toBeNull();
  });
  return p;
}

function button(p: HTMLElement, name: string): HTMLButtonElement {
  const b = [...p.querySelectorAll("button")].find(
    (el) => el.textContent === name,
  );
  if (b === undefined) throw new Error(`no button ${name}`);
  return b;
}

// An element's text without the parts that match sel.
function textBut(el: Element | null | undefined, sel: string): string {
  const c = el?.cloneNode(true);
  if (!(c instanceof HTMLElement)) return "";
  for (const x of c.querySelectorAll(sel)) x.remove();
  return c.textContent;
}

// The accessible name, near enough: aria-label, else the parts
// aria-labelledby names, else the text; aria-hidden parts left out.
function accName(el: Element): string {
  const label = el.getAttribute("aria-label");
  if (label !== null) return label;
  const ids = el.getAttribute("aria-labelledby");
  const text = (n: Element | null) => textBut(n, '[aria-hidden="true"]');
  const raw =
    ids === null
      ? text(el)
      : ids
          .split(" ")
          .map((id) => text(document.getElementById(id)))
          .join(" ");
  return raw.replace(/\s+/g, " ").trim();
}

// Direct children of a group's list, as text (not the hidden names).
function items(b: HTMLElement): string[] {
  const ul = b.parentElement?.querySelector(":scope > ul");
  return [...(ul?.children ?? [])].map((li) => textBut(li, "[hidden]"));
}

// A link by its accessible name.
function link(p: HTMLElement, name: string): HTMLAnchorElement | undefined {
  return [...p.querySelectorAll("a")].find((a) => accName(a) === name);
}

let dispose: (() => void) | undefined;
let setCurrent: (c: Current | string | undefined) => void = () => undefined;

const asCurrent = (c: Current | string | undefined): Current | undefined =>
  typeof c === "string" ? { kind: "path", path: c } : c;

// Renders the tree alone, with a current file (a path) or module we can
// change.
function mountTree(tree: Tree, start?: Current | string): HTMLElement {
  const root = document.createElement("div");
  document.body.append(root);
  const [current, set] = createSignal(asCurrent(start));
  setCurrent = (c) => set(asCurrent(c));
  const bySource = indexSources(tree);
  const byRef = indexRefs(tree);
  dispose = render(
    () => (
      <ModuleTree
        view={unionModules(tree, undefined, "tree")}
        side="tree"
        bySource={bySource}
        byRef={byRef}
        current={current()}
        docsHref={(s, r) => `/tok/docs/${s}/${r}`}
        srcHref={(s, p) => `/tok/src/${s}/${p}`}
      />
    ),
    root,
  );
  return root;
}

afterEach(() => {
  dispose?.();
  dispose = undefined;
  unmountApp();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

describe("ModuleTree", () => {
  it("top level: packages, broken, other files, all closed", async () => {
    const p = await panel("modules");
    const top = [...p.querySelectorAll(".module-tree > li")];
    expect(top.map((li) => textBut(li.firstElementChild, "[hidden]"))).toEqual([
      "pkg 0.1.0",
      "bad/bad.cabal broken",
      "Other files",
    ]);
    for (const b of p.querySelectorAll("button.tree-folder")) {
      expect(b.getAttribute("aria-expanded")).toBe("false");
    }
    // Only the broken package's link: modules render when opened.
    expect(p.querySelectorAll("a")).toHaveLength(1);
  });

  it("broken package: links the .cabal file, with the problem", async () => {
    const p = await panel("modules");
    const a = link(p, "bad/bad.cabal broken");
    expect(a?.getAttribute("href")).toBe("/tok/src/tree/bad/bad.cabal");
    expect(a?.closest("li")?.querySelector(".tree-problem")?.textContent).toBe(
      "can't parse: bad/bad.cabal:3:1: unexpected end of input",
    );
  });

  it("components, not buildable", async () => {
    const p = await panel("modules");
    const pkg = button(p, "pkg 0.1.0");
    pkg.click();
    expect(pkg.getAttribute("aria-expanded")).toBe("true");
    expect(items(pkg)).toEqual([
      "lib",
      "exe:app",
      "exe:outside",
      "test:spec",
      "test:detailed",
      "bench:slow not buildable",
    ]);
    expect(button(p, "bench:slow not buildable").textContent).toBe(
      "bench:slow not buildable",
    );
  });

  it("modules: sorted, markers, docs links, no source as text", async () => {
    const p = await panel("modules");
    button(p, "pkg 0.1.0").click();
    const lib = button(p, "lib");
    lib.click();
    expect(items(lib)).toEqual([
      "Foo",
      "Gen listed, no source (autogen)",
      "Gone listed, no source (file missing)",
      "Lexer generated (alex)",
      "Linked listed, no source (symlink)",
      "Lit",
      "Paths_pkg listed, no source (autogen)",
      "Sig signature",
    ]);
    expect(link(p, "Foo")?.getAttribute("href")).toBe("/tok/docs/tree/Foo");
    // Generated and preprocessed: docs too, the page says why.
    expect(link(p, "Lexer generated (alex)")?.getAttribute("href")).toBe(
      "/tok/docs/tree/Lexer",
    );
    expect(link(p, "Sig signature")?.getAttribute("href")).toBe(
      "/tok/docs/tree/Sig",
    );
    // No source: plain text, no link.
    const entries = [...p.querySelectorAll(".tree-entry")];
    expect(entries.map((e) => e.textContent)).toContain(
      "Paths_pkg listed, no source (autogen)",
    );
    for (const e of entries) expect(e.closest("a")).toBeNull();

    button(p, "exe:outside").click();
    expect(p.textContent).toContain("Main listed, no source (outside ROOT)");
    button(p, "test:spec").click();
    expect(
      link(p, "Main preprocessed (hspec-discover)")?.getAttribute("href"),
    ).toBe("/tok/docs/tree/pkg%3Atest%3Aspec%3AMain");
    button(p, "exe:app").click();
    expect(link(p, "Main")?.getAttribute("href")).toBe(
      "/tok/docs/tree/pkg%3Aexe%3Aapp%3AMain",
    );
  });

  it("other files: paths, boot marker, boot keeps the file link", async () => {
    const p = await panel("modules");
    const other = button(p, "Other files");
    other.click();
    expect(items(other)).toEqual([
      "pkg/src/Boot.hs-boot boot",
      "pkg/src/Lexer.hs",
      "scripts/Tool.hs",
      "scripts/build-docs.hs",
    ]);
    expect(link(p, "scripts/Tool.hs")?.getAttribute("href")).toBe(
      "/tok/docs/tree/Tool",
    );
    expect(link(p, "scripts/build-docs.hs")?.getAttribute("href")).toBe(
      "/tok/docs/tree/scripts/build-docs.hs",
    );
    expect(link(p, "pkg/src/Boot.hs-boot boot")?.getAttribute("href")).toBe(
      "/tok/src/tree/pkg/src/Boot.hs-boot",
    );
  });

  it("implicit package", async () => {
    const p = await panel("modules-implicit");
    const b = button(p, "Implicit package");
    b.click();
    expect(items(b)).toEqual([
      "Main.hs",
      "src/Data/Deep/Mod.hs",
      "src/Data/Deep/Mod.hs-boot boot",
    ]);
  });

  it("deep link: its groups are open, the module is current", async () => {
    const p = await panel("modules", "/tok/src/tree/pkg/src/Foo.hs");
    await vi.waitFor(() => {
      expect(p.querySelector('[aria-current="page"]')?.textContent).toBe("Foo");
    });
    expect(button(p, "pkg 0.1.0").getAttribute("aria-expanded")).toBe("true");
    expect(button(p, "lib").getAttribute("aria-expanded")).toBe("true");
    expect(button(p, "exe:app").getAttribute("aria-expanded")).toBe("false");
    expect(button(p, "Other files").getAttribute("aria-expanded")).toBe(
      "false",
    );
  });

  it.each(["Foo", "pkg%3Alib%3AFoo", "pkg:lib:Foo"])(
    "docs deep link by ref or id (%s): groups open, module current",
    async (ref) => {
      const p = await panel("modules", `/tok/docs/tree/${ref}`);
      await vi.waitFor(() => {
        expect(p.querySelector('[aria-current="page"]')?.textContent).toBe(
          "Foo",
        );
      });
      expect(button(p, "lib").getAttribute("aria-expanded")).toBe("true");
      expect(button(p, "exe:app").getAttribute("aria-expanded")).toBe("false");
    },
  );

  it("docs deep link to a loose module by path ref", async () => {
    const p = await panel("modules", "/tok/docs/tree/scripts/build-docs.hs");
    await vi.waitFor(() => {
      expect(p.querySelector('[aria-current="page"]')?.textContent).toBe(
        "scripts/build-docs.hs",
      );
    });
    expect(button(p, "Other files").getAttribute("aria-expanded")).toBe("true");
  });

  it("deep link to an other file opens Other files", async () => {
    const p = await panel("modules", "/tok/src/tree/scripts/Tool.hs");
    await vi.waitFor(() => {
      expect(p.querySelector('[aria-current="page"]')?.textContent).toBe(
        "scripts/Tool.hs",
      );
    });
    expect(button(p, "pkg 0.1.0").getAttribute("aria-expanded")).toBe("false");
  });

  it("names are text, links are encoded", async () => {
    const tree = {
      ...(fixture("modules-implicit") as Record<string, unknown>),
      other: [{ kind: "boot", path: "<b>x #.hs-boot" }],
    };
    stubFetch({
      "/tok/api/files/tree": [200, fixture("files")],
      "/tok/api/modules/tree": [200, tree],
    });
    const p = mountAppAt("/tok").querySelector<HTMLElement>(".modules-panel");
    if (p === null) throw new Error("no modules panel");
    await vi.waitFor(() => {
      expect(p.querySelector(".module-tree")).not.toBeNull();
    });
    button(p, "Implicit package").click();
    const a = p.querySelector(".module-tree a");
    expect(a?.textContent).toBe("<b>x #.hs-boot boot");
    expect(a?.querySelector("b")).toBeNull();
    expect(a?.getAttribute("href")).toBe(
      "/tok/src/tree/%3Cb%3Ex%20%23.hs-boot",
    );
  });
});

describe("ModuleTree alone", () => {
  const modules = decodeModuleTree(fixture("modules"));

  it("scrolls to the current module on a path change only", () => {
    const scroll = vi
      .spyOn(HTMLElement.prototype, "scrollIntoView")
      .mockImplementation(() => undefined);
    const root = mountTree(modules, "pkg/src/Foo.hs");
    expect(scroll).toHaveBeenCalledTimes(1);
    expect(scroll.mock.contexts[0]).toBe(link(root, "Foo"));
    // Close and reopen lib: no scroll.
    button(root, "lib").click();
    button(root, "lib").click();
    expect(scroll).toHaveBeenCalledTimes(1);
    // Another module in an open group: scroll.
    setCurrent("pkg/src/Sig.hsig");
    expect(scroll).toHaveBeenCalledTimes(2);
    // A module in a closed group: scroll once it is shown.
    setCurrent("pkg/app/Main.hs");
    expect(scroll).toHaveBeenCalledTimes(3);
    expect(scroll.mock.contexts[2]).toBe(link(root, "Main"));
    // Not in the tree: nothing opens, no scroll.
    setCurrent("README.md");
    expect(scroll).toHaveBeenCalledTimes(3);
  });

  it("a source in two components: the first group opens, both are current", () => {
    const shared = { kind: "module", path: "src/Foo.hs" } as const;
    const entry = (comp: string) => ({
      name: "Foo",
      id: `p:${comp}:Foo`,
      ref: `p:${comp}:Foo`,
      role: "other" as const,
      source: shared,
      change: null,
      settingsChanged: false,
    });
    const tree: Tree = {
      generation: 1,
      notices: [],
      packages: [
        {
          name: "p",
          version: "1",
          cabalFile: "p.cabal",
          components: [
            { name: "lib", buildable: true, modules: [entry("lib")] },
            { name: "test:t", buildable: true, modules: [entry("test:t")] },
          ],
        },
      ],
      broken: [],
      other: [],
      warnings: [],
    };
    const root = mountTree(tree, "src/Foo.hs");
    expect(button(root, "lib").getAttribute("aria-expanded")).toBe("true");
    expect(button(root, "test:t").getAttribute("aria-expanded")).toBe("false");
    button(root, "test:t").click();
    const current = [...root.querySelectorAll('[aria-current="page"]')];
    expect(current.map((a) => a.getAttribute("href"))).toEqual([
      "/tok/docs/tree/p:lib:Foo",
      "/tok/docs/tree/p:test:t:Foo",
    ]);
    // On a docs page: only that module.
    setCurrent({ kind: "ref", ref: "p:test:t:Foo" });
    const docs = [...root.querySelectorAll('[aria-current="page"]')];
    expect(docs.map((a) => a.getAttribute("href"))).toEqual([
      "/tok/docs/tree/p:test:t:Foo",
    ]);
  });

  it("current by ref scrolls to the module, by id too", () => {
    const scroll = vi
      .spyOn(HTMLElement.prototype, "scrollIntoView")
      .mockImplementation(() => undefined);
    const root = mountTree(modules, { kind: "ref", ref: "pkg:lib:Sig" });
    expect(scroll).toHaveBeenCalledTimes(1);
    expect(scroll.mock.contexts[0]).toBe(link(root, "Sig signature"));
    expect(link(root, "Sig signature")?.getAttribute("aria-current")).toBe(
      "page",
    );
    setCurrent({ kind: "ref", ref: "Nope" });
    expect(scroll).toHaveBeenCalledTimes(1);
    expect(root.querySelector('[aria-current="page"]')).toBeNull();
  });

  it("component keys can't clash on ':'", () => {
    const comp = (name: string, path: string) => ({
      name,
      buildable: true,
      modules: [
        {
          name: "M",
          id: name,
          ref: name,
          role: "other" as const,
          source: { kind: "module" as const, path },
          change: null,
          settingsChanged: false,
        },
      ],
    });
    const tree: Tree = {
      generation: 1,
      notices: [],
      packages: [
        {
          name: "a",
          version: "1",
          cabalFile: "a:b",
          components: [comp("c", "x.hs")],
        },
        {
          name: "b",
          version: "1",
          cabalFile: "a",
          components: [comp("b:c", "y.hs")],
        },
      ],
      broken: [],
      other: [],
      warnings: [],
    };
    const root = mountTree(tree);
    button(root, "a 1").click();
    button(root, "b 1").click();
    button(root, "c").click();
    expect(button(root, "b:c").getAttribute("aria-expanded")).toBe("false");
  });
});

// D-416: modules by the dots of their names.
describe("ModuleTree by name", () => {
  function mod(name: string, change: ModuleChange | null = null): ModuleEntry {
    return {
      name,
      id: `p:lib:${name}`,
      ref: name,
      role: "exposed",
      source: { kind: "module", path: `src/${name}.hs` },
      change,
      settingsChanged: false,
    };
  }
  const byName = (modules: ModuleEntry[]): Tree => ({
    generation: 1,
    notices: [],
    packages: [
      {
        name: "p",
        version: "1",
        cabalFile: "p.cabal",
        components: [{ name: "lib", buildable: true, modules }],
      },
    ],
    broken: [],
    other: [],
    warnings: [],
  });
  const head = byName([
    mod("Top.App"),
    mod("Top.Core.Parser", "modified"),
    mod("Top.Core.Parser.Lex"),
    mod("Top.Core.Resolve"),
    mod("Top.Legacy.PathMap"),
  ]);
  const base = byName([
    mod("Top.App"),
    mod("Top.Core.Parser"),
    mod("Top.Core.Parser.Lex"),
    mod("Top.Core.Resolve"),
    mod("Top.Gone.Old", "removed"),
  ]);

  let setFilter: (f: ModuleFilter | undefined) => void = () => undefined;
  function mountDiff(current: Current | undefined, open = false): HTMLElement {
    const root = document.createElement("div");
    document.body.append(root);
    const v = unionModules(head, base, "head");
    const [filter, set] = createSignal<ModuleFilter | undefined>(undefined);
    setFilter = set;
    dispose = render(
      () => (
        <ModuleTree
          view={v}
          side="head"
          bySource={indexSources(head)}
          byRef={indexRefs(head)}
          current={current}
          docsHref={(s, r) => `/tok/docs/${s}/${r}`}
          srcHref={(s, p) => `/tok/src/${s}/${p}`}
          filter={filter()}
          defaultOpen={open}
        />
      ),
      root,
    );
    return root;
  }
  const changed = () => changedModules(unionModules(head, base, "head"));
  // A group's button by its label.
  const folder = (root: HTMLElement, label: string): HTMLButtonElement => {
    const b = [...root.querySelectorAll("button.tree-folder")].find(
      (el) => el.querySelector(".tree-label")?.textContent === label,
    );
    if (!(b instanceof HTMLButtonElement)) throw new Error(`no ${label}`);
    return b;
  };
  // Drawn labels of the rows under a group's button.
  const labels = (b: Element): string[] => {
    const ul = b.closest("li")?.querySelector(":scope > ul");
    return [...(ul?.children ?? [])].map((li) =>
      textBut(li.querySelector(".tree-label"), ".tree-lead"),
    );
  };

  it("the shared prefix on the component row, the last part on a row", () => {
    const root = mountDiff(undefined);
    folder(root, "p 1").click();
    const lib = folder(root, "lib · Top");
    expect(lib.querySelector(".tree-lead")?.textContent).toBe(" · Top");
    lib.click();
    expect(labels(lib)).toEqual(["App", "Core", "Gone.Old", "Legacy.PathMap"]);
    folder(root, "Core").click();
    expect(labels(folder(root, "Core"))).toEqual(["Parser", "Resolve"]);
    // The link's name is the full name; Copy gives it too.
    const a = link(root, "Top.Core.Resolve");
    // Only the last part is page text.
    expect(a?.textContent).toBe("Resolve");
    expect(a?.getAttribute("data-copy")).toBe("Top.Core.Resolve");
    expect(link(root, "Top.Legacy.PathMap")).toBeDefined();
  });

  it("a module with modules under it: a button, then its link", () => {
    const root = mountDiff(undefined, true);
    const a = link(root, "Top.Core.Parser modified");
    const row = a?.closest(".tree-row");
    const twisty = row?.querySelector("button.tree-twisty");
    expect(twisty?.textContent).toBe("Modules under Top.Core.Parser");
    expect(twisty?.getAttribute("aria-expanded")).toBe("true");
    expect(link(root, "Top.Core.Parser.Lex")).toBeDefined();
    (twisty as HTMLButtonElement).click();
    expect(twisty?.getAttribute("aria-expanded")).toBe("false");
    expect(link(root, "Top.Core.Parser.Lex")).toBeUndefined();
    // The link stays.
    expect(link(root, "Top.Core.Parser modified")).toBe(a);
  });

  it("a dot on closed groups with changes inside", () => {
    const root = mountDiff(undefined);
    const pkg = folder(root, "p 1");
    expect(pkg.querySelector(".tree-dot")).not.toBeNull();
    expect(pkg.textContent).toBe("p 1 •");
    expect(accName(pkg)).toBe("p 1, changes inside");
    pkg.click();
    expect(pkg.querySelector(".tree-dot")).toBeNull();
    folder(root, "lib · Top").click();
    expect(accName(folder(root, "Core"))).toBe("Core, changes inside");
    // Rows have no dot: only Core's.
    expect(root.querySelectorAll(".tree-dot")).toHaveLength(1);
    // Open: no dot.
    folder(root, "Core").click();
    expect(root.querySelectorAll(".tree-dot")).toHaveLength(0);
  });

  it("the current module opens its path, and is current", () => {
    const root = mountDiff({ kind: "ref", ref: "Top.Core.Parser.Lex" });
    expect(folder(root, "Core").getAttribute("aria-expanded")).toBe("true");
    const twisty = root.querySelector("button.tree-twisty");
    expect(twisty?.getAttribute("aria-expanded")).toBe("true");
    expect(
      link(root, "Top.Core.Parser.Lex")?.getAttribute("aria-current"),
    ).toBe("page");
  });

  it("Changed only keeps the path; rows keep their shape", () => {
    const root = mountDiff({ kind: "ref", ref: "Top.App" }, true);
    const lib = folder(root, "lib · Top");
    const before = labels(lib);
    setFilter(changed());
    // App is current, Core has a change, Gone.Old is a ghost.
    expect(labels(lib)).toEqual(["App", "Core", "Gone.Old"]);
    // Parser is changed; Lex and Resolve are not.
    expect(labels(folder(root, "Core"))).toEqual(["Parser"]);
    // Nothing under Parser is kept: no button, no empty list.
    const parser = link(root, "Top.Core.Parser modified");
    expect(
      parser?.closest(".tree-row")?.querySelector(".tree-twisty"),
    ).toBeNull();
    expect(parser?.closest("li")?.querySelector("ul")).toBeNull();
    setFilter(undefined);
    expect(labels(lib)).toEqual(before);
    expect(root.querySelector("button.tree-twisty")).not.toBeNull();
  });

  it("a module that is a prefix stays when its group is kept", () => {
    const t = byName([mod("A"), mod("A.B", "added"), mod("Z")]);
    const v = unionModules(t, undefined, "head");
    const root = document.createElement("div");
    document.body.append(root);
    dispose = render(
      () => (
        <ModuleTree
          view={v}
          side="head"
          bySource={indexSources(t)}
          byRef={indexRefs(t)}
          current={undefined}
          docsHref={(s, r) => `/tok/docs/${s}/${r}`}
          srcHref={(s, p) => `/tok/src/${s}/${p}`}
          filter={changedModules(v)}
          defaultOpen
        />
      ),
      root,
    );
    expect(link(root, "A")).toBeDefined();
    expect(link(root, "A.B added")).toBeDefined();
    expect(link(root, "Z")).toBeUndefined();
  });

  // Renders a head tree (and base's ghosts) with no current module.
  function mountPair(h: Tree, b?: Tree): HTMLElement {
    const root = document.createElement("div");
    document.body.append(root);
    const v = unionModules(h, b, "head");
    dispose = render(
      () => (
        <ModuleTree
          view={v}
          side="head"
          bySource={indexSources(h)}
          byRef={indexRefs(h)}
          current={undefined}
          docsHref={(s, r) => `/tok/docs/${s}/${r}`}
          srcHref={(s, p) => `/tok/src/${s}/${p}`}
        />
      ),
      root,
    );
    return root;
  }

  it("a group the user opened stays open across Changed only", () => {
    const root = mountDiff(undefined);
    folder(root, "p 1").click();
    folder(root, "lib · Top").click();
    const core = folder(root, "Core");
    expect(core.getAttribute("aria-expanded")).toBe("false");
    core.click();
    setFilter(changed());
    expect(folder(root, "Core").getAttribute("aria-expanded")).toBe("true");
    setFilter(undefined);
    expect(folder(root, "Core").getAttribute("aria-expanded")).toBe("true");
    expect(link(root, "Top.Core.Resolve")).toBeDefined();
  });

  it("a group the user closed stays closed across Changed only", () => {
    // Open by default (the 500 rule), filter on.
    const root = mountDiff(undefined, true);
    setFilter(changed());
    const core = folder(root, "Core");
    expect(core.getAttribute("aria-expanded")).toBe("true");
    core.click();
    expect(folder(root, "Core").getAttribute("aria-expanded")).toBe("false");
    setFilter(undefined);
    expect(folder(root, "Core").getAttribute("aria-expanded")).toBe("false");
    setFilter(changed());
    expect(folder(root, "Core").getAttribute("aria-expanded")).toBe("false");
  });

  it("a closed module with changes under it: dot after its signs", () => {
    const root = mountPair(
      byName([
        mod("Top.App"),
        mod("Top.Core.Parser", "modified"),
        mod("Top.Core.Parser.Lex", "modified"),
      ]),
    );
    folder(root, "p 1").click();
    folder(root, "lib · Top").click();
    const a = link(root, "Top.Core.Parser modified");
    expect(a?.textContent).toBe("Core.Parser ~modified •");
    expect(a?.querySelector(".tree-after .tree-dot")).not.toBeNull();
    const twisty = a?.closest(".tree-row")?.querySelector(".tree-twisty");
    expect(twisty?.textContent).toBe(
      "Modules under Top.Core.Parser, changes inside",
    );
    (twisty as HTMLButtonElement).click();
    expect(a?.querySelector(".tree-dot")).toBeNull();
    expect(twisty?.textContent).toBe("Modules under Top.Core.Parser");
  });

  it("a module with no source and modules under it", () => {
    const gen: ModuleEntry = {
      ...mod("P.Gen"),
      source: { kind: "no-source", reason: "autogen" },
    };
    const root = mountPair(
      byName([gen, mod("P.Gen.Sub"), mod("P.Other"), mod("Q")]),
    );
    folder(root, "p 1").click();
    folder(root, "lib").click();
    folder(root, "P").click();
    const entry = root.querySelector(".tree-entry");
    expect(entry?.querySelector(".sr-only")?.textContent).toBe("P.Gen");
    expect(textBut(entry, ".sr-only")).toBe("Gen listed, no source (autogen)");
    const twisty = entry?.closest(".tree-row")?.querySelector(".tree-twisty");
    expect(twisty?.textContent).toBe("Modules under P.Gen");
    (twisty as HTMLButtonElement).click();
    expect(link(root, "P.Gen.Sub")?.textContent).toBe("Sub");
    // Cut: the full name in its tip, on hover.
    vi.spyOn(HTMLElement.prototype, "scrollWidth", "get").mockReturnValue(200);
    vi.spyOn(HTMLElement.prototype, "clientWidth", "get").mockReturnValue(100);
    entry?.dispatchEvent(new Event("pointerenter"));
    expect(entry?.getAttribute("data-tip")).toBe("P.Gen");
  });

  it("dot words after a marker: a ghost package, not buildable", () => {
    const h = byName([mod("A")]);
    const b: Tree = {
      ...byName([mod("A")]),
      packages: [
        ...byName([mod("A")]).packages,
        {
          name: "q",
          version: "2",
          cabalFile: "q.cabal",
          components: [
            { name: "lib", buildable: true, modules: [mod("Z", "removed")] },
          ],
        },
      ],
    };
    const off = byName([mod("A", "modified")]);
    off.packages[0]!.components[0]!.buildable = false;
    const root = mountPair(h, b);
    expect(accName(folder(root, "q 2"))).toBe("q 2 (on base), changes inside");
    dispose?.();
    const root2 = mountPair(off);
    folder(root2, "p 1").click();
    expect(accName(folder(root2, "lib"))).toBe(
      "lib not buildable, changes inside",
    );
    expect(folder(root2, "lib").textContent).toBe("lib not buildable •");
  });

  it("the full name is the tip only when the label is cut", () => {
    let cut = true;
    vi.spyOn(HTMLElement.prototype, "scrollWidth", "get").mockImplementation(
      function (this: HTMLElement) {
        return cut && this.classList.contains("tree-label") ? 200 : 0;
      },
    );
    vi.spyOn(HTMLElement.prototype, "clientWidth", "get").mockReturnValue(100);
    const root = mountDiff(undefined, true);
    const a = link(root, "Top.Core.Resolve");
    expect(a?.hasAttribute("data-tip")).toBe(false);
    a?.dispatchEvent(new Event("pointerenter"));
    expect(a?.getAttribute("data-tip")).toBe("Top.Core.Resolve");
    cut = false;
    a?.dispatchEvent(new Event("focus"));
    expect(a?.hasAttribute("data-tip")).toBe(false);
    // A folder: its prefix.
    cut = true;
    const core = folder(root, "Core");
    core.dispatchEvent(new Event("pointerenter"));
    expect(core.getAttribute("data-tip")).toBe("Top.Core");
  });
});

describe("RefInfo.name", () => {
  it("the module's name", () => {
    const tree = decodeModuleTree(fixture("modules"));
    const refs = indexRefs(tree);
    const m = tree.packages[0]?.components[0]?.modules[0];
    expect(m).toBeDefined();
    if (m !== undefined) expect(refs.get(m.ref)?.name).toBe(m.name);
    for (const i of refs.values()) expect(i.name).not.toBe("");
  });

  it("groups: package, component, then the name prefixes (D-416)", () => {
    const tree = decodeModuleTree(fixture("modules"));
    const lib = tree.packages[0]?.components[0];
    const m = lib?.modules[0];
    if (lib === undefined || m === undefined) throw new Error("no lib");
    const dotted = { ...m, name: "A.B.C", ref: "abc", id: "abc" };
    const t = {
      ...tree,
      packages: [
        { ...tree.packages[0]!, components: [{ ...lib, modules: [dotted] }] },
      ],
    };
    const cabal = tree.packages[0]!.cabalFile;
    const want = [
      packageKey(cabal),
      componentKey(cabal, lib.name),
      prefixKey(cabal, lib.name, "A"),
      prefixKey(cabal, lib.name, "A.B"),
    ];
    expect(indexRefs(t).get("abc")?.groups).toEqual(want);
    const path = dotted.source.kind === "no-source" ? "" : dotted.source.path;
    expect(indexSources(t).get(path)?.groups).toEqual(want);
  });

  it("a loose module with no name: null, not its path", () => {
    const tree = decodeModuleTree(fixture("modules"));
    const o = tree.other.find((x) => x.kind === "module");
    expect(o).toBeDefined();
    if (o === undefined) return;
    const named = { ...tree, other: [{ ...o, name: null }] };
    expect(indexRefs(named).get(o.ref)?.name).toBeNull();
  });
});
