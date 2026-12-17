// An entry's head on the Changes view. data, newtype and class heads in
// lines (D-418): a signature change as a mini diff with the same lines
// left out, one head cut after 12 lines. Other heads flow, as before.
import { createMemo, createSignal, For, type JSX, Show } from "solid-js";
import type { DeclRef } from "../api/changes";
import type { Code, CodeToken } from "../api/code";
import { Signature } from "../docs/Code";
import { hasNoMarks, mainRef, markSet, type ShownEntry } from "./entries";
import {
  capLines,
  cutHead,
  type Elided,
  excerpt,
  hasSeveralCons,
  mainLine,
  type HeadLine,
  type HeadRow,
  pairRows,
  slideCommas,
} from "./headLines";
import { changesTexts, linesText, linesTip, showAllText } from "./words";

type Glyph = "before" | "after" | undefined;

// A row as drawn: its code, marks and glyph. run: the first row of an
// opened run (focus goes there).
interface Row {
  kind: "row";
  code: Code;
  marks: ReadonlySet<CodeToken>;
  line: HeadLine;
  glyph: Glyph;
  run?: number;
}

type View =
  | { kind: "rows"; items: (Row | Elided)[]; rowOf: (r: HeadRow) => Row }
  | {
      kind: "lines";
      code: Code;
      marks: ReadonlySet<CodeToken>;
      lines: HeadLine[];
    }
  | { kind: "flow"; heads: { decl: DeclRef; glyph: Glyph }[] };

const byObject = (code: Code, marks: ReadonlySet<number>) =>
  new Set([...marks].flatMap((i) => (code[i] === undefined ? [] : [code[i]])));

function view(e: ShownEntry): View {
  const b = e.base?.code;
  const h = e.head?.code;
  if (e.change === "signature" && !hasNoMarks(e) && b != null && h != null) {
    const flow: View = {
      kind: "flow",
      heads: [
        { decl: e.base!, glyph: "before" },
        { decl: e.head!, glyph: "after" },
      ],
    };
    const several = hasSeveralCons(b) || hasSeveralCons(h);
    const lb = cutHead(b, several);
    const lh = cutHead(h, several);
    if (lb === undefined || lh === undefined) return flow;
    const base = {
      code: b,
      lines: lb,
      marks: slideCommas(b, lb, new Set(e.base!.marks)),
    };
    const head = {
      code: h,
      lines: lh,
      marks: slideCommas(h, lh, new Set(e.head!.marks)),
    };
    const rows = pairRows(base, head);
    if (rows === undefined) return flow;
    const bm = byObject(b, base.marks);
    const hm = byObject(h, head.marks);
    const rowOf = (r: HeadRow): Row =>
      r.kind === "before"
        ? { kind: "row", code: b, marks: bm, line: r.line, glyph: "before" }
        : {
            kind: "row",
            code: h,
            marks: hm,
            line: r.line,
            glyph: r.kind === "after" ? "after" : undefined,
          };
    return {
      kind: "rows",
      items: excerpt(rows, mainLine(h, lh)).map((x) =>
        x.kind === "elided" ? x : rowOf(x),
      ),
      rowOf,
    };
  }
  const r = mainRef(e);
  const code = r?.code ?? [];
  if (r === undefined || code.length === 0) return { kind: "flow", heads: [] };
  const lines = cutHead(code);
  return lines === undefined
    ? { kind: "flow", heads: [{ decl: r, glyph: undefined }] }
    : { kind: "lines", code, marks: markSet(r), lines };
}

type InLines = Exclude<View, { kind: "flow" }>;

export function ChangeHead(props: { entry: ShownEntry }): JSX.Element {
  const v = createMemo(() => view(props.entry));
  const flowed = () => {
    const w = v();
    return w.kind === "flow" ? w.heads : [];
  };
  return (
    <Show
      when={(() => {
        const w = v();
        return w.kind === "flow" ? undefined : w;
      })()}
      fallback={
        <For each={flowed()}>
          {(x) => <Head decl={x.decl} glyph={x.glyph} />}
        </For>
      }
    >
      {(w) => <Lines view={w()} />}
    </Show>
  );
}

interface ShowAll {
  kind: "all";
  n: number;
}

// Rows with "⋯ n lines" or "Show all n lines" buttons. Which are open:
// per page only, not in the history entry (D-418).
function Lines(props: { view: InLines }): JSX.Element {
  // Kept with the view they are for: a new answer (same component) gets
  // a new view, and starts closed.
  const [openState, setOpenState] = createSignal<{
    view: InLines | undefined;
    ids: ReadonlySet<number>;
    all: boolean;
  }>({ view: undefined, ids: new Set(), all: false });
  const state = () => {
    const o = openState();
    return o.view === props.view
      ? o
      : { view: props.view, ids: new Set<number>(), all: false };
  };
  const opened = () => state().ids;
  const all = () => state().all;
  const setOpened = (f: (o: ReadonlySet<number>) => ReadonlySet<number>) => {
    const o = state();
    setOpenState({ ...o, ids: f(o.ids) });
  };
  const setAll = (a: boolean) => setOpenState({ ...state(), all: a });
  let box: HTMLDivElement | undefined;
  // What shows: rows, and the buttons for what doesn't.
  const items = createMemo((): (Row | Elided | ShowAll)[] => {
    const w = props.view;
    if (w.kind === "rows") {
      const o = opened();
      return w.items.flatMap((x) =>
        x.kind === "elided" && o.has(x.id)
          ? x.rows.map((r, k) => ({
              ...w.rowOf(r),
              run: k === 0 ? x.id : undefined,
            }))
          : [x],
      );
    }
    const row = (line: HeadLine, run?: number): Row => ({
      kind: "row",
      code: w.code,
      marks: w.marks,
      line,
      glyph: undefined,
      run,
    });
    if (all()) {
      const { shown } = capLines(w.lines);
      return w.lines.map((l, k) => row(l, k === shown.length ? 0 : undefined));
    }
    const { shown, hidden } = capLines(w.lines);
    const rows: (Row | ShowAll)[] = shown.map((l) => row(l));
    if (hidden > 0) rows.push({ kind: "all", n: w.lines.length });
    return rows;
  });
  // After a button goes: focus the first line it showed.
  const focusRun = (id: number) =>
    queueMicrotask(() =>
      box?.querySelector<HTMLElement>(`[data-run="${id}"]`)?.focus(),
    );
  return (
    <div class="change-head change-rows" ref={(el) => (box = el)}>
      <For each={items()}>
        {(x) => {
          if (x.kind === "elided") {
            const n = x.rows.length;
            return (
              <button
                type="button"
                class="change-elide"
                data-tip={linesTip(n)}
                onClick={() => {
                  setOpened((o) => new Set([...o, x.id]));
                  focusRun(x.id);
                }}
              >
                <span class="sr-only">{changesTexts.show}</span>
                <span aria-hidden="true">⋯ </span>
                {linesText(n)}
              </button>
            );
          }
          if (x.kind === "all") {
            return (
              <button
                type="button"
                class="change-show-all"
                onClick={() => {
                  setAll(true);
                  focusRun(0);
                }}
              >
                {showAllText(x.n)}
              </button>
            );
          }
          return <RowView row={x} />;
        }}
      </For>
    </div>
  );
}

function RowView(props: { row: Row }): JSX.Element {
  const r = () => props.row;
  return (
    <div
      class="change-row"
      classList={{
        "change-row-before": r().glyph === "before",
        "change-row-after": r().glyph === "after",
      }}
      data-indent={r().line.indent}
      data-run={r().run}
      tabindex={r().run === undefined ? undefined : -1}
    >
      <Glyphs glyph={r().glyph} />
      <Signature code={lineCode(r().code, r().line)} marks={r().marks} />
    </div>
  );
}

// A line's tokens, with no space before a comma: the source may put
// commas first (", b :: Int"), the line has them last.
function lineCode(code: Code, line: HeadLine): Code {
  return code
    .slice(line.from, line.to)
    .filter(
      (t, k, ts) =>
        !(t[0] === "sp" && ts[k + 1]?.[0] === "pun" && ts[k + 1]?.[1] === ","),
    );
}

// − / + and the words a screen reader says (D-388).
function Glyphs(props: { glyph: Glyph }): JSX.Element {
  return (
    <>
      <span class="change-glyph" aria-hidden="true">
        {props.glyph === "before" ? "−" : props.glyph === "after" ? "+" : ""}
      </span>
      <Show when={props.glyph}>
        {(g) => (
          <span class="sr-only">
            {g() === "before" ? changesTexts.before : changesTexts.after}
          </span>
        )}
      </Show>
    </>
  );
}

// One side's head, flowed (wraps at arrows). glyph: − before, + after;
// none for the only head.
function Head(props: { decl: DeclRef; glyph: Glyph }): JSX.Element {
  const code = () => props.decl.code ?? [];
  const marks = () => markSet(props.decl);
  return (
    <Show when={code().length > 0}>
      <div
        class="change-head"
        classList={{
          "change-head-before": props.glyph === "before",
          "change-head-after": props.glyph === "after",
        }}
      >
        <Glyphs glyph={props.glyph} />
        <Signature code={code()} marks={marks()} />
      </div>
    </Show>
  );
}
