// An entry's diff (SPEC §4.6, D-389): a small static table from
// api/changes/decl, highlighted from api/source, with the server's
// line marks. Over 400 lines, too slow or no lines: a link to the file
// diff. No links in the code (D-11).
import { A } from "@solidjs/router";
import {
  type Accessor,
  createMemo,
  createResource,
  For,
  type JSX,
  Match,
  Show,
  Switch,
} from "solid-js";
import { getCbor } from "../api/client";
import {
  changesDeclUrl,
  type DeclAnswer,
  decodeDeclAnswer,
} from "../api/changes";
import type { LexedSource } from "../api/source";
import { diffHref } from "../diff/urls";
import { plainPieces, styledPieces } from "../source/display";
import { type Highlight, highlightOf } from "../source/highlight";
import { type DeclRow, declTable, lineCount, maxDeclLines } from "./declRows";
import { mainRef, mainSide, type MainSide, type ShownEntry } from "./entries";
import { markedNodes, markPieces } from "./marks";
import {
  changesTexts,
  diffOf,
  elidedText,
  longRowsText,
  longText,
} from "./words";

// A side's file highlighting, shared by the page's entries.
export type SourceOf = (
  side: MainSide,
  path: string,
) => Accessor<LexedSource | undefined>;

type Ready = Extract<DeclAnswer, { kind: "ready" }>;

export function DeclDiff(props: {
  entry: ShownEntry;
  // The entry's title, for the box's name.
  title: string;
  // The Changes answer's: a new one fetches again.
  generation: number;
  sourceOf: SourceOf;
}): JSX.Element {
  const ref = () => mainRef(props.entry);
  const side = () => mainSide(props.entry);
  const only = () => (props.entry.half === undefined ? undefined : side());
  const fileDiff = () => {
    const r = ref();
    return r === undefined
      ? undefined
      : diffHref(r.path, { at: { side: side(), line: r.lines[0] } });
  };
  // Lines of the longer side, if over the limit: no fetch.
  const long = () => {
    const e = props.entry;
    const refs = only() === undefined ? [e.base, e.head] : [ref()];
    const n = Math.max(
      0,
      ...refs.map((r) => (r == null ? 0 : lineCount(r.lines))),
    );
    return n > maxDeclLines ? n : undefined;
  };
  const query = () => {
    const r = ref();
    if (r === undefined || long() !== undefined) return undefined;
    return {
      url: changesDeclUrl(side(), r.modules[0] ?? "", r.id, r.lines[0], false),
      generation: props.generation,
    };
  };
  const [answer] = createResource(query, (q) =>
    getCbor(q.url, decodeDeclAnswer),
  );
  const ready = (): Ready | undefined => {
    const a = answer.latest;
    return a?.kind === "ok" && a.value.kind === "ready" ? a.value : undefined;
  };
  const table = createMemo(() => {
    const a = ready();
    return a === undefined ? undefined : declTable(a, only());
  });
  const link = (text: string) => (
    <p class="dd-note">
      {text}{" "}
      <Show when={fileDiff()}>
        {(h) => <A href={h()}>{changesTexts.fileDiff}</A>}
      </Show>
    </p>
  );
  return (
    <div class="decl-diff">
      <Switch fallback={<p class="dd-note">{changesTexts.loadingDiff}</p>}>
        <Match when={long()}>{(n) => link(longText(n()))}</Match>
        <Match when={answer.latest?.kind === "not-found"}>
          <p class="dd-note">{changesTexts.diffGone}</p>
        </Match>
        <Match
          when={answer.latest?.kind === "error" || table()?.kind === "mismatch"}
        >
          <p class="dd-note">{changesTexts.diffFailed}</p>
        </Match>
        <Match when={table()?.kind === "too-slow"}>
          {link(changesTexts.diffSlow)}
        </Match>
        <Match
          when={(() => {
            const t = table();
            return t?.kind === "too-long" ? t : undefined;
          })()}
        >
          {(t) => link(longRowsText(t().rows))}
        </Match>
        <Match
          when={(() => {
            const t = table();
            const a = ready();
            return t?.kind === "rows" && a !== undefined
              ? { rows: t.rows, answer: a }
              : undefined;
          })()}
        >
          {(t) => (
            <Table
              rows={t().rows}
              answer={t().answer}
              title={props.title}
              generation={props.generation}
              sourceOf={props.sourceOf}
            />
          )}
        </Match>
      </Switch>
    </div>
  );
}

function Table(props: {
  rows: DeclRow[];
  answer: Ready;
  title: string;
  generation: number;
  sourceOf: SourceOf;
}): JSX.Element {
  const paths = () => ({
    base: props.answer.base?.path,
    head: props.answer.head?.path,
  });
  const caption = () => {
    const { base, head } = paths();
    if (base !== undefined && head !== undefined && base !== head) {
      return `${base} → ${head}`;
    }
    return head ?? base ?? "";
  };
  // Highlighting per side, up to the last line shown.
  const highlight = (s: MainSide) =>
    createMemo((): Highlight | undefined => {
      const p = paths()[s];
      if (p === undefined) return undefined;
      const lexed = props.sourceOf(s, p)();
      if (lexed === undefined) return undefined;
      let last = 0;
      for (const r of props.rows) {
        if (r.kind === "code" && r.side === s) last = Math.max(last, r.line);
      }
      return highlightOf(lexed, last);
    });
  const hl = { base: highlight("base"), head: highlight("head") };
  const code = (r: Extract<DeclRow, { kind: "code" }>): Node[] => {
    const h = hl[r.side]();
    const ps =
      h === undefined
        ? plainPieces(r.text)
        : styledPieces(r.text, h.runs[r.line] ?? []);
    return markedNodes(markPieces(r.text, ps, r.marks));
  };
  return (
    <div
      class="dd-box"
      tabindex="0"
      role="region"
      aria-label={diffOf(props.title)}
    >
      <table class="dd-table">
        <caption>{caption()}</caption>
        <thead>
          <tr class="dd-head">
            <th scope="col">
              <span class="sr-only">{changesTexts.baseLine}</span>
            </th>
            <th scope="col">
              <span class="sr-only">{changesTexts.headLine}</span>
            </th>
            <th scope="col">
              <span class="sr-only">{changesTexts.change}</span>
            </th>
            <th scope="col">
              <span class="sr-only">{changesTexts.code}</span>
            </th>
          </tr>
        </thead>
        <tbody>
          <For each={props.rows}>
            {(r) => (
              <tr class={`dd-row dd-${r.op}`}>
                <td class="dd-num">
                  {r.kind === "code" ? (r.base ?? "") : ""}
                </td>
                <td class="dd-num">
                  {r.kind === "code" ? (r.head ?? "") : ""}
                </td>
                <td class="dd-sign">
                  <Show when={r.op !== "equal"}>
                    <span aria-hidden="true">
                      {r.op === "delete" ? "−" : "+"}
                    </span>
                    <span class="sr-only">
                      {r.op === "delete"
                        ? changesTexts.removed
                        : changesTexts.added}
                    </span>
                  </Show>
                </td>
                {r.kind === "code" ? (
                  <td class="dd-code">{code(r)}</td>
                ) : (
                  <td class="dd-code dd-elided">
                    {elidedText(r.base ?? r.head ?? 0, r.head ?? r.base ?? 0)}
                  </td>
                )}
              </tr>
            )}
          </For>
        </tbody>
      </table>
    </div>
  );
}
