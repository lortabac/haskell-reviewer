// The frame around every page, and the side gate (D-332).
import { type RouteSectionProps, useLocation } from "@solidjs/router";
import {
  createMemo,
  createSignal,
  type JSX,
  type ParentProps,
  Show,
  untrack,
  useContext,
} from "solid-js";
import { defaultPrefs, type Prefs } from "./api/prefs";
import { defaultSide, sessionSides } from "./api/session";
import { ChangesProvider } from "./changes/store";
import { CopyLocation } from "./copy/CopyLocation";
import { DiffFilesProvider } from "./diff/store";
import { ReloadApply } from "./events/ReloadApply";
import { Frame } from "./Frame";
import { HomeLink } from "./header/HomeLink";
import { ReloadButton } from "./header/ReloadButton";
import { RevisionInfo } from "./header/RevisionInfo";
import { SettingsMenu } from "./header/SettingsMenu";
import { SidebarButton } from "./header/SidebarButton";
import { keyHint } from "./keys/keyHint";
import { KeysProvider, KeysStatus } from "./keys/KeysProvider";
import { SideGroup } from "./keys/SideGroup";
import { ViewSwitch } from "./keys/ViewSwitch";
import { ProjectNotices } from "./modules/ProjectNotices";
import { ModulesProvider } from "./modules/store";
import { NotFound } from "./NotFound";
import { PrefsProvider, PrefsStatus, usePrefs } from "./prefs/store";
import { SearchBox } from "./search/SearchBox";
import { notDiffMode } from "./diff/words";
import { onSide, SideContext, urlSide, useSession } from "./session";
import { Sidebar } from "./Sidebar";
import { isSide, type Side } from "./sides";

// The URL's side: ok (the URL's), none (a page with no side: the
// default), or one the session doesn't have, as typed.
type PageSide =
  | { kind: "ok"; side: Side }
  | { kind: "none"; side: Side }
  | { kind: "wrong"; typed: string };

export function Root(
  props: RouteSectionProps & {
    initialPrefs?: Prefs;
    pendingPrefs?: Promise<Prefs>;
  },
): JSX.Element {
  const session = useSession();
  const location = useLocation();
  // A side in the URL that the session doesn't have (G3): no page, no
  // page fetch, a note instead.
  const page = createMemo((): PageSide => {
    const s = urlSide(location.pathname);
    if (s === undefined) return { kind: "none", side: defaultSide(session) };
    return isSide(s) && sessionSides(session).includes(s)
      ? { kind: "ok", side: s }
      : { kind: "wrong", typed: s };
  });
  const wrongSide = (): string | undefined => {
    const p = page();
    return p.kind === "wrong" ? p.typed : undefined;
  };
  // The sidebar and search use the default side on a wrong-side page.
  const side = createMemo((): Side => {
    const p = page();
    return p.kind === "wrong" ? defaultSide(session) : p.side;
  });
  // Bumped by a reload (D-354): the page mounts again.
  const [epoch, setEpoch] = createSignal(0);
  const pageKey = () => `${side()} ${epoch()}`;
  return (
    <SideContext.Provider value={side}>
      <PrefsProvider
        initial={props.initialPrefs ?? defaultPrefs}
        pending={props.pendingPrefs}
      >
        <DiffFilesProvider>
          <ChangesProvider>
            <ModulesProvider>
              <KeysProvider>
                <ReloadApply remount={() => setEpoch((e) => e + 1)}>
                  <PageFrame>
                    <Show
                      when={wrongSide()}
                      fallback={
                        // Keyed: a side change (an edited URL) or a reload
                        // mounts the page again. The router keeps route
                        // components when only params change, so their
                        // resources would keep the old side. Reading
                        // props.children here builds new routes.
                        <Show when={pageKey()} keyed>
                          {(k) => (
                            <FixedSide on={k}>{props.children}</FixedSide>
                          )}
                        </Show>
                      }
                    >
                      {(typed) => <WrongSide side={typed()} />}
                    </Show>
                  </PageFrame>
                </ReloadApply>
              </KeysProvider>
            </ModulesProvider>
          </ChangesProvider>
        </DiffFilesProvider>
      </PrefsProvider>
    </SideContext.Provider>
  );
}

// The page has the side it was mounted with. The live side changes
// before the old page goes (`b`, or a URL with no side): the old page
// would run again against its own text. The page mounts again on any
// side change, so nothing is lost. on: the Show key, unused. The Show
// only calls a child that takes an argument; with `() =>` the page
// never remounts and memory blows up.
function FixedSide(props: ParentProps<{ on: string }>): JSX.Element {
  const live = useContext(SideContext);
  const fixed = untrack(live);
  return (
    <SideContext.Provider value={() => fixed}>
      {props.children}
    </SideContext.Provider>
  );
}

// The frame with the header's parts (D-363). Inside the providers: the
// sidebar's pref. Revisions and sides: diff mode only.
function PageFrame(props: ParentProps): JSX.Element {
  const session = useSession();
  const prefs = usePrefs();
  const diff = session.mode === "diff";
  return (
    <Frame
      sidebar={<Sidebar />}
      sidebarHidden={prefs.sidebarHidden()}
      sidebarWidth={prefs.sidebarWidth()}
      onSidebarWidth={(w) => prefs.setSidebarWidth(w)}
      panel={<SidebarButton />}
      home={<HomeLink />}
      views={<ViewSwitch />}
      revisions={diff ? <RevisionInfo /> : undefined}
      sides={diff ? <SideGroup /> : undefined}
      notices={<ProjectNotices />}
      search={
        <SearchBox
          placement="header"
          shortcuts={keyHint("search", prefs.singleKeyShortcuts()).shortcuts}
        />
      }
      status={
        <>
          <PrefsStatus />
          <KeysStatus />
        </>
      }
      controls={
        <>
          <ReloadButton />
          <CopyLocation />
          <SettingsMenu />
        </>
      }
    >
      {props.children}
    </Frame>
  );
}

// A URL with a side the session doesn't have, and one explicit link to
// the same page on the default side (§5.1: never a silent switch).
function WrongSide(props: { side: string }): JSX.Element {
  const session = useSession();
  const location = useLocation();
  const to = defaultSide(session);
  const note = (): string =>
    session.mode === "diff"
      ? `This session compares base and head; there is no “${props.side}” side.`
      : props.side === "base" || props.side === "head"
        ? notDiffMode
        : `This session has only the tree side; there is no “${props.side}” side.`;
  return (
    <NotFound
      note={note()}
      link={{
        href: onSide(location.pathname, location.search, location.hash, to),
        text: `Open on ${to}`,
      }}
    />
  );
}
