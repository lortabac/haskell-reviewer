// A component's modules grouped by the dots of their names (D-416):
// HaskellReviewer › Core › Parser. Pure.
import { memoBy } from "../memo";
import { keepModule, type ModuleItem } from "./union";

// A row of the tree. With an item: a module (maybe with modules under
// it). Without: a folder, a part that is no module.
export interface NameNode {
  // What the row shows: the last part, or a few joined
  // ("Legacy.PathMap").
  label: string;
  // The full name: the module's, or the folder's prefix.
  name: string;
  item: ModuleItem | undefined;
  // In sidebar order.
  children: NameNode[];
  // Changed modules and ghosts under it (not itself): the dot.
  changed: number;
}

export interface NameTree {
  // A prefix of all the modules, shown on the component row
  // ("lib · HaskellReviewer"). Never a module.
  lead: string | undefined;
  rows: NameNode[];
  // Changed modules and ghosts in the component.
  changed: number;
}

interface Trie {
  part: string;
  items: ModuleItem[];
  kids: Map<string, Trie>;
}

const newTrie = (part: string): Trie => ({ part, items: [], kids: new Map() });

// The modules must be in compareModuleNames order (unionModules sorts
// them): then each folder's kids come in order too, and the tree top
// down is that order.
//
// Joins are made on all the modules, ghosts too, never on the
// "Changed only" ones: the filter never changes a row's shape.
export const buildNameTree = memoBy(
  (comp: { modules: readonly ModuleItem[] }): NameTree => {
    const root = newTrie("");
    for (const m of comp.modules) {
      let t = root;
      for (const part of m.entry.name.split(".")) {
        let k = t.kids.get(part);
        if (k === undefined) {
          k = newTrie(part);
          t.kids.set(part, k);
        }
        t = k;
      }
      t.items.push(m);
    }
    // Fold the parts all modules share, never a module.
    const lead: string[] = [];
    let top = root;
    for (;;) {
      const only = soleKid(top);
      if (only === undefined || only.items.length > 0) break;
      lead.push(only.part);
      top = only;
    }
    const rows = rowsOf(top, lead.length === 0 ? "" : lead.join(".") + ".");
    return {
      lead: lead.length === 0 ? undefined : lead.join("."),
      rows,
      changed: countChanged(rows),
    };
  },
);

function soleKid(t: Trie): Trie | undefined {
  if (t.kids.size !== 1) return undefined;
  for (const k of t.kids.values()) return k;
  return undefined;
}

function countChanged(rows: NameNode[]): number {
  let n = 0;
  for (const r of rows) {
    n += r.changed + (r.item !== undefined && keepModule(r.item) ? 1 : 0);
  }
  return n;
}

// The rows under t. path: t's name and a dot ("" at the top).
function rowsOf(t: Trie, path: string): NameNode[] {
  const out: NameNode[] = [];
  for (const kid of t.kids.values()) {
    // A folder with one thing under it joins it in one row.
    let node = kid;
    let label = kid.part;
    for (;;) {
      const only = node.items.length === 0 ? soleKid(node) : undefined;
      if (only === undefined) break;
      node = only;
      label += "." + only.part;
    }
    const name = path + label;
    const children = rowsOf(node, name + ".");
    const changed = countChanged(children);
    const n = node.items.length;
    if (n === 0) {
      out.push({ label, name, item: undefined, children, changed });
      continue;
    }
    // Same name twice (a ghost and a real one): one row each, the
    // last one has the modules under it, so the order stays.
    node.items.forEach((item, i) => {
      const last = i === n - 1;
      out.push({
        label,
        name,
        item,
        children: last ? children : [],
        changed: last ? changed : 0,
      });
    });
  }
  return out;
}
