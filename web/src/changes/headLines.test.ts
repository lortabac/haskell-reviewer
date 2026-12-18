import { describe, expect, it } from "vitest";
import type { Code } from "../api/code";
import {
  capLines,
  cutHead,
  excerpt,
  hasSeveralCons,
  type HeadLine,
  type HeadRow,
  mainLine,
  markedLines,
  pairRows,
  type SideLines,
  slideCommas,
} from "./headLines";

// Tokens in the wire's shape (HeadMarks.headCode): one "sp" per gap,
// { } , | = :: ( ) [ ] as pun, keywords as kw, pragmas as two prag
// tokens with plain words between.
const kws = new Set([
  "data",
  "newtype",
  "class",
  "type",
  "family",
  "instance",
  "where",
  "deriving",
  "stock",
  "anyclass",
  "via",
  "default",
  "infixl",
  "infixr",
  "infix",
  "forall",
  "role",
]);

function lex(s: string): Code {
  const out: Code = [];
  const re =
    /(\s+)|(\{-#\s*[A-Z]+|#-\})|(::|->|=>|\(#|#\)|[()[\]{},|=])|(#[a-z]+)|(`[^`]+`)|(:[^\s\w()[\]{},]*)|([\p{Lu}][\w'.]*)|([\p{Ll}_][\w']*)|(\d+)|([!~@*'.])|([^\s\w()[\]{},]+)/gu;
  for (const m of s.matchAll(re)) {
    const [t] = m;
    if (m[1] !== undefined) out.push(["sp", " "]);
    else if (m[2] !== undefined) out.push(["prag", t]);
    else if (m[3] !== undefined) out.push(["pun", t]);
    else if (m[4] !== undefined) out.push(["mac", t]);
    else if (m[5] !== undefined) out.push(["conop", t]);
    else if (m[6] !== undefined) out.push(["conop", t]);
    else if (m[7] !== undefined) out.push(["con", t]);
    else if (m[8] !== undefined) out.push([kws.has(t) ? "kw" : "var", t]);
    else if (m[9] !== undefined) out.push(["num", t]);
    else if (m[10] !== undefined) out.push(["rop", t]);
    else out.push(["op", t]);
  }
  return out;
}

const text = (c: Code, l: HeadLine) =>
  c
    .slice(l.from, l.to)
    .map((t) => t[1])
    .join("");

// Lines as "  text" (the indent as spaces).
function cut(s: string, several?: boolean): string[] | undefined {
  const c = lex(s);
  return cutHead(c, several)?.map((l) => " ".repeat(l.indent) + text(c, l));
}

describe("cutHead: records", () => {
  it("a field a line, the brace and deriving on their own", () => {
    const lines = cut(
      "data Options = Options { root :: FilePath, port :: Maybe Port, browser :: Browser, idleExit :: IdleExit, logLevel :: LogLevel, traceFile :: Maybe FilePath, ghc :: Maybe GhcVersion, diff :: Maybe Revspec } deriving (Eq, Show)",
    );
    expect(lines).toEqual([
      "data Options = Options",
      "  { root :: FilePath,",
      "    port :: Maybe Port,",
      "    browser :: Browser,",
      "    idleExit :: IdleExit,",
      "    logLevel :: LogLevel,",
      "    traceFile :: Maybe FilePath,",
      "    ghc :: Maybe GhcVersion,",
      "    diff :: Maybe Revspec",
      "  }",
      "  deriving (Eq, Show)",
    ]);
    expect(lines).toHaveLength(11);
  });

  it("keeps x, y :: Int together", () => {
    expect(cut("data P = P { x, y :: Int, z :: Int }")).toEqual([
      "data P = P",
      "  { x, y :: Int,",
      "    z :: Int",
      "  }",
    ]);
  });

  it("keeps a one-field record inline", () => {
    expect(cut("newtype N = N { unN :: Int } deriving newtype (Eq)")).toEqual([
      "newtype N = N { unN :: Int }",
      "  deriving newtype (Eq)",
    ]);
  });

  it("doesn't cut inside a field's brackets", () => {
    expect(
      cut(
        "data R = R { a :: (Int, Bool), b :: Proxy '[A, B], c :: (# a | b #), d :: Maybe (Either Int Bool) }",
      ),
    ).toEqual([
      "data R = R",
      "  { a :: (Int, Bool),",
      "    b :: Proxy '[A, B],",
      "    c :: (# a | b #),",
      "    d :: Maybe (Either Int Bool)",
      "  }",
    ]);
  });

  it("keeps strictness and unpack on the field", () => {
    expect(
      cut("data S = S { a :: !Int, b :: ~Int, c :: {-# UNPACK #-} !Int }"),
    ).toEqual([
      "data S = S",
      "  { a :: !Int,",
      "    b :: ~Int,",
      "    c :: {-# UNPACK #-} !Int",
      "  }",
    ]);
  });
});

describe("cutHead: constructors", () => {
  it("one constructor stays on line 0", () => {
    expect(cut("data T = C Int !Bool")).toEqual(["data T = C Int !Bool"]);
  });

  it("several: = and | start lines", () => {
    expect(
      cut("data T = A Int | B | C {-# UNPACK #-} !Int deriving Show"),
    ).toEqual([
      "data T",
      "  = A Int",
      "  | B",
      "  | C {-# UNPACK #-} !Int",
      "  deriving Show",
    ]);
  });

  it("a record constructor among several", () => {
    expect(cut("data T = A | B { x :: Int, y :: Bool } | C")).toEqual([
      "data T",
      "  = A",
      "  | B",
      "    { x :: Int,",
      "      y :: Bool",
      "    }",
      "  | C",
    ]);
  });

  it("cuts both sides alike: several on either", () => {
    expect(hasSeveralCons(lex("data T = A"))).toBe(false);
    expect(hasSeveralCons(lex("data T = A | B"))).toBe(true);
    expect(cut("data T = A", true)).toEqual(["data T", "  = A"]);
  });

  it("infix constructors are tokens on the line", () => {
    expect(cut("data T = Int :+ Int | a `Op` b")).toEqual([
      "data T",
      "  = Int :+ Int",
      "  | a `Op` b",
    ]);
  });

  it("no cut inside brackets", () => {
    expect(cut("data T = T (Int, Bool) (Proxy '[A, B]) (# a | b #)")).toEqual([
      "data T = T (Int, Bool) (Proxy '[A, B]) (# a | b #)",
    ]);
  });
});

describe("cutHead: GADT", () => {
  it("a constructor a line after where", () => {
    expect(cut("data E a where I :: Int -> E Int B :: Bool -> E Bool")).toEqual(
      ["data E a where", "  I :: Int -> E Int", "  B :: Bool -> E Bool"],
    );
  });

  it("a kind, names A, B, an operator", () => {
    expect(
      cut(
        "data T :: Type -> Type where A, B :: T a (:+) :: a -> T a deriving Show",
      ),
    ).toEqual([
      "data T :: Type -> Type where",
      "  A, B :: T a",
      "  (:+) :: a -> T a",
      "  deriving Show",
    ]);
  });

  it("a record constructor", () => {
    expect(cut("data T where C :: { a :: Int, b :: Bool } -> T")).toEqual([
      "data T where",
      "  C ::",
      "    { a :: Int,",
      "      b :: Bool",
      "    } -> T",
    ]);
  });

  it("no name before :: falls back", () => {
    expect(cut("data T where :: T")).toBeUndefined();
  });
});

describe("cutHead: deriving", () => {
  it("one line per clause, strategies and via kept", () => {
    expect(
      cut(
        "newtype N = N Int deriving stock (Eq) deriving anyclass (C) deriving newtype Num deriving (Show) via Int",
      ),
    ).toEqual([
      "newtype N = N Int",
      "  deriving stock (Eq)",
      "  deriving anyclass (C)",
      "  deriving newtype Num",
      "  deriving (Show) via Int",
    ]);
  });
});

describe("cutHead: declarations around", () => {
  it("kind signature, role, fixity", () => {
    expect(
      cut(
        "type T :: Type -> Type data T a = a :+ a type role T nominal infixr 5 :+",
      ),
    ).toEqual([
      "type T :: Type -> Type",
      "data T a = a :+ a",
      "type role T nominal",
      "infixr 5 :+",
    ]);
  });

  it("data instance and type data", () => {
    expect(cut("data instance D Int = DA | DB")).toEqual([
      "data instance D Int",
      "  = DA",
      "  | DB",
    ]);
    expect(cut("type data K = KA | KB")).toEqual([
      "type data K",
      "  = KA",
      "  | KB",
    ]);
  });
});

describe("cutHead: class", () => {
  it("context and fundeps stay on line 0", () => {
    expect(cut("class (Monad m) => MonadLogger m | m -> l where")).toEqual([
      "class (Monad m) => MonadLogger m | m -> l where",
    ]);
    expect(cut("class Show a => Named a")).toEqual(["class Show a => Named a"]);
  });

  it("items after where: types, defaults, MINIMAL", () => {
    expect(
      cut(
        "class C a where type F a :: Type type F a = Int data D a default m :: Show a => a -> String {-# MINIMAL m | n #-}",
      ),
    ).toEqual([
      "class C a where",
      "  type F a :: Type",
      "  type F a = Int",
      "  data D a",
      "  default m :: Show a => a -> String",
      "  {-# MINIMAL m | n #-}",
    ]);
  });
});

describe("cutHead: class, after its body", () => {
  it("its kind signature and fixity at indent 0", () => {
    expect(
      cut(
        "class a ~> b where type F a :: Type type (~>) :: Type -> Type -> Constraint infixr 4 ~>",
      ),
    ).toEqual([
      "class a ~> b where",
      "  type F a :: Type",
      "type (~>) :: Type -> Type -> Constraint",
      "infixr 4 ~>",
    ]);
    expect(
      cut("class Show a => C a where type T a type C :: Type -> Constraint"),
    ).toEqual([
      "class Show a => C a where",
      "  type T a",
      "type C :: Type -> Constraint",
    ]);
  });

  it("a family, instance or default is still an item", () => {
    expect(
      cut(
        "class C a where type family G a :: Type type instance G a = Int type T a = C",
      ),
    ).toEqual([
      "class C a where",
      "  type family G a :: Type",
      "  type instance G a = Int",
      "  type T a = C",
    ]);
  });
});

describe("cutHead: fallback", () => {
  it.each([
    ["a synonym", "type T = Maybe Int"],
    ["a family", "type family F a :: Type"],
    ["a closed family", "type family F a where F Int = Bool F a = Char"],
    ["a value", "f :: Int -> Int"],
    ["an instance", "instance Show T where"],
    ["unbalanced", "data T = T (Int"],
    ["a close too many", "data T = T Int)"],
    ["a macro at top", "data T = T #ifdef X"],
    ["empty", ""],
  ])("%s", (_, s) => {
    expect(cut(s)).toBeUndefined();
  });
});

describe("markedLines", () => {
  it("a mark run across a cut marks both lines", () => {
    const c = lex("data P = P { x :: Int, y :: Int }");
    const lines = cutHead(c)!;
    const comma = c.findIndex((t) => t[1] === ",");
    const y = c.findIndex((t) => t[1] === "y");
    expect(markedLines(lines, new Set([comma, y]))).toEqual([
      false,
      true,
      true,
      false,
    ]);
  });
});

// One side, marks given by the token texts to mark, in order. "w#n":
// the n-th w from there.
function side(s: string, marked: string[] = [], several?: boolean): SideLines {
  const code = lex(s);
  const marks = new Set<number>();
  let at = 0;
  for (const m of marked) {
    const [w, n] = m.length > 1 && m.includes("#") ? m.split("#") : [m, "1"];
    let k = at - 1;
    for (let c = 0; c < Number(n); c++) {
      k = code.findIndex((t, i) => i > k && t[1] === w);
      if (k === -1) break;
    }
    if (k === -1) throw new Error(`no ${w}`);
    marks.add(k);
    at = k + 1;
  }
  const lines = cutHead(code, several)!;
  return { code, lines, marks: slideCommas(code, lines, marks) };
}

function rows(base: SideLines, head: SideLines): string[] | undefined {
  return pairRows(base, head)?.map((r) => {
    const s = r.kind === "before" ? base : head;
    const g = r.kind === "before" ? "-" : r.kind === "after" ? "+" : " ";
    return g + " ".repeat(r.line.indent) + text(s.code, r.line);
  });
}

describe("pairRows", () => {
  it("Deps: two changes and an insert", () => {
    const base = side(
      "data D = D { a :: Int, b :: IO UiDefaults, c :: Int, d :: Maybe Revspec, e :: IO (), f :: Int }",
      ["UiDefaults", "Revspec"],
    );
    // The diff slid the comma: it marks e's "," and not g's.
    const head = side(
      "data D = D { a :: Int, b :: IO Config, c :: Int, d :: Maybe DiffRequest, e :: IO (), g :: Clock -> IO Computed, f :: Int }",
      [
        "Config",
        "DiffRequest",
        ",#2",
        "g",
        "::",
        "Clock",
        "->",
        "IO",
        "Computed",
      ],
    );
    expect(rows(base, head)).toEqual([
      " data D = D",
      "   { a :: Int,",
      "-    b :: IO UiDefaults,",
      "+    b :: IO Config,",
      "     c :: Int,",
      "-    d :: Maybe Revspec,",
      "+    d :: Maybe DiffRequest,",
      "     e :: IO (),",
      "+    g :: Clock -> IO Computed,",
      "     f :: Int",
      "   }",
    ]);
  });

  it("a deleted field", () => {
    const base = side("data D = D { a :: Int, b :: Int, c :: Int }", [
      "b",
      "::",
      "Int",
      ",",
    ]);
    const head = side("data D = D { a :: Int, c :: Int }");
    expect(rows(base, head)).toEqual([
      " data D = D",
      "   { a :: Int,",
      "-    b :: Int,",
      "     c :: Int",
      "   }",
    ]);
  });

  it("a field added last: the comma moves", () => {
    const base = side("data D = D { a :: Int, b :: Int }");
    const head = side("data D = D { a :: Int, b :: Int, c :: Int }", [
      ",#2",
      "c",
      "::",
      "Int",
    ]);
    expect(rows(base, head)).toEqual([
      " data D = D",
      "   { a :: Int,",
      "-    b :: Int",
      "+    b :: Int,",
      "+    c :: Int",
      "   }",
    ]);
  });

  it("record on one side only: blocks", () => {
    const base = side("data D = D Int Bool");
    const head = side("data D = D { a :: Int, b :: Bool }", [
      "{",
      "a",
      "::",
      ",",
      "b",
      "::",
      "}",
    ]);
    expect(rows(base, head)).toEqual([
      "-data D = D Int Bool",
      "+data D = D",
      "+  { a :: Int,",
      "+    b :: Bool",
      "+  }",
    ]);
  });

  it("several constructors on one side: both cut alike", () => {
    const base = side("data T = A", [], true);
    const head = side("data T = A | B", ["|", "B"], true);
    expect(rows(base, head)).toEqual([" data T", "   = A", "+  | B"]);
  });

  it("unmarked tokens that don't agree: undefined", () => {
    const base = side("data D = D Int");
    const head = side("data D = D Int Bool");
    expect(pairRows(base, head)).toBeUndefined();
  });
});

const same = (n: number): HeadRow => ({
  kind: "same",
  line: { indent: 0, from: n, to: n + 1 },
});
const changed = (n: number): HeadRow => ({
  kind: "after",
  line: { indent: 0, from: n, to: n + 1 },
});
// Rows as letters: s same, c changed, [n] a run of n left out.
const shape = (xs: ReturnType<typeof excerpt>) =>
  xs
    .map((x) =>
      x.kind === "elided"
        ? `[${x.rows.length}]`
        : x.kind === "same"
          ? "s"
          : "c",
    )
    .join("");

describe("excerpt", () => {
  it("keeps row 0, one row of context, elides the rest", () => {
    const rs = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9].map((n) =>
      n === 5 ? changed(n) : same(n),
    );
    expect(shape(excerpt(rs))).toBe("s[3]scs[3]");
  });

  it("shows a run of 1", () => {
    const rs = [0, 1, 2, 3, 4].map((n) => (n === 3 ? changed(n) : same(n)));
    expect(shape(excerpt(rs))).toBe("sssc" + "s");
  });

  it("merges hunks whose context touches", () => {
    const rs = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9].map((n) =>
      n === 3 || n === 6 ? changed(n) : same(n),
    );
    expect(shape(excerpt(rs))).toBe("ssscsscs[2]");
  });

  it("numbers the runs", () => {
    const rs = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10].map((n) =>
      n === 5 ? changed(n) : same(n),
    );
    const ids = excerpt(rs).flatMap((x) => (x.kind === "elided" ? [x.id] : []));
    expect(ids).toEqual([0, 1]);
  });
});

describe("excerpt: the declaration line", () => {
  it("is kept after a kind signature", () => {
    const code = lex(
      "type R :: Type data R = R { a :: Int, b :: Int, c :: Int, d :: Int, e :: Int }",
    );
    const lines = cutHead(code)!;
    const main = mainLine(code, lines);
    expect(text(code, main!)).toBe("data R = R");
    const e = code.findIndex((t) => t[1] === "e");
    const rs: HeadRow[] = lines.map((l) => ({
      kind: l.from <= e && e < l.to ? "after" : "same",
      line: l,
    }));
    // Rows: kind sig, data, {a, b, c, d, e, }. Without main: s[4]sc s.
    expect(shape(excerpt(rs, main))).toBe("ss[3]scs");
    expect(shape(excerpt(rs))).toBe("s[4]scs");
  });
});

describe("capLines", () => {
  const ls = (n: number): HeadLine[] =>
    Array.from({ length: n }, (_, i) => ({ indent: 0, from: i, to: i + 1 }));
  it("15 lines: all", () => {
    expect(capLines(ls(15))).toMatchObject({ hidden: 0 });
    expect(capLines(ls(15)).shown).toHaveLength(15);
  });
  it("16 lines: 12 and 4 hidden", () => {
    expect(capLines(ls(16)).shown).toHaveLength(12);
    expect(capLines(ls(16)).hidden).toBe(4);
  });
});
