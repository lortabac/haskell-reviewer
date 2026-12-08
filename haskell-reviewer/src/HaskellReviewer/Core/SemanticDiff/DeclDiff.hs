{-# LANGUAGE StrictData #-}

-- | The diff of one declaration (SPEC §4.6, "expand"): the whole lines
-- of its extent on each side, line diffed. Pure; computed on request.
-- See Note [Declaration diff].
module HaskellReviewer.Core.SemanticDiff.DeclDiff
  ( -- * Types
    DeclLine (..),
    CodeLineAt (..),
    ElidedLines (..),
    DeclDiff (..),

    -- * Operations
    declLines,
    declDiff,
    warmUpDeclDiff,

    -- * Line marks
    ColRange (..),
    LineMarks,
    lineMarks,
    maxLineTokens,
    maxDeclTokens,

    -- * For tests
    pairedLines,
  )
where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector qualified as Vector
import HaskellReviewer.Core.Decls (Extent (..), Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.LineDiff
  ( LineDiff (..),
    Op (..),
    Run (..),
    Whitespace (..),
    diffLines,
    lineDiff,
  )
import HaskellReviewer.Core.SemanticDiff.HeadMarks
  ( TokenKey (..),
    TokenMark (..),
    tokenMarks,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens
  ( Token (..),
    TokenClass (..),
    Tokens,
    tokenAt,
    tokenIndexFrom,
    tokensFromList,
  )

{- Note [Declaration diff]

What an expanded entry shows. 'declLines' takes the whole lines of each
extent part, in order. Parts on the same line or on touching lines
merge. Between parts that don't touch there is one 'Elided' line with
the count of lines left out (a class's methods, a comment between a
signature and its equations).

'declDiff' runs the line diff (SPEC §11.4.7) on the two sides' lines.
An elided line is the line "\0" on both sides, so elisions can match,
even with other counts, and so can a real "\0" line. Each 'DeclLine' is
one line of the runs. The sides can be in two files (a moved
declaration). Added or Removed: the other side is [], so all lines are
Insert or Delete.

Known limit: the lines are joined with "\n" and the line diff cuts them
again, so a few things the file diff sees are lost. A final newline
added or removed (each line gets one), a line that still ends in "\r"
after the first cut ("a\r\r\n"), a U+FEFF at the start of the first
line: these count as equal here.

The caller runs it under the line diff's time limit.

No top-level Text values here (Q-RTS-BLACKHOLE). 'warmUpDeclDiff'
runs it once anyway, in case GHC floats a literal out.
-}

{- Note [Line marks]

In a changed block of the diff (runs between two Equal runs), the i-th
removed line pairs with the i-th added one, as the client's split view
pairs them. Extra lines on one side get no pair. For each pair,
'lineMarks' says which tokens differ. It works like head marks (Note
[Head marks] in "HaskellReviewer.Core.SemanticDiff.HeadMarks"): each
distinct (kind, text) of the two lines gets a number, and 'myersCore'
diffs the two lists of numbers.

A line's tokens are the file's tokens on that line, comments and
Haddock too. A token over several lines (a block comment) counts as
its piece on each line. Tokens are after CPP: a line with no token (a
line CPP leaves out, a blank line) gives no marks, and neither does
its pair (all of that line would be marked). Whitespace is no token.

A mark is a column range (code points from 1, end exclusive). Changed
tokens next to each other (only spaces between) make one range.

Limits, so a strange line stays cheap:

- a line with more than 'maxLineTokens' tokens: its pair has no marks;
- more than 'maxDeclTokens' tokens on all paired lines: no marks at
  all;
- more than half the tokens changed on both lines: no marks for the
  pair. Such lines have little in common, the marks would be noise.

The caller runs it with the diff, under the same time limit.
-}

-- | One line of a declaration's side.
data DeclLine
  = CodeLine CodeLineAt
  | -- | Lines between two parts that don't touch.
    Elided ElidedLines
  deriving (Eq, Show)

-- | A line of the file, as the line diff cuts it.
data CodeLineAt = CodeLineAt
  { line :: Line,
    text :: Text
  }
  deriving (Eq, Show)

-- | How many lines are left out: at least 1.
newtype ElidedLines = ElidedLines Int
  deriving (Eq, Show)

-- | The diff of a declaration's two sides.
data DeclDiff = DeclDiff
  { lines :: Pair [DeclLine],
    -- | As 'LineDiff's runs. Each 'DeclLine' counts as one line.
    runs :: [Run]
  }
  deriving (Eq, Show)

-- | The lines of an extent in a file's text. See Note [Declaration diff].
declLines :: Text -> Extent -> [DeclLine]
declLines text e = case map partLines (NonEmpty.toList e.parts) of
  [] -> []
  r : rs -> go r rs
  where
    ls = Vector.fromList (diffLines text)
    -- A line past the end of the text gives nothing.
    code l =
      [ CodeLine CodeLineAt {line = Line (fromIntegral l), text = t}
      | Just t <- [ls Vector.!? (fromIntegral l - 1)]
      ]
    block r = concatMap code [r.from .. r.to]
    go r [] = block r
    go r (next : more)
      | next.from <= r.to + 1 = go r {to = max r.to next.to} more
      | otherwise =
          block r
            <> [Elided (ElidedLines (fromIntegral (next.from - r.to - 1)))]
            <> go next more

-- | Whole lines. Plain numbers, not 'Line', for the +1 and -1 below.
data Lines = Lines {from :: Word, to :: Word}

-- | The lines a part covers. The end column is exclusive: a part that
-- ends at column 1 doesn't cover that line.
partLines :: Part -> Lines
partLines p = Lines {from = l1, to = if c2 <= 1 && l2 > l1 then l2 - 1 else l2}
  where
    Span (Line a) _ (Line b) (Col c) = p.span
    l1 = fromIntegral a
    l2 = fromIntegral b
    c2 = fromIntegral c :: Word

-- | Diff the lines of two sides. See Note [Declaration diff].
declDiff :: Whitespace -> Pair [DeclLine] -> DeclDiff
declDiff ws ls = DeclDiff {lines = ls, runs = (lineDiff ws (fmap render ls)).runs}
  where
    render = Text.concat . concatMap (\l -> [lineText l, Text.singleton '\n'])
    lineText = \case
      CodeLine c -> c.text
      Elided _ -> Text.singleton '\0'

-- | A column range on a line: code points from 1, end exclusive.
data ColRange = ColRange
  { start :: Col,
    end :: Col
  }
  deriving (Eq, Show)

-- | A side's marks, by the index of the line in that side's lines
-- (from 0). Lines with no marks are not there.
type LineMarks = IntMap (NonEmpty ColRange)

-- | More tokens than this on a line: no marks for its pair. See Note
-- [Line marks].
maxLineTokens :: Int
maxLineTokens = 500

-- | More tokens than this on all paired lines: no marks. See Note
-- [Line marks].
maxDeclTokens :: Int
maxDeclTokens = 20_000

-- | The tokens that differ on the paired lines of a diff, each side's
-- lines with its file's tokens. See Note [Line marks].
lineMarks :: Pair Tokens -> Pair [DeclLine] -> [Run] -> Pair LineMarks
lineMarks toks ls runs
  | sum (map size found) > maxDeclTokens = Pair {base = IntMap.empty, head = IntMap.empty}
  | otherwise = Pair {base = keep (.base) (.base), head = keep (.head) (.head)}
  where
    vs = fmap Vector.fromList ls
    found =
      [ Pair {base = b, head = h}
      | i <- pairedLines runs,
        Just b <- [lineAt toks.base vs.base i.base],
        Just h <- [lineAt toks.head vs.head i.head]
      ]
    size p = length p.base.pieces + length p.head.pieces
    marked = [(p, m) | p <- found, Just m <- [pairMarks (fmap (.pieces) p)]]
    -- A side's line and its marks: two pickers, one per type.
    keep line marks =
      IntMap.fromList
        [(i.index, r :| rs) | (p, m) <- marked, let i = line p, r : rs <- [marks m]]
    lineAt ts v i = case v Vector.!? i of
      Just (CodeLine c) -> Just LineAt {index = i, pieces = linePieces ts c}
      _ -> Nothing

-- | The pairs of a diff's changed blocks: the index of each side's
-- line, from 0. See Note [Line marks].
pairedLines :: [Run] -> [Pair Int]
pairedLines = go 0 0
  where
    go _ _ [] = []
    go b h rs@(r : more) = case r.op of
      Equal -> go (b + r.count) (h + r.count) more
      _ ->
        let (block, rest) = break (\x -> x.op == Equal) rs
            dels = sum [x.count | x <- block, x.op == Delete]
            ins = sum [x.count | x <- block, x.op == Insert]
            pairs = zipWith (\x y -> Pair {base = x, head = y})
         in pairs [b .. b + dels - 1] [h .. h + ins - 1] <> go (b + dels) (h + ins) rest

-- | A paired line: its index and its tokens.
data LineAt = LineAt
  { index :: Int,
    pieces :: [Piece]
  }

-- | A token's piece on one line.
data Piece = Piece
  { range :: ColRange,
    key :: TokenKey
  }

-- | The marks of a pair, or none. See Note [Line marks].
pairMarks :: Pair [Piece] -> Maybe (Pair [ColRange])
pairMarks ps
  | any null ps = Nothing
  | any (\p -> length p > maxLineTokens) ps = Nothing
  | mostly ms.base && mostly ms.head = Nothing
  | otherwise = Just Pair {base = ranges ps.base ms.base, head = ranges ps.head ms.head}
  where
    ms = tokenMarks (fmap (map (.key)) ps)
    mostly m = 2 * length (filter (== ChangedToken) m) > length m
    ranges p m = merge (zip (map (.range) p) m)
    -- Changed pieces in a row make one range.
    merge = \case
      [] -> []
      (r, ChangedToken) : rest ->
        let (run, after) = span ((== ChangedToken) . snd) rest
            final = case reverse run of
              (x, _) : _ -> x.end
              [] -> r.end
         in ColRange {start = r.start, end = final} : merge after
      (_, SameToken) : rest -> merge rest

-- | The pieces of the tokens on a code line, in order.
linePieces :: Tokens -> CodeLineAt -> [Piece]
linePieces ts c = slices 1 c.text (concatMap cut (before <> from first))
  where
    Line l = c.line
    width = fromIntegral (Text.length c.text) :: Word
    first = tokenIndexFrom ts c.line (Col 1)
    -- A token from an earlier line that goes on into this one.
    before =
      [ t
      | Just t <- [tokenAt ts (first - 1)],
        (t.span.endLine, t.span.endCol) > (c.line, Col 1)
      ]
    from i = case tokenAt ts i of
      Just t | t.span.startLine == c.line -> t : from (i + 1)
      _ -> []
    cut t =
      let Span (Line sl) (Col sc) (Line el) (Col ec) = t.span
          a = if sl == l then fromIntegral sc else 1 :: Word
          b = min (width + 1) (if el == l then fromIntegral ec else width + 1)
       in [(a, b, t.kind) | a < b]
    -- One walk along the line. Tokens don't overlap; if they did, a
    -- piece would start where the last one ended (max), not wrap.
    slices _ _ [] = []
    slices pos t ((a0, b, k) : rest) =
      let a = max pos a0
          rest' = Text.drop (fromIntegral (a - pos)) t
          (s, t') = Text.splitAt (fromIntegral (b - a)) rest'
          r = ColRange {start = Col (fromIntegral a), end = Col (fromIntegral b)}
       in if a >= b
            then slices pos t rest
            else Piece {range = r, key = TokenKey {kind = k, text = s}} : slices b t' rest

-- | Run 'declLines', 'declDiff' and 'lineMarks' once, on one thread,
-- before request threads do.
warmUpDeclDiff :: IO ()
warmUpDeclDiff =
  forM_ [KeepWhitespace, IgnoreWhitespace] $ \ws -> do
    let b = declLines (Text.pack "f :: A\n-- x\nf = 1\n") (extent 3)
        h = declLines (Text.pack "f :: B\n-- y\n-- z\nf = 2\n") (extent 4)
        extent l = mkExtent (part 1 7 HeadPart NonEmpty.:| [part l 6 BodyPart])
        part l c r = Part {span = Span (Line l) (Col 1) (Line l) (Col c), role = r}
        toks =
          tokensFromList
            [tok 1 1 2 VarId, tok 1 3 5 Special, tok 1 6 7 ConId, tok 2 1 5 Comment]
        tok l x y k = Token {span = Span (Line l) (Col x) (Line l) (Col y), kind = k}
    d <- evaluate (declDiff ws Pair {head = h, base = b})
    _ <- evaluate (sum (map (.count) d.runs) + length (concat d.lines))
    let m = lineMarks Pair {head = toks, base = toks} d.lines d.runs
    _ <- evaluate (sum [length rs | s <- [m.base, m.head], rs <- IntMap.elems s])
    pure ()
