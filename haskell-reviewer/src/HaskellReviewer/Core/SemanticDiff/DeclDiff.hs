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
  )
where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector qualified as Vector
import HaskellReviewer.Core.Decls (Extent (..), Part (..), PartRole (..), mkExtent)
import HaskellReviewer.Core.LineDiff
  ( LineDiff (..),
    Run (..),
    Whitespace (..),
    diffLines,
    lineDiff,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))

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

-- | Run both functions once, on one thread, before request threads do.
warmUpDeclDiff :: IO ()
warmUpDeclDiff =
  forM_ [KeepWhitespace, IgnoreWhitespace] $ \ws -> do
    let b = declLines (Text.pack "f :: A\n-- x\nf = 1\n") (extent 3)
        h = declLines (Text.pack "f :: B\n-- y\n-- z\nf = 2\n") (extent 4)
        extent l = mkExtent (part 1 7 HeadPart NonEmpty.:| [part l 6 BodyPart])
        part l c r = Part {span = Span (Line l) (Col 1) (Line l) (Col c), role = r}
    d <- evaluate (declDiff ws Pair {head = h, base = b})
    _ <- evaluate (sum (map (.count) d.runs) + length (concat d.lines))
    pure ()
