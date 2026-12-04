{-# LANGUAGE StrictData #-}

-- | Which head tokens of a signature change differ (SPEC §4.6, layout).
-- Pure. See Note [Head marks].
module HaskellReviewer.Core.SemanticDiff.HeadMarks
  ( -- * Marks
    HeadSource (..),
    headMarks,
    HeadCode (..),
    headCode,
    warmUpHeadMarks,

    -- * For tests
    TokenKey (..),
    TokenMark (..),
    tokenClasses,
    tokenMarks,
  )
where

import Control.Exception (evaluate)
import Data.List (mapAccumL)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector.Unboxed qualified as VU
import HaskellReviewer.Core.Code (Code, CodeClass (..), CodeToken (..))
import HaskellReviewer.Core.Decls (Extent, Part (..), PartRole (..), headTokens, mkExtent)
import HaskellReviewer.Core.LineDiff.Myers (MyersResult (..), myersCore)
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.SourceText (SourceLines, sliceSpan, sourceLines)
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens (Token (..), TokenClass (..), Tokens, tokensFromList)

{- Note [Head marks]

A signature change shows the old and new heads with the tokens that
differ marked. The tokens are 'headTokens' (comments and Haddock left
out), as the change classes take them (Note [Semantic diff] in
"HaskellReviewer.Core.SemanticDiff"). Two tokens are the same when
their kind and text are: each distinct (kind, text) gets a number, and
Myers ('myersCore', no trim or discard pass) diffs the two number lists.
Each changed token gives one span.

Names are as written: a renamed declaration's own name is marked, and
so is an instance variable renamed throughout (the change classes
rename those first; here we show the text as it is).

A signature change can have no marks at all: when only the instance
form or strategy, or a WARNING or DEPRECATED pragma, changed.

The core is minimal below git's cost limits. Over them (very long
heads), the marks are still right, just maybe more than needed.
-}

-- | One side of a declaration: its file's lines and tokens, and its
-- extent.
data HeadSource = HeadSource
  { lines :: SourceLines,
    tokens :: Tokens,
    extent :: Extent
  }

-- | What makes two head tokens the same.
data TokenKey = TokenKey
  { kind :: TokenClass,
    text :: Text
  }
  deriving (Eq, Ord, Show)

-- | Is a token in the other side's head too, in the diff?
data TokenMark = SameToken | ChangedToken
  deriving (Eq, Show)

-- | A head token and its key.
data HeadToken = HeadToken
  { span :: Span,
    key :: TokenKey
  }

-- | The spans of the head tokens that differ, on each side, in order.
-- Both can be empty, even for a signature change.
-- See Note [Head marks].
headMarks :: Pair HeadSource -> Pair [Span]
headMarks p =
  Pair {head = changed ts.head marks.head, base = changed ts.base marks.base}
  where
    ts = fmap sideTokens p
    marks = tokenMarks (fmap (map (.key)) ts)
    changed toks ms = [t.span | (t, ChangedToken) <- zip toks ms]
    sideTokens s =
      [ HeadToken {span = t.span, key = TokenKey {kind = t.kind, text = text}}
      | t <- headTokens s.tokens s.extent,
        let text = sliceSpan s.lines t.span
      ]

-- | A head as code, and which of its tokens are marked.
data HeadCode = HeadCode
  { -- | The head tokens, comments and Haddock left out, with a space
    -- for each gap, as the docs page has them (Note [Code tokens] in
    -- "HaskellReviewer.Core.Code"). No links.
    code :: Code,
    -- | Indexes in 'code' of the marked tokens, in order.
    marks :: [Int]
  }
  deriving (Eq, Show)

-- | The head of one side as code, with the tokens at these spans
-- (from 'headMarks') marked. A value with no signature has no head
-- tokens: empty code.
headCode :: HeadSource -> [Span] -> HeadCode
headCode s marked =
  HeadCode
    { code = map fst items,
      marks = [i | (i, (_, Just sp)) <- zip [0 ..] items, Set.member sp wanted]
    }
  where
    wanted = Set.fromList marked
    items = go Nothing (headTokens s.tokens s.extent)
    go prev = \case
      [] -> []
      t : ts ->
        let text = sliceSpan s.lines t.span
            tok = CodeToken {kind = Tok t.kind, text = text, link = Nothing, outer = 0}
            rest = (tok, Just t.span) : go (Just t.span) ts
         in case prev of
              Just p
                | (p.endLine, p.endCol) /= (t.span.startLine, t.span.startCol) ->
                    (space, Nothing) : rest
              _ -> rest
    space = CodeToken {kind = Space, text = " ", link = Nothing, outer = 0}

-- | The mark of each token, base against head.
tokenMarks :: Pair [TokenKey] -> Pair [TokenMark]
tokenMarks keys =
  Pair {head = marks r.changed2, base = marks r.changed1}
  where
    cs = tokenClasses keys
    r = myersCore cs.base cs.head
    marks = map (\c -> if c then ChangedToken else SameToken) . VU.toList

-- | A number per distinct key, the same on both sides.
tokenClasses :: Pair [TokenKey] -> Pair (VU.Vector Int)
tokenClasses keys = Pair {head = VU.fromList hs, base = VU.fromList bs}
  where
    (afterBase, bs) = mapAccumL classOf Map.empty keys.base
    (_, hs) = mapAccumL classOf afterBase keys.head
    classOf m k = case Map.lookup k m of
      Just c -> (m, c)
      Nothing -> let c = Map.size m in (Map.insert k c m, c)

-- | Run 'headMarks' once, on one thread, before request threads do.
warmUpHeadMarks :: IO ()
warmUpHeadMarks = do
  let side t =
        HeadSource
          { lines = sourceLines (Text.pack t),
            tokens =
              tokensFromList
                [tok 1 2 VarId, tok 3 5 Special, tok 6 9 ConId, tok 10 12 Comment],
            extent = mkExtent (Part {span = at 1 12, role = HeadPart} :| [])
          }
      tok a b k = Token {span = at a b, kind = k}
      at a b = Span (Line 1) (Col a) (Line 1) (Col b)
      m = headMarks Pair {head = side "f :: Int --", base = side "f :: Foo --"}
  _ <- evaluate (length (concat m))
  let c = headCode (side "f :: Int --") m.head
  _ <- evaluate (sum c.marks + sum [Text.length t.text | t <- c.code])
  pure ()
