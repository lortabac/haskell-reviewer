-- | Rough renderings of entries, text and HTML (§7 of the plan).
-- Throwaway spike code.
module Render
  ( renderText,
    renderHtml,
    declDiff,
  )
where

import Classify
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector.Unboxed qualified as VU
import HaskellReviewer.Core.LineDiff (LineDiff (..), Op (..), Run (..), Whitespace (..), lineDiff)
import HaskellReviewer.Core.LineDiff.Myers (MyersResult (..), myersCore)
import HaskellReviewer.Core.Sides (Pair (..))
import Match
import Numeric (showFFloat)
import Units

-- | What the entry shows as its head: the WARNING / DEPRECATED pragma
-- tokens, then the head tokens.
headToks :: Unit -> [Text]
headToks u = u.streams.sigPragma <> u.streams.head

-- | Changed flags of two token lists.
marks :: [Text] -> [Text] -> ([Bool], [Bool])
marks a b = (VU.toList r.changed1, VU.toList r.changed2)
  where
    ids = Map.fromList (zip (a <> b) [0 :: Int ..])
    v xs = VU.fromList [Map.findWithDefault 0 x ids | x <- xs]
    r = myersCore (v a) (v b)

extentOf :: Ref -> Text
extentOf r = Text.intercalate "\n⋯\n" r.unit.streams.text

-- | Unified diff of the two extents ("-", "+", " ").
declDiff :: Entry -> [(Char, Text)]
declDiff e = go d.runs bl hl
  where
    bt = maybe "" extentOf e.base
    ht = maybe "" extentOf e.head
    bl = if Text.null bt then [] else Text.splitOn "\n" bt
    hl = if Text.null ht then [] else Text.splitOn "\n" ht
    d = lineDiff KeepWhitespace Pair {head = ht, base = bt}
    go [] _ _ = []
    go (r : rs) bs hs = case r.op of
      Equal -> [(' ', x) | x <- take r.count hs] <> go rs (drop r.count bs) (drop r.count hs)
      Delete -> [('-', x) | x <- take r.count bs] <> go rs (drop r.count bs) hs
      Insert -> [('+', x) | x <- take r.count hs] <> go rs bs (drop r.count hs)

loc :: Maybe Ref -> Text
loc = \case
  Nothing -> "-"
  Just r -> r.path <> ":" <> tshow r.unit.firstLine <> "-" <> tshow r.unit.lastLine

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

firstLine :: Entry -> Text
firstLine e =
  "["
    <> classText e.cls
    <> "]"
    <> mconcat [" (" <> f <> ")" | f <- entryFlags e]
    <> " "
    <> entryModule e
    <> " · "
    <> entryId e
    <> "   base "
    <> loc e.base
    <> " → head "
    <> loc e.head
    <> maybe "" (\s -> "   inferred, score " <> Text.pack (showFFloat (Just 2) s "")) e.score

why :: Entry -> Text
why e = "Why: " <> (if null e.bits then "-" else Text.intercalate ", " e.bits)

markedText :: Text -> Text -> [Text] -> [Bool] -> Text
markedText open close ts fs =
  Text.unwords [if f then open <> t <> close else t | (t, f) <- zip ts fs]

renderText :: Entry -> Text
renderText e =
  Text.unlines $
    [firstLine e]
      <> heads
      <> [why e, "Diff:"]
      <> [Text.singleton c <> " " <> l | (c, l) <- declDiff e]
  where
    heads = case (e.base, e.head) of
      (Just b, Just h)
        | e.cls == Signature ->
            let (mb, mh) = marks (headToks b.unit) (headToks h.unit)
             in [ "old: " <> markedText "[-" "-]" (headToks b.unit) mb,
                  "new: " <> markedText "{+" "+}" (headToks h.unit) mh
                ]
        | otherwise -> ["head: " <> Text.unwords (headToks h.unit)]
      (_, Just h) -> ["head: " <> Text.unwords (headToks h.unit)]
      (Just b, _) -> ["head (base): " <> Text.unwords (headToks b.unit)]
      _ -> []

esc :: Text -> Text
esc = Text.replace "<" "&lt;" . Text.replace ">" "&gt;" . Text.replace "&" "&amp;"

renderHtml :: Entry -> Text
renderHtml e =
  Text.unlines $
    [ "<section class=entry>",
      "<p class=first><span class=badge>"
        <> esc (classText e.cls)
        <> "</span> "
        <> mconcat ["<span class=flag>" <> esc f <> "</span> " | f <- entryFlags e]
        <> "<b>"
        <> esc (entryModule e <> " · " <> entryId e)
        <> "</b> <small>base "
        <> esc (loc e.base)
        <> " → head "
        <> esc (loc e.head)
        <> maybe "" (\s -> " · inferred " <> Text.pack (showFFloat (Just 2) s "")) e.score
        <> "</small></p>"
    ]
      <> heads
      <> [ "<p class=why>" <> esc (why e) <> "</p>",
           "<details><summary>Diff of this declaration</summary><pre>"
             <> mconcat [line c l | (c, l) <- declDiff e]
             <> "</pre></details>",
           "</section>"
         ]
  where
    line c l = case c of
      '-' -> "<del>- " <> esc l <> "</del>\n"
      '+' -> "<ins>+ " <> esc l <> "</ins>\n"
      _ -> "  " <> esc l <> "\n"
    code xs = "<pre class=head>" <> xs <> "</pre>"
    heads = case (e.base, e.head) of
      (Just b, Just h)
        | e.cls == Signature ->
            let (mb, mh) = marks (headToks b.unit) (headToks h.unit)
                m tag ts fs = Text.unwords [if f then "<" <> tag <> ">" <> esc t <> "</" <> tag <> ">" else esc t | (t, f) <- zip ts fs]
             in [code (m "del" (headToks b.unit) mb), code (m "ins" (headToks h.unit) mh)]
        | otherwise -> [code (esc (Text.unwords (headToks h.unit)))]
      (_, Just h) -> [code (esc (Text.unwords (headToks h.unit)))]
      (Just b, _) -> [code (esc (Text.unwords (headToks b.unit)))]
      _ -> []
