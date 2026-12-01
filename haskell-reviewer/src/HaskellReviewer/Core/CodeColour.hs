{-# LANGUAGE StrictData #-}

-- | Colours for Haskell code that isn't a module: Markdown code blocks
-- and @\@...\@@ code in Haddock comments (SPEC §5.6, D-373). GHC's lexer,
-- as for a module. Pure. See Note [Code in comments].
module HaskellReviewer.Core.CodeColour
  ( snippetPieces,
    colourCode,
  )
where

import Data.List (mapAccumL)
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Parser (lexSnippet)
import HaskellReviewer.Core.Project (ModuleName (..))
import HaskellReviewer.Core.RelPath (relPathText)
import HaskellReviewer.Core.RichText
  ( AnchorRef (..),
    FileRef (..),
    Hyperlink (..),
    Inline (..),
    ModLink (..),
    NameRef (..),
    Piece (..),
    urlText,
  )
import HaskellReviewer.Core.SourceText (sliceSpan, sourceLines)
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import HaskellReviewer.Core.Tokens (Token (..), displayClass, tokenList)

{- Note [Code in comments]

Haddock code (@\@...\@@) can hold markup: a name, a link, emphasis.
We lex the code's whole text, as the page shows it, and cut each plain
piece of text where the colour changes. Other inlines keep their shape
(a name stays a link); they only count for the lexer. If the code
doesn't lex, it stays plain.

Done when the page is encoded, like the names (Note [Local doc links]
in "HaskellReviewer.Core.DocLinks"): the model keeps the parse only.
-}

-- | The text cut where the colour changes. 'Nothing' if it doesn't lex.
snippetPieces :: Text -> Maybe [Piece]
snippetPieces t = lexed <$> lexSnippet t
  where
    src = sourceLines t
    nLines = length (Text.splitOn "\n" t)
    slice a b = sliceSpan src (Span (fst a) (snd a) (fst b) (snd b))
    lexed ts =
      let coloured = [(tk, d) | tk <- tokenList ts, Just d <- [displayClass tk.kind]]
          go cur = \case
            [] -> [Piece Nothing (slice cur (Line (fromIntegral nLines), Col maxBound))]
            (tk, d) : rest ->
              let s = (tk.span.startLine, tk.span.startCol)
                  e = (tk.span.endLine, tk.span.endCol)
               in Piece Nothing (slice cur s) : Piece (Just d) (slice s e) : go e rest
       in merge (filter (\p -> not (Text.null p.text)) (go (Line 1, Col 1) coloured))
    merge = \case
      Piece Nothing a : Piece Nothing b : rest -> merge (Piece Nothing (a <> b) : rest)
      p : rest -> p : merge rest
      [] -> []

-- | Code with colours: plain text cut into 'Coloured' pieces. See Note
-- [Code in comments].
colourCode :: [Inline] -> [Inline]
colourCode is = case snippetPieces whole of
  -- The check: a CR or a BOM would make the pieces shorter.
  Just ps | Text.concat (map (.text) ps) == whole -> snd (cutAll ps is)
  _ -> is
  where
    whole = Text.concat (map shown is)

cutAll :: [Piece] -> [Inline] -> ([Piece], [Inline])
cutAll ps is = concat <$> mapAccumL cut ps is

-- | One inline, and the pieces after it: its text takes as many.
cut :: [Piece] -> Inline -> ([Piece], [Inline])
cut ps = \case
  Str t ->
    let (here, rest) = takeText (Text.length t) ps
     in (rest, map piece here)
  Emphasis xs -> pure . Emphasis <$> cutAll ps xs
  Bold xs -> pure . Bold <$> cutAll ps xs
  Strike xs -> pure . Strike <$> cutAll ps xs
  Code xs -> pure . Code <$> cutAll ps xs
  i -> (snd (takeText (Text.length (shown i)) ps), [i])
  where
    piece p = maybe (Str p.text) (`Coloured` p.text) p.display

-- | The first n characters of the pieces, and the rest.
takeText :: Int -> [Piece] -> ([Piece], [Piece])
takeText n ps
  | n <= 0 = ([], ps)
  | otherwise = case ps of
      [] -> ([], [])
      p : rest
        | l <= n -> let (a, b) = takeText (n - l) rest in (p : a, b)
        | otherwise ->
            let (a, b) = Text.splitAt n p.text
             in ([p {text = a}], p {text = b} : rest)
        where
          l = Text.length p.text

-- | The text the page shows for an inline.
shown :: Inline -> Text
shown = \case
  Str t -> t
  Emphasis xs -> all_ xs
  Bold xs -> all_ xs
  Code xs -> all_ xs
  Strike xs -> all_ xs
  Coloured _ t -> t
  Math _ t -> t
  Link l -> maybe (urlText l.url) all_ l.label
  Name r -> r.written
  ModuleLink l -> maybe (let ModuleName m = l.name in m) all_ l.label
  FileLink l -> maybe (relPathText l.path) all_ l.label
  AnchorLink l -> maybe ("#" <> l.anchor) all_ l.label
  where
    all_ = Text.concat . map shown
