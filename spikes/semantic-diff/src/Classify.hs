-- | Compare two units: one primary class and reason bits (G3, D-40).
-- Throwaway spike code.
module Classify
  ( Class (..),
    classText,
    Verdict (..),
    compareUnits,
    normaliseOwn,
  )
where

import Data.Char (isAlphaNum, isLower, isSpace)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Units

-- | Primary class, plus our own "moved or renamed only" (G4).
data Class
  = Added
  | Removed
  | Signature
  | Body
  | Docs
  | Formatting
  | MovedOrRenamedOnly
  | Unchanged
  deriving (Eq, Ord, Show)

classText :: Class -> Text
classText = \case
  Added -> "added"
  Removed -> "removed"
  Signature -> "signature"
  Body -> "body"
  Docs -> "docs"
  Formatting -> "formatting"
  MovedOrRenamedOnly -> "moved-or-renamed-only"
  Unchanged -> "unchanged"

data Verdict = Verdict
  { cls :: Class,
    docsAlso :: Bool,
    bits :: [Text]
  }

-- | Base unit, head unit. The caller says if the pair moved or was
-- renamed: then equal streams give 'MovedOrRenamedOnly'.
compareUnits :: Bool -> Bool -> Unit -> Unit -> Verdict
compareUnits flagged settingsDiffer b h
  | textEq && not formDiff && not settingsDiffer =
      Verdict (if flagged then MovedOrRenamedOnly else Unchanged) False []
  -- Other parse settings (CPP flags, extensions): equal text can still
  -- give other tokens.
  | textEq && not formDiff && not streamsDiffer =
      Verdict (if flagged then MovedOrRenamedOnly else Unchanged) False []
  | otherwise = Verdict cls docsAlso bits
  where
    textEq = b.streams.text == h.streams.text
    streamsDiffer =
      rawHeadDiff || sigPrag || bodyDiff || bodyPrag || docsDiffer || commentsDiff
    sb = b.streams
    sh = h.streams
    formDiff = b.form /= h.form
    rawHeadDiff = sb.head /= sh.head
    -- Instances: heads equal up to a renaming of variables (D-20).
    alphaOnly = rawHeadDiff && b.kind == KInstance && alpha sb.head == alpha sh.head
    headDiff = rawHeadDiff && not alphaOnly
    sigPrag = sb.sigPragma /= sh.sigPragma
    bodyDiff = sb.body /= sh.body
    bodyPrag = sb.bodyPragma /= sh.bodyPragma
    docsDiffer = sb.docs /= sh.docs
    -- Only counted: G3 says any Haddock change is docs.
    docsReflow = docsDiffer && docWords sb.docs == docWords sh.docs
    commentsDiff = sb.comments /= sh.comments
    tokensSame = sb.allTokens == sh.allTokens
    cppOnly =
      not textEq && tokensSame && map noSpace sb.text /= map noSpace sh.text
    whitespace = not textEq && tokensSame && not cppOnly
    bits =
      [ n
      | (n, True) <-
          [ ("head", headDiff),
            ("form", formDiff),
            ("sig-pragma", sigPrag),
            ("body", bodyDiff),
            ("body-pragma", bodyPrag),
            ("docs", docsDiffer),
            ("docs-reflow", docsReflow),
            ("settings", textEq && settingsDiffer),
            ("comments", commentsDiff),
            ("fmt", whitespace),
            ("alpha-only", alphaOnly),
            ("cpp-excluded-only", cppOnly)
          ]
      ]
    primary
      | headDiff || formDiff || sigPrag = Signature
      | bodyDiff || bodyPrag = Body
      | docsDiffer = Docs
      | otherwise = Formatting
    onlyAlpha = alphaOnly && all (`elem` ["alpha-only", "fmt"]) bits
    cls
      | onlyAlpha && not flagged = Unchanged
      | flagged && primary == Formatting = MovedOrRenamedOnly
      | otherwise = primary
    docsAlso = docsDiffer && cls `elem` [Signature, Body]

-- | Words of the docs, comment marks left out. Equal words: a reflow
-- (a count only; it also misses paragraph breaks and code blocks).
docWords :: [Text] -> [Text]
docWords ds = [w | w <- Text.words (Text.unwords ds), w `notElem` ["--", "|", "^", "{-|", "{-", "-}", "-- |"]]

noSpace :: Text -> Text
noSpace = Text.filter (not . isSpace)

-- | Lower-case names to their first place, so @Show a => Show (T a)@
-- and @Show b => Show (T b)@ are equal. Keywords too: same on both
-- sides anyway.
alpha :: [Text] -> [Text]
alpha = go Map.empty
  where
    go _ [] = []
    go m (t : ts)
      | Just (c, _) <- Text.uncons t,
        isLower c || c == '_' =
          case Map.lookup t m of
            Just n -> n : go m ts
            Nothing ->
              let n = "\0v" <> Text.pack (show (Map.size m))
               in n : go (Map.insert t n m) ts
      | otherwise = t : go m ts

-- | Own name to a placeholder, for renamed pairs (G5). In the token
-- streams: tokens equal to the name. A pragma token that holds the name
-- among other text keeps it. In the part texts (for the text and CPP
-- checks) and in Haddock: the name as a whole word, so @go@ in @goal@
-- stays, and @'process'@ in a doc is the name. Plain comments stay.
normaliseOwn :: Unit -> Unit
normaliseOwn u = case unitName u of
  Nothing -> u
  Just n ->
    let f x = if x == n then "\0SELF" else x
        s = u.streams
        docSet = Set.fromList s.docs
        g x
          | x `Set.member` docSet = replaceWord n x
          | otherwise = f x
     in u
          { streams =
              s
                { head = map f s.head,
                  body = map f s.body,
                  sigPragma = map f s.sigPragma,
                  bodyPragma = map f s.bodyPragma,
                  allTokens = map g s.allTokens,
                  docs = map (replaceWord n) s.docs,
                  text = map (replaceWord n) s.text
                }
          }

-- | Replace the name where it is a whole word: the characters next to
-- it are not name characters of its kind (letters for a name, symbols
-- for an operator). A @'@ before the name that does not end a name is
-- Haddock's quote (@'name'@), and so is a @'@ right after it then.
replaceWord :: Text -> Text -> Text
replaceWord n t = case Text.breakOn n t of
  (pre, rest)
    | Text.null rest -> t
    | otherwise ->
        let post = Text.drop (Text.length n) rest
            before = snd <$> Text.unsnoc pre
            beforeBefore = (snd <$> Text.unsnoc (Text.dropEnd 1 pre))
            quoted = before == Just '\'' && not (maybe False inName beforeBefore)
            okBefore = quoted || maybe True (not . inName) before
            okAfter = case Text.uncons post of
              Just ('\'', _) | quoted -> True
              Just (c, _) -> not (inName c)
              Nothing -> True
            ok = okBefore && okAfter
         in if ok
              then pre <> "\0SELF" <> replaceWord n post
              else pre <> n <> replaceWord n post
  where
    symbolic = maybe False (\(c, _) -> not (isAlphaNum c || c == '_')) (Text.uncons n)
    inName c
      | symbolic = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)
      | otherwise = isAlphaNum c || c == '_' || c == '\''
