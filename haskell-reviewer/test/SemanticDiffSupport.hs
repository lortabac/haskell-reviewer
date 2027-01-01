-- | Shared by the semantic diff tests: module sides, and generated
-- modules that can be edited in known ways.
module SemanticDiffSupport
  ( -- * Sides
    looseModule,
    moduleSide,
    moduleSideWith,
    SideText (..),
    sideText,
    pairSides,
    onBoth,
    diffPairs,
    Loose (..),

    -- * Generated modules
    GenModule (..),
    GenDecl (..),
    GenLine (..),
    Gap (..),
    genModule,
    renderModule,
    editGaps,
    addComments,
    renameVars,
    editModule,
    renameType,
    mainLineChanged,
  )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Cpp.Facts (FactsUsed (..))
import HaskellReviewer.Core.DeclSimilarity (RenameThreshold)
import HaskellReviewer.Core.LineDiff (LineDiff (..), Whitespace (..), lineDiff)
import HaskellReviewer.Core.ModuleModel (ModuleParse (..))
import HaskellReviewer.Core.Modules (ModuleId (..))
import HaskellReviewer.Core.Parser (Parse (..), ParseSettings)
import HaskellReviewer.Core.RelPath (RelPath, relPathFromSegments)
import HaskellReviewer.Core.SemanticDiff
  ( Changes,
    ModulePair,
    ModuleSide (..),
    OnBoth (OnBoth),
    PairSides (..),
    ParsedSide (..),
    SideContent (..),
    TextDiff (..),
    semanticDiff,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

-- * Sides

-- | A loose module's id and path.
data Loose = Loose
  { id :: ModuleId,
    path :: RelPath
  }

-- | A loose module at this path (one segment).
looseModule :: Text -> Loose
looseModule f = Loose {id = LooseModule p, path = p}
  where
    p = fromMaybe (error ("bad path " <> show f)) (relPathFromSegments [f])

-- | 'moduleSideWith', every package fact used.
moduleSide :: RelPath -> ParseSettings -> Text -> ModuleParse -> ModuleSide
moduleSide p settings text r =
  moduleSideWith p settings text Parse {result = r, used = AnyFact}

-- | A side from a parse result. Text only: not parsed.
moduleSideWith :: RelPath -> ParseSettings -> Text -> Parse -> ModuleSide
moduleSideWith p settings text parse = case parse.result of
  Parsed pm ->
    ModuleSide
      { path = p,
        settings = settings,
        content = SideParsed ParsedSide {text = text, parsed = pm, used = parse.used}
      }
  TextOnly _ -> ModuleSide {path = p, settings = settings, content = SideNotParsed}

-- | A side and its text. A side not parsed keeps no text, but the line
-- diff needs it.
data SideText = SideText
  { text :: Text,
    side :: ModuleSide
  }

-- | 'moduleSide', with the text.
sideText :: RelPath -> ParseSettings -> Text -> ModuleParse -> SideText
sideText p settings text r = SideText {text = text, side = moduleSide p settings text r}

-- | Which sides a module is on, from the sides there are.
pairSides :: Maybe SideText -> Maybe SideText -> Maybe PairSides
pairSides b h = case (b, h) of
  (Just x, Just y) -> Just (onBoth Pair {base = x, head = y})
  (Just x, Nothing) -> Just (BaseOnly x.side)
  (Nothing, Just y) -> Just (HeadOnly y.side)
  (Nothing, Nothing) -> Nothing

-- | A module on both sides, with the line diff of the texts.
onBoth :: Pair SideText -> PairSides
onBoth p =
  -- Positional: GenDecl has a field named lines too.
  BothSides
    (OnBoth (fmap (.side) p) (TextDiffed (lineDiff KeepWhitespace (fmap (.text) p)).runs))

-- | The semantic diff with no file changes.
diffPairs :: RenameThreshold -> [ModulePair] -> Changes
diffPairs t ps = semanticDiff t ps []

-- * Generated modules

-- | A module: declarations with distinct names.
data GenModule = GenModule
  { name :: Text,
    decls :: [GenDecl]
  }
  deriving (Show)

-- | One declaration. The first line with gaps is its main line: its
-- gaps are in the main unit's extent.
data GenDecl = GenDecl
  { -- | The main unit's id, rendered.
    mainId :: Text,
    -- | The ids of all its units.
    ids :: [Text],
    lines :: [GenLine],
    -- | Lines after it, before the next one: blank or comments.
    after :: [Text]
  }
  deriving (Eq, Show)

-- | A line: indent and words, with a gap between each two words.
data GenLine = GenLine
  { indent :: Int,
    words :: [Text],
    -- | One fewer than the words.
    gaps :: [Gap]
  }
  deriving (Eq, Show)

-- | Space between two words, maybe with a comment.
data Gap = Gap
  { spaces :: Int,
    comment :: Bool
  }
  deriving (Eq, Show)

-- | A module with 1 to 6 declarations: values, data types with deriving,
-- classes with a method and a default, instances (written with a
-- context, with no @where@, standalone deriving; some with a
-- strategy), pattern synonyms, some with Haddock. Lines start at
-- column 1 or 3, no token follows a layout keyword on its line, no
-- qualified names.
genModule :: Text -> Gen GenModule
genModule name = do
  kinds <- Gen.list (Range.linear 1 6) (Gen.element [0 :: Int .. 4])
  ds <- mapM decl (zip [1 :: Int ..] kinds)
  pure GenModule {name = name, decls = ds}
  where
    decl (i, k) = do
      n <- Gen.int (Range.linear 0 9)
      doc <- Gen.bool
      var <- Gen.element ["a", "b", "c"]
      strategy <- Gen.element [[], ["stock"], ["anyclass"]]
      instForm <- Gen.element [0 :: Int, 1, 2]
      let s = Text.pack (show i)
          lit = Text.pack (show n)
          haddock = [GenLine 0 ["-- | Doc " <> s <> "."] [] | doc]
          x = "X" <> s
          instHead = ["Show", var, "=>", "Show", "(", x, var, ")"]
      case k of
        0 ->
          mk
            ("val:f" <> s)
            []
            haddock
            [ (0, ["f" <> s, "::", "Int", "->", "Int"]),
              (0, ["f" <> s, "x", "=", "x", "+", lit])
            ]
        1 ->
          mk
            ("type:T" <> s)
            ["inst:Show:T" <> s, "inst:Eq:T" <> s]
            haddock
            [ (0, ["data", "T" <> s, "=", "T" <> s, "Int"]),
              (2, ["deriving"] <> strategy <> ["(", "Show", ",", "Eq", ")"])
            ]
        2 ->
          mk
            ("class:C" <> s)
            ["val:m" <> s]
            haddock
            [ (0, ["class", "C" <> s, "a", "where"]),
              (2, ["m" <> s, "::", "a", "->", "Int"]),
              (2, ["m" <> s, "_", "=", lit])
            ]
        3 -> mk ("inst:Show:" <> x <> " a") [] [] $ case instForm of
          0 ->
            [ (0, ["instance"] <> instHead <> ["where"]),
              (2, ["show", "_", "=", "show", lit])
            ]
          1 -> [(0, ["instance"] <> instHead)]
          _ -> [(0, ["deriving"] <> strategy <> ["instance"] <> instHead)]
        _ ->
          mk
            ("pat:P" <> s)
            []
            []
            [ (0, ["pattern", "P" <> s, "::", "Int"]),
              (0, ["pattern", "P" <> s, "=", lit])
            ]
    mk mainId more haddock ls = do
      gls <- mapM (\(ind, ws) -> GenLine ind ws <$> gapsFor ws) ls
      pure
        GenDecl
          { mainId = mainId,
            ids = mainId : more,
            lines = haddock <> gls,
            after = [""]
          }
    gapsFor ws = mapM (const genGap) (drop 1 ws)
    genGap = (\n -> Gap n False) <$> Gen.int (Range.linear 1 3)

-- | The module's text.
renderModule :: GenModule -> Text
renderModule m =
  Text.unlines $
    [ "{-# LANGUAGE PatternSynonyms, DerivingStrategies, DeriveAnyClass #-}",
      "module " <> m.name <> " where",
      ""
    ]
      <> concatMap (\d -> map renderLine d.lines <> d.after) m.decls
  where
    renderLine l =
      Text.replicate l.indent " "
        <> Text.concat (zipWith (<>) l.words (map gapText l.gaps <> [""]))
    gapText g
      | g.comment = spaces <> "{- c -}" <> spaces
      | otherwise = spaces
      where
        spaces = Text.replicate g.spaces " "

-- | New gap widths in some declarations, blank lines between some.
editGaps :: GenModule -> Gen GenModule
editGaps = editLines ["", ""] $ \g -> do
  n <- Gen.int (Range.linear 1 3)
  pure g {spaces = n}

-- | Comments in some gaps of some declarations, comment lines between
-- some.
addComments :: GenModule -> Gen GenModule
addComments = editLines ["-- note", ""] $ \g -> do
  c <- Gen.bool
  pure g {comment = g.comment || c}

-- | Edit the gaps of some declarations, and maybe put lines after them.
editLines :: [Text] -> (Gap -> Gen Gap) -> GenModule -> Gen GenModule
editLines extra f m = do
  ds <- mapM decl m.decls
  pure m {decls = ds}
  where
    decl d = do
      edit <- Gen.bool
      more <- Gen.bool
      ls <-
        if edit
          then mapM (\l -> (\gs -> l {gaps = gs}) <$> mapM f l.gaps) d.lines
          else pure d.lines
      pure d {lines = ls, after = if more then extra <> d.after else d.after}

-- | Another type variable in some instances. A plain swap of words is
-- a renaming only because each generated instance has one variable.
renameVars :: GenModule -> Gen GenModule
renameVars m = do
  ds <- mapM decl m.decls
  pure m {decls = ds}
  where
    decl d
      | "inst:Show:X" `Text.isPrefixOf` d.mainId = do
          v <- Gen.element ["a", "b", "c", "d"]
          let swap w = if w `elem` ["a", "b", "c"] then v else w
          pure d {lines = [l {words = map swap l.words} | l <- d.lines]}
      | otherwise = pure d

-- | Did the main line of a declaration change?
mainLineChanged :: GenDecl -> GenDecl -> Bool
mainLineChanged a b = mainLine a /= mainLine b
  where
    mainLine d = take 1 [l | l <- d.lines, not (null l.gaps)]

-- | Some edits of any kind: other literals, other gaps, lines between
-- declarations, declarations dropped, types renamed.
editModule :: GenModule -> Gen GenModule
editModule m = do
  spaced <- editGaps m
  ds <- concat <$> mapM decl spaced.decls
  pure m {decls = ds}
  where
    decl d =
      Gen.frequency
        [ (3, pure [d]),
          (1, pure []),
          (2, (\ls -> [d {lines = ls}]) <$> mapM literal d.lines),
          (1, pure [renameType d])
        ]
    literal l = do
      n <- Gen.int (Range.linear 0 9)
      let w = Text.pack (show n)
          swap x
            | Text.all (`elem` ['0' .. '9']) x && not (Text.null x) = w
            | otherwise = x
      pure l {words = map swap l.words}

-- | Rename a data type @Tn@ (and its constructor) to @Rn@. Any other
-- declaration is left as it is.
renameType :: GenDecl -> GenDecl
renameType d = case Text.stripPrefix "type:T" d.mainId of
  Just n ->
    let old = "T" <> n
        new = "R" <> n
        swap w = if w == old then new else w
        swapId = Text.replace (":" <> old) (":" <> new)
     in d
          { mainId = swapId d.mainId,
            ids = map swapId d.ids,
            lines = [l {words = map swap l.words} | l <- d.lines]
          }
  Nothing -> d
