-- | Golden tests for Affected (Note [Affected] in
-- "HaskellReviewer.Core.SemanticDiff.Affected"): each case is a dir in
-- fixtures/affected with the projects base and head (loose modules).
-- A module whose text differs, or on one side only, is changed. The
-- semantic diff runs as the Changes job does, then the plan, a scan
-- per side and the list. The users, their uses and the drops go to
-- affected.txt next to them.
--
-- Tests run from the package dir, so fixtures/affected is one level up.
module HaskellReviewer.Core.AffectedGoldenTest (tests) where

import Data.ByteString.Lazy qualified as LBS
import Data.List (sort)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import HaskellReviewer.Core.Cpp.Facts (FactsUsed (..))
import HaskellReviewer.Core.DeclSimilarity (defaultRenameThreshold)
import HaskellReviewer.Core.Decls (Extent (..), Part (..))
import HaskellReviewer.Core.LineDiff (LineDiff (..), Whitespace (..), lineDiff)
import HaskellReviewer.Core.Modules (ModuleIndex (..), modulePath, renderModuleId)
import HaskellReviewer.Core.Names (renderDeclId)
import HaskellReviewer.Core.Parser (defaultParseSettings)
import HaskellReviewer.Core.References
  ( RefTarget (..),
    ScanAnswer (..),
    ScanInput (..),
    mayReferAny,
    nameKeys,
    occKeys,
    scanRefs,
  )
import HaskellReviewer.Core.Resolve (ModuleState (..), ParsedInput (..))
import HaskellReviewer.Core.SemanticDiff
  ( EntryList (..),
    ModulePair (..),
    ModuleSide (..),
    OnBoth (..),
    PairSides (..),
    ParsedSide (..),
    SideContent (..),
    TextDiff (..),
    linkMatched,
    matchModules,
  )
import HaskellReviewer.Core.SemanticDiff.Affected
  ( AffectedList (..),
    AffectedPlan (..),
    AffectedUser (..),
    Drops (..),
    EntryKey (..),
    ListInput (..),
    NamedUse (..),
    ScanSide (..),
    SidePlan (..),
    SideUsers (..),
    Use (..),
    Why (..),
    affectedLimit,
    affectedList,
    affectedPlan,
    sideUsers,
  )
import HaskellReviewer.Core.SemanticDiff.Components
  ( MergedNotice (..),
    mergeComponents,
    mergeNotices,
    moveEntries,
  )
import HaskellReviewer.Core.Sides (Pair (..))
import HaskellReviewer.Core.Span (Line (..), Span (..))
import ResolveDump (Fixture (..), loadFixture, resolveInput)
import System.Directory qualified as Dir
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup "Affected fixtures" $
    testCase "every fixture has a test, and the other way round" noStale
      : [goldenVsString c (fixtureDir <> c <> "/affected.txt") (run c) | c <- cases]

fixtureDir :: FilePath
fixtureDir = "../fixtures/affected/"

-- | One dir each.
cases :: [FilePath]
cases =
  [ -- Uses kept and dropped: import, export, self, touched, a
    -- qualified use, a where, an instance method, a class default.
    "sig-callers",
    -- Kept; touched on head; a module not parsed on head.
    "removed-base",
    -- D-382: a renamed type's constructor goes too.
    "rename-type-con",
    -- The constructor is still there: not looked for.
    "rename-con-kept",
    "moved",
    -- D-380 (i): a changed type's constructor is not looked for.
    "type-sig-id-only",
    "method-sig",
    -- An ambiguous module: a guess.
    "heuristic",
    -- A whole module moved: not looked for (none).
    "module-moved",
    -- Units that share a key: a base user touched on head.
    "duplicate-keys"
  ]

run :: FilePath -> IO LBS.ByteString
run c = do
  b <- loadFixture (fixtureDir <> c <> "/base")
  h <- loadFixture (fixtureDir <> c <> "/head")
  let fx = Pair {head = h, base = b}
      pairs = modulePairs fx
      list = linkMatched defaultRenameThreshold (matchModules pairs)
      known = (\x -> x.index.ids) <$> fx
      merged = mergeComponents known list.entries
      paths m = (\x -> modulePath x.index m) <$> fx
      notices = mergeNotices paths list.notices
      moved = concat [moveEntries m | MergedModuleMove m <- notices]
      plan = affectedPlan pairs merged moved
      scan p x = scanRefs (scanInput p x)
      answers = Pair {head = scan plan.sides.head h, base = scan plan.sides.base b}
      users =
        Pair
          { head = sideUsers plan ScanHead answers.head,
            base = sideUsers plan ScanBase answers.base
          }
      partial = answers.head.partial || answers.base.partial
      pathsOf = (\x -> modulePath x.index) <$> fx
      result =
        affectedList
          ListInput
            { limit = affectedLimit,
              paths = pathsOf,
              partial = partial,
              found = users
            }
  pure . LBS.fromStrict . Text.Encoding.encodeUtf8 . Text.unlines $
    dumpSide "head" plan.sides.head users.head
      <> dumpSide "base" plan.sides.base users.base
      <> ["total " <> showText result.total <> ", partial " <> yesNo result.partial]
      <> concatMap dumpUser result.users

-- | Changed modules: text differs, or on one side only.
modulePairs :: Pair Fixture -> [ModulePair]
modulePairs fx =
  [ ModulePair {module_ = m, sides = s}
  | m <- Set.toAscList (Map.keysSet fx.base.states <> Map.keysSet fx.head.states),
    Just s <- [sidesOf m]
  ]
  where
    sidesOf m = case (side fx.base m, side fx.head m) of
      (Just b, Just h)
        | textOf fx.base m == textOf fx.head m -> Nothing
        | otherwise ->
            let sides = Pair {base = b, head = h}
             in Just (BothSides OnBoth {sides = sides, lines = diffOf b h})
      (Just b, Nothing) -> Just (BaseOnly b)
      (Nothing, Just h) -> Just (HeadOnly h)
      (Nothing, Nothing) -> Nothing
    side x m = do
      st <- Map.lookup m x.states
      path <- modulePath x.index m
      pure
        ModuleSide
          { path = path,
            settings = defaultParseSettings,
            content = case st of
              ModuleParsed p ->
                SideParsed
                  ParsedSide {text = p.text, parsed = p.parsed, used = AnyFact}
              _ -> SideNotParsed
          }
    textOf x m = case Map.lookup m x.states of
      Just (ModuleParsed p) -> Just p.text
      _ -> Nothing
    diffOf b h = case (b.content, h.content) of
      (SideParsed bp, SideParsed hp) ->
        TextDiffed (lineDiff KeepWhitespace Pair {base = bp.text, head = hp.text}).runs
      _ -> TextNotDiffed

-- | A scan as the session runs it: other modules in id order.
scanInput :: SidePlan -> Fixture -> ScanInput
scanInput p fx =
  ScanInput
    { resolve = resolveInput fx,
      targets = Map.keysSet p.targets,
      others =
        [ i
        | (i, ModuleParsed q) <- Map.toList fx.states,
          Set.notMember i homes,
          mayReferAny keys (occKeys q.text q.parsed)
        ],
      indexing = False
    }
  where
    homes = Set.map (\t -> t.module_) (Map.keysSet p.targets)
    keys = nameKeys [t.decl | t <- Map.keys p.targets]

dumpSide :: Text -> SidePlan -> SideUsers -> [Text]
dumpSide name p u =
  [ name
      <> ": targets "
      <> Text.unwords [target t <> " " <> whyText x.why | (t, x) <- Map.toList p.targets],
    "  users "
      <> showText (Map.size u.users)
      <> "; dropped: import/export "
      <> showText d.importExport
      <> ", no unit "
      <> showText d.noUnit
      <> ", self "
      <> showText d.self
      <> ", touched "
      <> showText d.touched
      <> ", unsure "
      <> showText d.unsure
      <> ", touched on head "
      <> showText d.headTouched
  ]
  where
    d = u.drops

dumpUser :: AffectedUser -> [Text]
dumpUser u =
  ( "user "
      <> sideText u.side
      <> " "
      <> Text.intercalate "," (map renderModuleId (NonEmpty.toList u.modules))
      <> " "
      <> renderDeclId u.id
      <> " lines "
      <> showLine first
      <> "-"
      <> showLine final
      <> " line "
      <> showLine u.line
      <> (if u.guess then " guess" else "")
  )
    : [ "  uses "
          <> sideText n.side
          <> " "
          <> target n.target
          <> " "
          <> whyText n.use.why
          <> " -> "
          <> sideText n.use.entry.side
          <> " "
          <> renderModuleId n.use.entry.module_
          <> " "
          <> renderDeclId n.use.entry.decl
      | n <- NonEmpty.toList u.uses
      ]
  where
    parts = NonEmpty.toList u.extent.parts
    first = (NonEmpty.head u.extent.parts).span.startLine
    final = maximum [x.span.endLine | x <- parts]

target :: RefTarget -> Text
target t = renderModuleId t.module_ <> "@" <> renderDeclId t.decl

sideText :: ScanSide -> Text
sideText = \case
  ScanHead -> "head"
  ScanBase -> "base"

whyText :: Why -> Text
whyText = \case
  WhySignature -> "signature"
  WhyRemoved -> "removed"
  WhyMoved -> "moved"
  WhyRenamed -> "renamed"

showLine :: Line -> Text
showLine (Line n) = showText n

yesNo :: Bool -> Text
yesNo b = if b then "yes" else "no"

showText :: (Show a) => a -> Text
showText = Text.pack . show

-- | Fail if a dir has no case, or holds something else.
noStale :: IO ()
noStale = do
  dirs <- Dir.listDirectory fixtureDir
  sort dirs @?= sort cases
  mapM_
    ( \d -> do
        fs <- Dir.listDirectory (fixtureDir <> d)
        (d, sort fs) @?= (d, ["affected.txt", "base", "head"])
    )
    dirs
