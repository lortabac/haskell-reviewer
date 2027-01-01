-- | Properties of the CPP evaluator, on random mixes of directives,
-- macros, quotes, comments and backslashes.
module HaskellReviewer.Core.CppPropertyTest (tests) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toLower, toUpper)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Cpp
  ( CppEnv (..),
    CppOutput (..),
    MacroFlag (..),
    Piece (..),
    Pos (..),
    PositionMap (..),
    Region (..),
    mapSpan,
    runCpp,
    sameLines,
  )
import HaskellReviewer.Core.Cpp.Facts
  ( FactsUsed (..),
    PackageFacts,
    agreeOn,
    packageFacts,
  )
import HaskellReviewer.Core.Modules (Literate (..))
import HaskellReviewer.Core.Parser
  ( Parse (..),
    ParseSettings (..),
    defaultParseSettings,
    factsUsed,
    parseWithFacts,
    sameParse,
  )
import HaskellReviewer.Core.Project
  ( Extension (..),
    GhcVersion (..),
    PackageName (..),
    Platform (..),
  )
import HaskellReviewer.Core.Span (Col (..), Line (..), Span (..))
import Hedgehog (Gen, Property, annotate, assert, cover, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "properties"
    [ testProperty "same line count as the input" lineCount,
      testProperty "with no macros in code, kept lines are the input's" keptLines,
      testProperty "mapped spans are in the file, start before end" spansInside,
      testProperty "copied text maps back to the same text" copiedText,
      testProperty "expanded text maps to a call, at a macro name" expandedAtName,
      testProperty "regions: sorted, apart, blank in the output" regionsOk,
      testProperty "facts that agree on the names used: same output" sameOutput,
      testProperty "facts that agree on the names used: same parse" sameResult,
      testProperty "factsUsed is the parse's, however CPP is turned on" sameFacts,
      testProperty "mapSpan sameLines is the identity" identity
    ]

env :: CppEnv
env =
  CppEnv
    { ghc = GhcVersion [9, 14, 1],
      platform = Platform {os = "linux", arch = "x86_64"},
      flags = [],
      facts = packageFacts [PackageName "base"]
    }

-- * Generators

-- | A file: up to 30 lines.
genFile :: Gen Text -> Gen Text
genFile code = do
  ls <- Gen.list (Range.linear 0 30) (Gen.frequency [(1, genDirective), (3, code)])
  nl <- Gen.bool
  pure (Text.intercalate "\n" ls <> if nl then "\n" else "")

genDirective :: Gen Text
genDirective =
  Gen.element
    [ "#if 0",
      "#if 1",
      "#if FOO",
      "#if defined(F) && MIN_VERSION_base(1,2,3)",
      "#if (1",
      "#ifdef FOO",
      "#ifndef F",
      "#elif FOO",
      "#elifdef F",
      "#else",
      "#endif",
      "#define FOO 1",
      "#define FOO",
      "#define F(x) [x]",
      "#define G(x,y) x/**/y \"x\"",
      "#define H F",
      "#define R(x) R(x)",
      "#undef FOO",
      "#error e",
      "#include \"a.h\"",
      "#bogus FOO",
      "#",
      "#line 3",
      "  #if 1"
    ]

-- | Code with anything in it.
genCode :: Gen Text
genCode = Text.concat <$> Gen.list (Range.linear 0 8) (Gen.element pieces)
  where
    pieces =
      [ "FOO",
        "F",
        "F(",
        "(",
        ")",
        "F(a)",
        "G(a,b)",
        "H(1)",
        "R(1)",
        ",",
        " ",
        "x",
        "'",
        "\"",
        "/*",
        "*/",
        "/",
        "*",
        "-- ",
        "\\",
        "\\ ",
        "\x00e9",
        "\x1D465",
        "\t",
        "it's",
        "0x1F",
        "__LINE__",
        "MIN_VERSION_base(1,2,3)",
        "\r"
      ]

-- | Code with no macro names, no comments and no backslash at the end.
genPlainCode :: Gen Text
genPlainCode = Text.concat <$> Gen.list (Range.linear 0 8) (Gen.element pieces)
  where
    pieces =
      [ "x",
        "y1",
        " ",
        "'",
        "\"",
        "(",
        ")",
        ",",
        "-- ",
        "*",
        "\x00e9",
        "\x1D465",
        "\t",
        "it's",
        "0x1F"
      ]

-- * Properties

lineCount :: Property
lineCount = property $ do
  t <- forAll (genFile genCode)
  let o = runCpp env [] t
  length (Text.splitOn "\n" o.text) === length (Text.splitOn "\n" t)

keptLines :: Property
keptLines = property $ do
  t <- forAll (genFile genPlainCode)
  let o = runCpp env [] t
      inRegion n = any (\r -> r.firstLine <= n && n <= r.lastLine) o.regions
  sequence_
    [ (n, outL) === (n, dropCr inL)
    | (n, inL, outL) <- zip3 [1 :: Int ..] (lines' t) (lines' o.text),
      not (inRegion n),
      not ("#" `Text.isPrefixOf` inL)
    ]
  where
    dropCr l = fromMaybe l (Text.stripSuffix "\r" l)
    lines' = Text.splitOn "\n"

spansInside :: Property
spansInside = property $ do
  t <- forAll (genFile genCode)
  let o = runCpp env [] t
      outLs = Text.splitOn "\n" o.text
      inLs = Text.splitOn "\n" t
  (l1, c1, l2, c2) <- forAll (genSpan outLs)
  let s = mapSpan o.positions (spanOf l1 c1 l2 c2)
      (a, b) = (posOf s.startLine s.startCol, posOf s.endLine s.endCol)
  annotate (show s)
  assert (a <= b)
  assert (inside inLs a && inside inLs b)
  where
    inside ls (l, c) =
      l >= 1 && l <= length ls && c >= 1 && c <= Text.length (ls !! (l - 1)) + 1
    posOf (Line l) (Col c) = (fromIntegral l, fromIntegral c) :: (Int, Int)

copiedText :: Property
copiedText = property $ do
  t <- forAll (genFile genCode)
  let o = runCpp env [] t
      PositionMap m = o.positions
      inLs = Text.splitOn "\n" t
      charAt l c = case drop (l - 1) inLs of
        x : _ | c >= 1, c <= Text.length x -> Just (Text.index x (c - 1))
        _ -> Nothing
  sequence_
    [ (n, k, Just ch) === (n, k, charAt from.line from.col)
    | (n, outL) <- zip [1 :: Int ..] (Text.splitOn "\n" o.text),
      (k, ch) <- zip [1 :: Int ..] (Text.unpack outL),
      Just from <- [copiedFrom (IntMap.lookup n m) n k]
    ]
  where
    -- Where a copied char comes from; Nothing in an expansion.
    copiedFrom entry n k = case entry of
      Nothing -> Just (Pos n k)
      Just cols -> case IntMap.lookupLE k cols of
        Just (k0, Copied p) -> Just p {col = p.col + k - k0}
        _ -> Nothing

expandedAtName :: Property
expandedAtName = property $ do
  t <- forAll (genFile genCode)
  let o = runCpp env [] t
      PositionMap m = o.positions
      inLs = Text.splitOn "\n" t
      nameAt p = case drop (p.line - 1) inLs of
        l : _ -> Text.takeWhile isNameChar (Text.drop (p.col - 1) l)
        [] -> ""
  sequence_
    [ annotate (show (from, nameAt from)) >> assert (nameAt from `elem` names)
    | cols <- IntMap.elems m,
      Expanded from _ <- IntMap.elems cols
    ]
  where
    isNameChar c = c == '_' || isAsciiLower c || isAsciiUpper c || isDigit c
    names = ["FOO", "F", "G", "H", "R", "__LINE__", "MIN_VERSION_base"]

regionsOk :: Property
regionsOk = property $ do
  t <- forAll (genFile genCode)
  let o = runCpp env [] t
      outLs = Text.splitOn "\n" o.text
  sequence_ [assert (r.firstLine <= r.lastLine && r.firstLine >= 1) | r <- o.regions]
  sequence_
    [assert (a.lastLine < b.firstLine) | (a, b) <- zip o.regions (drop 1 o.regions)]
  sequence_
    [ (n, outLs !! (n - 1)) === (n, "")
    | r <- o.regions,
      n <- [r.firstLine .. r.lastLine]
    ]
  sequence_ [assert (r.lastLine <= length outLs) | r <- o.regions]

-- | Any two sets of packages that agree on the names one run asked for
-- give the same output. See Note [Package facts] in
-- "HaskellReviewer.Core.Cpp.Facts".
sameOutput :: Property
sameOutput = property $ do
  t <- forAll (genFactFile genFactCode)
  flags <- forAll (Gen.list (Range.linear 0 2) (Gen.element factFlags))
  ps <- forAll genPackages
  let out qs = runCpp env {facts = facts' qs} flags t
      a = out ps
  qs <- forAll (genAgreeing a.used ps)
  cover 30 "other packages" (facts' ps /= facts' qs)
  cover 10 "other packages, some names used" (facts' ps /= facts' qs && a.used /= mempty)
  assert (agreeOn a.used (facts' ps) (facts' qs))
  out qs === a

-- | The same, through the parser.
sameResult :: Property
sameResult = property $ do
  t <- forAll (genFactFile (Gen.element ["a = 1", "b = 2", "c = MIN_VERSION_p(1,2,3)"]))
  ps <- forAll genPackages
  let settings qs =
        defaultParseSettings {cpp = defaultParseSettings.cpp {facts = facts' qs}}
      text = "{-# LANGUAGE CPP #-}\nmodule M where\n" <> t
      a = parseWithFacts (settings ps) text
  qs <- forAll (genAgreeing a.used ps)
  cover 30 "other packages" (facts' ps /= facts' qs)
  assert (sameParse a.used (settings ps) (settings qs))
  let b = parseWithFacts (settings qs) text
  b.result === a.result
  b.used === a.used
  factsUsed (settings ps) text === a.used

-- | 'factsUsed' takes a shortcut when CPP can't be on (Note [CPP surely
-- off] in "HaskellReviewer.Core.Parser"). One file, with CPP turned on in
-- each way, and off.
sameFacts :: Property
sameFacts = property $ do
  body <- forAll (genFactFile (Gen.element ["a = 1", "b = 2"]))
  ps <- forAll genPackages
  options <- forAll (anyCase "OPTIONS_GHC")
  old <- forAll (anyCase "options")
  gap <- forAll (Gen.element ["", " ", "\n", "\t"])
  let base = defaultParseSettings {cpp = defaultParseSettings.cpp {facts = facts' ps}}
      code = "module M where\n#ifdef MIN_VERSION_p\n#endif\n" <> body
      pragma p = "{-#" <> gap <> p <> " #-}\n" <> code
      latex t = "Prose.\n\\begin{code}\n" <> t <> "\n\\end{code}\n"
      literate = base {literate = BirdOrLatex}
      on =
        [ ("LANGUAGE CPP", base, pragma "LANGUAGE CPP"),
          ("LANGUAGE in any case, a list", base, pragma "language LambdaCase,CPP"),
          ("OPTIONS_GHC -cpp", base, pragma (options <> " -cpp")),
          ("OPTIONS -cpp", base, pragma (old <> " -cpp")),
          ("after a near miss", base, "{-o-}" <> pragma (old <> " -cpp")),
          ("OPTIONS_GHC -XCPP", base, pragma (options <> " -Wall -XCPP")),
          ("quoted", base, pragma (options <> " \"-cpp\"")),
          ("quoted and escaped", base, pragma (options <> " \"-X\\67PP\"")),
          ("Turkish I", base, pragma "OPT\304\&ONS_GHC -cpp"),
          ("literate, LANGUAGE", literate, latex (pragma "LANGUAGE CPP")),
          ("literate, OPTIONS_GHC", literate, latex (pragma (options <> " -cpp"))),
          ("component extension", base {extensions = [Extension "CPP" True]}, code),
          ("component -cpp", base {ghcOptions = ["-Wall", "-cpp"]}, code),
          ("component -XCPP", base {ghcOptions = ["-XCPP"]}, code)
        ]
      off =
        [ ("off", base, code),
          ("literate, off", literate, latex code),
          ("another extension", base, pragma "LANGUAGE LambdaCase"),
          ("component NoCPP", base {extensions = [Extension "CPP" False]}, code),
          ("-F", base, pragma (options <> " -cpp -F -pgmF x"))
        ]
      check wanted (name, settings, text) = do
        let used = (parseWithFacts settings text).used
        annotate (show (name, text))
        cover 90 name (wanted used)
        factsUsed settings text === used
  mapM_ (check (/= mempty)) on
  mapM_ (check (== mempty)) off
  where
    anyCase w = Text.pack <$> mapM (\c -> Gen.element [c, flipCase c]) (Text.unpack w)
    flipCase c = if isAsciiLower c then toUpper c else toLower c

packages :: [Text]
packages = ["p", "q", "r", "s"]

facts' :: [Text] -> PackageFacts
facts' = packageFacts . map PackageName

genPackages :: Gen [Text]
genPackages = Gen.subsequence packages

-- | Packages that agree with these on the names used, random elsewhere.
genAgreeing :: FactsUsed -> [Text] -> Gen [Text]
genAgreeing used ps = do
  others <- genPackages
  pure [p | p <- packages, if asked p then p `elem` ps else p `elem` others]
  where
    asked p = case used of
      NamesUsed ns -> Set.member ("MIN_VERSION_" <> p) ns
      AnyFact -> True

factFlags :: [MacroFlag]
factFlags =
  [ Undefine "MIN_VERSION_p",
    Define "MIN_VERSION_q(a,b,c)" "0",
    Define "USES" "defined(MIN_VERSION_r)",
    Undefine "MIN_VERSION_s"
  ]

-- | A file that asks for packages in every way, mostly well nested.
genFactFile :: Gen Text -> Gen Text
genFactFile code = Text.unlines . (defs <>) . concat <$> Gen.list (Range.linear 0 8) block
  where
    defs = ["#define HAS(x) defined(MIN_VERSION_/**/x)", "#define JOIN(x,y) x/**/y"]
    line = Gen.frequency [(4, code), (1, Gen.element loose)]
    lines' = Gen.list (Range.linear 0 3) line
    block =
      Gen.choice
        [ lines',
          do
            p <- Gen.element packages
            test <- Gen.element (tests' p)
            yes <- lines'
            other <- Gen.element ["#else", "#elifdef MIN_VERSION_q", "#elif HAS(s)"]
            no <- lines'
            pure ([test] <> yes <> [other] <> no <> ["#endif"])
        ]
    tests' p =
      [ "#ifdef MIN_VERSION_" <> p,
        "#ifndef MIN_VERSION_" <> p,
        "#ifdef MIN_VERSION_/**/" <> p,
        "#ifdef MIN_VER\\\nSION_" <> p,
        "#if HAS(" <> p <> ")",
        "#if defined MIN_VERSION_" <> p <> " && MIN_VERSION_" <> p <> "(1,2,3)",
        "#if USES",
        "#if 0"
      ]
    loose =
      [ "#undef MIN_VERSION_p",
        "#define MIN_VERSION_q(a,b,c) 7",
        "#define MIN_VERSION_r 8",
        "#define USES HAS(q)",
        "#endif",
        "#else"
      ]

-- | Code with package names, calls left open and quotes.
genFactCode :: Gen Text
genFactCode = Text.concat <$> Gen.list (Range.linear 0 6) (Gen.element pieces)
  where
    pieces =
      ["MIN_VERSION_" <> p | p <- packages]
        <> ["JOIN(MIN_VERSION_," <> p <> ")" | p <- packages]
        <> ["(1,2,3)", "JOIN(", "HAS(", "(", ")", ",", " ", "x", "\"", "/*", "*/", "\\"]

identity :: Property
identity = property $ do
  (a, b, c, d) <- forAll (genSpan (replicate 100 (Text.replicate 50 "x")))
  mapSpan sameLines (spanOf a b c d) === spanOf a b c d

-- * Helpers

-- | A span in these lines, start before end.
genSpan :: [Text] -> Gen (Int, Int, Int, Int)
genSpan ls = do
  l1 <- Gen.int (Range.constant 1 (length ls))
  l2 <- Gen.int (Range.constant l1 (length ls))
  c1 <- Gen.int (Range.constant 1 (width l1))
  c2 <- Gen.int (Range.constant (if l1 == l2 then c1 else 1) (width l2))
  pure (l1, c1, l2, c2)
  where
    width l = Text.length (ls !! (l - 1)) + 1

spanOf :: Int -> Int -> Int -> Int -> Span
spanOf a b c d =
  Span (Line (w a)) (Col (w b)) (Line (w c)) (Col (w d))
  where
    w = fromIntegral
