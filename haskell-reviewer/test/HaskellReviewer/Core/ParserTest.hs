module HaskellReviewer.Core.ParserTest (tests, linearTests) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Foldable (toList)
import Data.List (nub, sort)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set
import Data.Text qualified as Text
import GHC.Clock (getMonotonicTime)
import HaskellReviewer.Core.Cpp
  ( CppEnv (..),
    CppOutput (..),
    CppProblem (..),
    CppWarning (..),
  )
import HaskellReviewer.Core.Cpp.Facts (FactsUsed (..), factPrefixes, packageFacts)
import HaskellReviewer.Core.Decls
  ( ArgType (..),
    ClassDecl (..),
    ConArg (..),
    ConArgs (..),
    ConDecl (..),
    DataBody (..),
    Decl (..),
    DeclInfo (..),
    Definition (..),
    DerivStrategy (..),
    DerivingClause (..),
    Extent (..),
    FamInstDecl (..),
    FamInstForm (..),
    FieldDecl (..),
    InstanceBody (..),
    InstanceDecl (..),
    InstanceForm (..),
    MethodDecl (..),
    ModulePragma (..),
    NewtypeBody (..),
    OpenFamilyBody (..),
    Part (..),
    PartRole (..),
    PatSynDecl (..),
    PatSynDir (..),
    PragmaKind (..),
    Signature (..),
    Strictness (..),
    TypeDecl (..),
    TypeForm (..),
    Unpack (..),
    ValueDecl (..),
    declInfo,
  )
import HaskellReviewer.Core.LineRegions
  ( LineKind (..),
    LineRegion (..),
    LineRegions,
    lineRegionList,
    noLineRegions,
  )
import HaskellReviewer.Core.ModuleModel
  ( DocItem (..),
    MarkdownLayout (..),
    ModuleParse (..),
    ParseWarning (..),
    TextOnlyReason (..),
    renderParseWarning,
  )
import HaskellReviewer.Core.ModuleModel qualified as Model
  ( Export (..),
    Extensions (..),
    Item (..),
    ItemName (..),
    ParseError (..),
    ParsedModule (..),
    TextOnlyModule (..),
  )
import HaskellReviewer.Core.Modules (Literate (..))
import HaskellReviewer.Core.Parser
  ( Parse (..),
    ParseSettings (..),
    canonicalExtensionNames,
    defaultParseSettings,
    earlyWarnings,
    factsUsed,
    parseSource,
    parseWithFacts,
    sameCore,
    sameParse,
  )
import HaskellReviewer.Core.Project
  ( Extension (..),
    Language (GHC2021, GHC2024, Haskell2010, Haskell98),
    PackageName (..),
  )
import HaskellReviewer.Core.Project qualified as Project
import HaskellReviewer.Core.Span (Line (..), renderSpan)
import HaskellReviewer.Core.Tokens (Token (..), TokenClass (..), tokenCount, tokenList)
import HaskellReviewer.Effects.Parser
  ( cppParseWarmUp,
    cppSettings,
    cppWarmUp,
    declsWarmUp,
    factsGuarded,
    factsWarmUp,
    markdownWarmUp,
    parseGuarded,
    parseWithin,
  )
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import TestSupport (afterLinearTimeGate)

-- | The facts warm-up has every setting and path 'factsUsed' has.
factsWarmUpCovers :: Assertion
factsWarmUpCovers = do
  let parses = [parseSource s t | (s, t) <- factsWarmUp]
      reasons = [r | TextOnly Model.TextOnlyModule {reason = r} <- parses]
      tools = [() | Preprocessed _ <- reasons]
      badPragmas = [() | PragmaFailed _ <- reasons]
      asked = case cppWarmUp.used of
        NamesUsed ns -> toList ns
        AnyFact -> []
  assertBool "preprocessed" (not (null tools))
  assertBool "bad pragmas" (length badPragmas >= 4)
  forM_ [NotLiterate, BirdOrLatex, MarkdownUnlit, LooseLiterate] $ \l ->
    assertBool (show l) (any ((== l) . (.literate) . fst) factsWarmUp)
  forM_ [Haskell98, Haskell2010, GHC2021, GHC2024, Project.UnknownLanguage "x"] $ \l ->
    assertBool (show l) (any ((== l) . (.language) . fst) factsWarmUp)
  forM_ factPrefixes $ \p ->
    assertBool (show p) (any (p `Text.isPrefixOf`) asked)

tests :: TestTree
tests =
  testGroup
    "Parser"
    [ testCase "the facts warm-up takes every path (Q-RTS-BLACKHOLE)" factsWarmUpCovers,
      testCase "canonical extension names: one per extension, GHC's main one" $ do
        nub canonicalExtensionNames @?= canonicalExtensionNames
        ("GeneralizedNewtypeDeriving" `elem` canonicalExtensionNames) @?= True
        ("GeneralisedNewtypeDeriving" `elem` canonicalExtensionNames) @?= False
        ("Cpp" `elem` canonicalExtensionNames) @?= False
        ("CPP" `elem` canonicalExtensionNames) @?= True,
      testCase "alternate spellings give the main name"
        $ parsed
          defaultParseSettings {extensions = [on "GeneralisedNewtypeDeriving"]}
          "module M where"
        $ \m -> has "GeneralizedNewtypeDeriving" m @?= True,
      testCase "fromPragmas: a name given twice is listed once, first place"
        $ parsed
          defaultParseSettings
          "{-# LANGUAGE LambdaCase, CPP #-}\n{-# OPTIONS_GHC -XLambdaCase -cpp #-}\n\
          \{-# LANGUAGE MultiWayIf, LambdaCase #-}\nmodule M where"
        $ \m -> m.extensions.fromPragmas @?= ["LambdaCase", "CPP", "MultiWayIf"],
      testCase "implied extensions are on" $
        parsed defaultParseSettings "{-# LANGUAGE TypeFamilyDependencies #-}" $ \m ->
          has "TypeFamilies" m @?= True,
      testCase "negative implications: RebindableSyntax turns off ImplicitPrelude" $ do
        parsed defaultParseSettings "module M where" $ \m ->
          has "ImplicitPrelude" m @?= True
        parsed defaultParseSettings "{-# LANGUAGE RebindableSyntax #-}" $ \m ->
          has "ImplicitPrelude" m @?= False,
      testCase "Safe turns off TemplateHaskell, GND and DerivingVia" $ do
        let src = "{-# LANGUAGE Safe, TemplateHaskell, DerivingVia #-}\nmodule M where"
        parsed defaultParseSettings {extensions = [on "GeneralizedNewtypeDeriving"]} src $
          \m -> do
            map (`has` m) ["TemplateHaskell", "DerivingVia", "GeneralizedNewtypeDeriving"]
              @?= [False, False, False]
            m.warnings
              @?= [ SafeTurnsOff "GeneralizedNewtypeDeriving",
                    SafeTurnsOff "DerivingVia",
                    SafeTurnsOff "TemplateHaskell"
                  ]
        -- Not under Trustworthy.
        parsed defaultParseSettings "{-# LANGUAGE Trustworthy, TemplateHaskell #-}" $
          \m -> (has "TemplateHaskell" m, m.warnings) @?= (True, []),
      testCase "two Safe modes: a warning, the first one stays" $ do
        -- Safe from the component, Unsafe from the pragma.
        parsed
          defaultParseSettings {extensions = [on "Safe"]}
          "{-# LANGUAGE Unsafe, TemplateHaskell #-}"
          $ \m -> do
            has "TemplateHaskell" m @?= False
            -- GHC2021 has GeneralizedNewtypeDeriving.
            m.warnings
              @?= [ SafeModesClash "Safe" "Unsafe",
                    SafeTurnsOff "GeneralizedNewtypeDeriving",
                    SafeTurnsOff "TemplateHaskell"
                  ]
        parsed defaultParseSettings "{-# LANGUAGE Unsafe, Safe, TemplateHaskell #-}" $
          \m ->
            (has "TemplateHaskell" m, m.warnings)
              @?= (True, [SafeModesClash "Unsafe" "Safe"]),
      testCase "only applied names are in fromPragmas" $
        parsed defaultParseSettings "{-# OPTIONS_GHC -XNoSuchThing -XLambdaCase #-}" $
          \m -> do
            m.extensions.fromPragmas @?= ["LambdaCase"]
            m.warnings @?= [UnknownExtension "NoSuchThing"],
      testCase "a lexer error in a LANGUAGE pragma is a pragma error, like GHC" $
        case parseSource defaultParseSettings "{-# LANGUAGE LambdaCase, \"oops #-}\n" of
          TextOnly t | PragmaFailed e <- t.reason -> e.code @?= Just "GHC-68686"
          other -> assertFailure (show other),
      testCase "OPTIONS_GHC -D and -U go to CPP, not to the warnings"
        $ parsed
          defaultParseSettings
          "{-# LANGUAGE CPP #-}\n{-# OPTIONS_GHC -DX=x -optP-DY=y -UZ #-}\n\
          \module M (X, Y) where"
        $ \m -> do
          fmap (map exportName) m.exports @?= Just ["x", "y"]
          m.warnings @?= [],
      testCase "no extension but CPP turns CPP on (Note [CPP surely off])" $
        [ n
        | n <-
            ["Haskell98", "Haskell2010", "GHC2021", "GHC2024"]
              <> canonicalExtensionNames,
          let s = defaultParseSettings {extensions = [on n]},
          (parseWithFacts s "#ifdef MIN_VERSION_a\n#endif\n").used /= mempty
        ]
          @?= ["CPP"],
      testCase "package facts used: only if CPP runs, however it's turned on" $ do
        let ifdef = "#ifdef MIN_VERSION_a\n#endif\nmodule M where\n"
            byPragma = "{-# LANGUAGE CPP #-}\n" <> ifdef
            used s t = do
              let u = (parseWithFacts s t).used
              factsUsed s t @?= u
              factsGuarded s t >>= (@?= u)
              pure u
            a = NamesUsed (Set.singleton "MIN_VERSION_a")
        used defaultParseSettings byPragma >>= (@?= a)
        used defaultParseSettings ("{-# OPTIONS_GHC -cpp #-}\n" <> ifdef) >>= (@?= a)
        used defaultParseSettings {extensions = [on "CPP"]} ifdef >>= (@?= a)
        used defaultParseSettings {ghcOptions = ["-XCPP"]} ifdef >>= (@?= a)
        -- CPP off: the same text uses nothing.
        used defaultParseSettings ifdef >>= (@?= mempty)
        used defaultParseSettings "module M where\n-- MIN_VERSION_a\n" >>= (@?= mempty)
        -- A pragma error after CPP, and a parse error.
        used defaultParseSettings (byPragma <> "x = = 1\n") >>= (@?= a)
        used
          defaultParseSettings
          "{-# LANGUAGE CPP #-}\n#ifndef MIN_VERSION_a\n\
          \{-# LANGUAGE NoSuchThing #-}\n#endif\n"
          >>= (@?= a)
        used
          defaultParseSettings {literate = BirdOrLatex, extensions = [on "CPP"]}
          "Text.\n\n#ifdef MIN_VERSION_a\n#endif\n> module M where\n"
          >>= (@?= a),
      testCase "same core, same parse" $ do
        let with ps =
              defaultParseSettings
                { cpp =
                    defaultParseSettings.cpp {facts = packageFacts (map PackageName ps)}
                }
            uses n = NamesUsed (Set.singleton n)
        with ["a", "b-c"] == with ["b-c", "a"] @?= True
        sameCore (with ["a"]) (with []) @?= True
        sameCore (with ["a"]) (with ["a"]) {extensions = [on "CPP"]} @?= False
        sameParse mempty (with ["a"]) (with []) @?= True
        sameParse (uses "MIN_VERSION_b_c") (with ["b-c", "a"]) (with ["b-c"]) @?= True
        sameParse (uses "MIN_VERSION_a") (with ["b-c", "a"]) (with ["b-c"]) @?= False
        sameParse AnyFact (with ["a"]) (with []) @?= False
        sameParse AnyFact (with ["a"]) (with ["a"]) @?= True
        sameParse mempty (with []) (with []) {ghcOptions = ["-Wall"]} @?= False,
      testCase "cpp-options: ignored words warn"
        $ parsed
          defaultParseSettings {ignoredCppOptions = ["-traditional"]}
          "module M where"
        $ \m -> m.warnings @?= [IgnoredCppOption "-traditional"],
      testCase "a pragma error after CPP: on the file's lines" $
        case parseSource defaultParseSettings pragmaAfterCpp of
          TextOnly t | PragmaFailed e <- t.reason -> do
            fmap renderSpan e.span @?= Just "4:14-4:25"
            t.warnings @?= [FromCpp (CppWarning 2 (WarningDirective "w"))]
          other -> assertFailure (show other),
      testCase "CPP warnings on the text-only path" $
        case parseSource defaultParseSettings "{-# LANGUAGE CPP #-}\n#error e\nx = = 1" of
          TextOnly t | ParseFailed e _ <- t.reason -> do
            fmap renderSpan e.span @?= Just "3:5-3:6"
            t.warnings @?= [FromCpp (CppWarning 2 (ErrorDirective "e"))]
          other -> assertFailure (show other),
      testCase "the CPP warm-up takes every path (Q-RTS-BLACKHOLE)" $
        case map (parseSource cppSettings) cppParseWarmUp of
          [Parsed m, TextOnly bad, TextOnly badPragma] -> do
            m.extensions.fromPragmas @?= ["CPP", "LambdaCase"]
            fmap (map exportName) m.exports @?= Just ["f", "y", "o", "p", "c"]
            [renderParseWarning w | w <- m.warnings]
              @?= [ "ignored cpp-options flag: -bogus",
                    "ignored OPTIONS_GHC flag: -Wall",
                    "line 11: #include \"x.h\" read as empty",
                    "line 12: #error e"
                  ]
            case bad.reason of
              ParseFailed e _ -> fmap renderSpan e.span @?= Just "15:5-15:6"
              other -> assertFailure (show other)
            case badPragma.reason of
              PragmaFailed _ -> pure ()
              other -> assertFailure (show other)
          other -> assertFailure (show other),
      testCase "the markdown warm-up takes every path (Q-RTS-BLACKHOLE)" $ do
        let settings l = defaultParseSettings {literate = l}
            outcome (l, t) = case parseSource (settings l) t of
              Parsed m -> (Nothing, m.warnings)
              TextOnly o -> (Just o.reason, o.warnings)
            notice = Just (Preprocessed "markdown-unlit")
        map outcome markdownWarmUp
          @?= [ (Nothing, []),
                (notice, [MarkdownMovesCode Reorders]),
                (notice, [MarkdownMovesCode Dedents]),
                (Nothing, []),
                (notice, [MarkdownMovesCode Reorders]),
                (Nothing, [NoMarkdownCode]),
                (Nothing, [ReadAsMarkdown]),
                (notice, [ReadAsMarkdown, MarkdownMovesCode Reorders]),
                (Nothing, [])
              ]
        map (\(l, t) -> earlyWarnings (settings l) t) markdownWarmUp
          @?= replicate 5 []
            <> [[NoMarkdownCode], [ReadAsMarkdown], [ReadAsMarkdown], []],
      testCase "the declarations warm-up has every kind (Q-RTS-BLACKHOLE)" $
        parsed defaultParseSettings declsWarmUp $ \m -> do
          m.warnings @?= []
          sort (nub (declKinds m)) @?= sort allDeclKinds
          sort (nub [t.kind | t <- tokenList m.tokens])
            @?= [c | c <- [minBound .. maxBound], c /= Macro],
      testCase "a parse failure keeps its tokens, and the regions" $
        case parseSource defaultParseSettings parseFailureCpp of
          TextOnly t | ParseFailed _ ts <- t.reason -> do
            fmap ((>= 7) . tokenCount) ts @?= Just True
            regionsOf t.regions @?= ifZero
          other -> assertFailure (show other),
      testCase "a lex failure: no tokens, CPP regions kept" $
        case parseSource defaultParseSettings lexFailureCpp of
          TextOnly t | ParseFailed _ ts <- t.reason -> do
            ts @?= Nothing
            regionsOf t.regions @?= ifZero
          other -> assertFailure (show other),
      testCase "a pragma failure: CPP regions kept" $
        case parseSource defaultParseSettings pragmaAfterCpp of
          TextOnly t | PragmaFailed _ <- t.reason -> do
            regionsOf t.regions @?= [(CppDirectives, 2, 3), (CppDirectives, 5, 5)]
          other -> assertFailure (show other),
      testCase "-pgmF: no regions" $
        case parseSource defaultParseSettings "{-# OPTIONS_GHC -F -pgmF t #-}" of
          TextOnly t | Preprocessed _ <- t.reason -> t.regions @?= noLineRegions
          other -> assertFailure (show other),
      testCase "a parsed module keeps CPP's regions and literate prose" $ do
        parsed defaultParseSettings parseCpp $ \m ->
          regionsOf m.regions @?= ifZero
        let bird = defaultParseSettings {literate = BirdOrLatex}
        parsed bird "Text.\n\n> module M where\n" $ \m ->
          regionsOf m.regions @?= [(Prose, 1, 1)]
        parsed defaultParseSettings "module M where" $ \m -> m.regions @?= noLineRegions,
      testCase "a parse over the time limit stops soon" $
        mapM_ stopsWithin [20_000, 200_000],
      -- Inputs are forced before the timed parse, as in the server
      -- (D-125). A constant like slowModule 20000 can become a shared
      -- top-level thunk: built inside a timeout by two threads at once,
      -- it crashed the 9.12 RTS (a segfault).
      testCase "after a stopped parse (no regions), another thread parses" $ do
        slow <- evaluate (slowModule 20000)
        small <- evaluate (slowModule 2)
        stopped <- parseWithin 1_000 defaultParseSettings slow
        stopped.used @?= AnyFact
        case stopped.result of
          TextOnly t | TooSlow <- t.reason -> t.regions @?= noLineRegions
          other -> assertFailure (take 200 (show other))
        done <- newEmptyMVar
        _ <- forkIO (parseGuarded defaultParseSettings small >>= putMVar done)
        r <- timeout 10_000_000 (takeMVar done)
        case r of
          Just (Parsed m) -> fmap length m.exports @?= Just 1024
          other -> assertFailure (take 200 (show other))
    ]
  where
    on n = Extension {name = n, enabled = True}
    has n m = n `elem` m.extensions.enabled

-- | What kinds of things a module's declarations have, as names. See
-- 'declsWarmUp'.
declKinds :: Model.ParsedModule -> [Text.Text]
declKinds m =
  concatMap decl m.declarations
    <> [ case d of
           DocHeading _ -> "heading"
           DocChunk _ _ -> "chunk"
       | d <- m.docItems
       ]
    <> [ case p.kind of
           Rules _ -> "rules"
           Complete _ _ -> "complete"
           Annotation _ -> "ann"
           Default _ -> "default"
       | p <- m.pragmas
       ]
  where
    decl d =
      maybe [] info (declInfo d) <> case d of
        TypeD t -> typeDecl t
        ClassD c ->
          ["class"]
            <> ["class roles" | Just _ <- [c.roles]]
            <> ["superclasses" | Just _ <- [c.context]]
            <> ["fundeps" | not (null c.fundeps)]
            <> ["minimal" | Just _ <- [c.minimal]]
            <> concatMap method c.methods
            <> concatMap (\t -> "associated" : info t.info <> typeDecl t) c.associated
        ValueD v ->
          [ case v.definition of
              Equations -> "equations"
              PatternBound -> "pattern bound"
              ForeignImport -> "foreign import"
              NoDefinition -> "no definition"
          ]
            <> ["foreign export" | not (null v.foreignExports)]
            <> ["shared signature" | Just s <- [v.signature], length s.names > 1]
            <> ["value fixity" | Just _ <- [v.fixity]]
        PatSynD p ->
          [ case p.direction of
              Unidirectional -> "unidirectional"
              ImplicitBidirectional -> "bidirectional"
              ExplicitBidirectional -> "explicitly bidirectional"
          ]
            <> ["pattern signature" | Just _ <- [p.signature]]
            <> ["pattern field" | not (null p.fields)]
        InstanceD i ->
          ["orphan" | i.orphan] <> case i.form of
            ExplicitInstance b ->
              "instance"
                : map (const "instance method") b.methods
                  <> concatMap (\f -> "associated instance" : famInst f) b.associated
            StandaloneDeriving _ -> ["standalone deriving"]
            DerivedInstance _ -> ["derived instance"]
        FamInstD f -> famInst f
        SpliceD _ -> ["splice"]
    famInst f =
      info f.info
        <> ["orphan family instance" | f.orphan]
        <> case f.form of
          TypeInstance -> ["type instance"]
          DataInstance b ->
            "data instance"
              : concatMap con b.constructors
                <> concatMap deriving_ b.derivings
          NewtypeInstance b ->
            "newtype instance" : con b.constructor <> concatMap deriving_ b.derivings
    info i =
      ["warning" | Just _ <- [i.warning]]
        <> ["exported" | i.exported]
        <> ["not exported" | not i.exported]
        <> ["haddock" | not (null i.haddock)]
        <> [ case p.role of
               HeadPart -> "head part"
               BodyPart -> "body part"
               PragmaPart -> "pragma part"
               DocPart -> "doc part"
           | p <- NonEmpty.toList i.extent.parts
           ]
    method mt =
      ["method"]
        <> ["default signature" | Just _ <- [mt.defaultSig]]
        <> ["default method" | mt.hasDefault]
        <> ["method fixity" | Just _ <- [mt.fixity]]
    typeDecl t =
      [ case t.form of
          DataType _ -> "data"
          Newtype _ -> "newtype"
          TypeData _ -> "type data"
          Synonym -> "synonym"
          OpenFamily b | null b.defaults -> "open family"
          OpenFamily _ -> "family default"
          DataFamily _ -> "data family"
          ClosedFamily _ -> "closed family"
      ]
        <> [ "family instances"
           | case t.form of
               OpenFamily b -> not (null b.instances)
               DataFamily is -> not (null is)
               _ -> False
           ]
        <> ["kind signature" | Just _ <- [t.kindSig]]
        <> ["type roles" | Just _ <- [t.roles]]
        <> ["type fixity" | Just _ <- [t.fixity]]
        <> case t.form of
          DataType b -> concatMap con b.constructors <> concatMap deriving_ b.derivings
          TypeData b -> concatMap con b.constructors <> concatMap deriving_ b.derivings
          Newtype b -> con b.constructor <> concatMap deriving_ b.derivings
          _ -> []
    con c =
      ["constructor fixity" | Just _ <- [c.fixity]] <> case c.args of
        PrefixArgs as -> "prefix" : concatMap arg as
        InfixArgs a b -> "infix" : arg a <> arg b
        RecordArgs fs -> "record" : concatMap field fs
        GadtArgs as -> "gadt" : concatMap arg as
        GadtRecordArgs fs -> "gadt record" : concatMap field fs
    field f = "field" : info f.info <> argType f.type_
    arg a = argType a.type_ <> ["arg doc" | Just _ <- [a.doc]]
    argType a =
      [ case a.strictness of
          Unmarked -> "unmarked"
          Strict -> "strict"
          Lazy -> "lazy",
        case a.unpack of
          NoUnpackPragma -> "no unpack pragma"
          Unpack -> "unpack"
          NoUnpack -> "nounpack"
      ]
    deriving_ dc =
      [ case dc.strategy of
          NoStrategy -> "no strategy"
          StockStrategy -> "stock"
          NewtypeStrategy -> "newtype strategy"
          AnyclassStrategy -> "anyclass"
          ViaStrategy _ -> "via"
      ]

-- | Every name 'declKinds' can give.
allDeclKinds :: [Text.Text]
allDeclKinds =
  [ "ann",
    "anyclass",
    "arg doc",
    "associated",
    "associated instance",
    "bidirectional",
    "body part",
    "chunk",
    "class",
    "class roles",
    "closed family",
    "complete",
    "constructor fixity",
    "data",
    "data family",
    "data instance",
    "default",
    "default method",
    "default signature",
    "derived instance",
    "doc part",
    "equations",
    "explicitly bidirectional",
    "exported",
    "family default",
    "family instances",
    "field",
    "foreign export",
    "foreign import",
    "fundeps",
    "gadt",
    "gadt record",
    "haddock",
    "head part",
    "heading",
    "infix",
    "instance",
    "instance method",
    "kind signature",
    "lazy",
    "method",
    "method fixity",
    "minimal",
    "newtype",
    "newtype instance",
    "newtype strategy",
    "no definition",
    "no strategy",
    "no unpack pragma",
    "not exported",
    "nounpack",
    "open family",
    "orphan",
    "orphan family instance",
    "pattern bound",
    "pattern field",
    "pattern signature",
    "pragma part",
    "prefix",
    "record",
    "rules",
    "shared signature",
    "splice",
    "standalone deriving",
    "stock",
    "strict",
    "superclasses",
    "synonym",
    "type data",
    "type fixity",
    "type instance",
    "type roles",
    "unidirectional",
    "unmarked",
    "unpack",
    "value fixity",
    "via",
    "warning"
  ]

-- | Wall-clock guard. Runs after the other tests: beside the rest of
-- the suite it went past 5 s (D-378).
linearTests :: TestTree
linearTests =
  afterLinearTimeGate $
    testGroup
      "Linear time: parser"
      [ testCase "a long line with tabs parses fast" $ do
          -- 20,000 exports on one line, a tab before each. Walking the
          -- line for each span took seconds.
          let names = ["x" <> Text.pack (show i) | i <- [1 :: Int .. 20000]]
              src = "module M (\t" <> Text.intercalate ",\t" names <> ") where\n"
          r <- timeout 5_000_000 $ case parseSource defaultParseSettings src of
            Parsed m -> pure (fmap length m.exports)
            other -> assertFailure (show other) >> pure Nothing
          r @?= Just (Just 20000)
      ]

-- | A pragma, after a #warning, in #if 1.
pragmaAfterCpp :: Text.Text
pragmaAfterCpp =
  "{-# LANGUAGE CPP #-}\n#warning w\n#if 1\n{-# LANGUAGE NoSuchThing #-}\n#endif\n"

-- | 20000 macro calls make about 1 MB of exports out of 40 KB: GHC
-- takes seconds. With a limit of a few ms, it must stop soon after the
-- limit, and keep the warnings known before.
stopsWithin :: Int -> Assertion
stopsWithin limit = do
  -- Built before the clock and the timeout (D-125); parseWithin parses
  -- it afresh on each call.
  text <- evaluate (slowModule 20000)
  t0 <- getMonotonicTime
  r <- parseWithin limit settings text
  t1 <- getMonotonicTime
  case r.result of
    TextOnly t | TooSlow <- t.reason -> t.warnings @?= [UnknownExtension "NoSuchThing"]
    other -> assertFailure (take 200 (show other))
  assertBool (show (limit, t1 - t0)) (t1 - t0 < fromIntegral limit / 1e6 + 1.5)
  where
    settings = defaultParseSettings {extensions = [on "NoSuchThing"]}
    on n = Extension {name = n, enabled = True}

-- | Each call of C gives 512 exports.
slowModule :: Int -> Text.Text
slowModule calls =
  Text.unlines
    [ "{-# LANGUAGE CPP #-}",
      "#define A a,a,a,a,a,a,a,a",
      "#define B A,A,A,A,A,A,A,A",
      "#define C B,B,B,B,B,B,B,B",
      "module M (" <> Text.intercalate "," (replicate calls "C") <> ") where"
    ]

exportName :: Model.Export -> Text.Text
exportName = \case
  Model.ExportItem i -> i.name.occ
  other -> Text.pack (show other)

-- | Check a parsed module.
parsed :: ParseSettings -> Text.Text -> (Model.ParsedModule -> Assertion) -> Assertion
parsed settings src check = case parseSource settings src of
  Parsed m -> check m
  other -> assertFailure (show other)

-- | CPP, then a parse error.
parseFailureCpp :: Text.Text
parseFailureCpp = "{-# LANGUAGE CPP #-}\n#if 0\nx\n#endif\nmodule M where\nx = = 1\n"

-- | CPP, parses.
parseCpp :: Text.Text
parseCpp = "{-# LANGUAGE CPP #-}\n#if 0\nx\n#endif\nmodule M where\n"

-- | CPP, then a comment never closed.
lexFailureCpp :: Text.Text
lexFailureCpp = "{-# LANGUAGE CPP #-}\n#if 0\nx\n#endif\n{-"

-- | The regions of @#if 0@, a line, @#endif@ at line 2.
ifZero :: [(LineKind, Word, Word)]
ifZero = [(CppDirectives, 2, 2), (CppExcluded, 3, 3), (CppDirectives, 4, 4)]

-- | Kind, first and last line.
regionsOf :: LineRegions -> [(LineKind, Word, Word)]
regionsOf rs =
  [ (r.kind, fromIntegral a, fromIntegral b)
  | r <- lineRegionList rs,
    let Line a = r.firstLine
        Line b = r.lastLine
  ]
