{-# LANGUAGE StrictData #-}
-- fakeSettings leaves most fields out. See Note [Parser settings].
{-# OPTIONS_GHC -Wno-missing-fields #-}

-- | Parse one module with ghc-lib-parser, the way GHC would after Cabal
-- set the component's flags (SPEC §3, §3.1). Pure: GHC's parser runs in
-- its own pure monad, and we set the flags ourselves.
module HaskellReviewer.Core.Parser
  ( -- * Settings
    ParseSettings (..),
    FileKind (..),
    defaultParseSettings,
    moduleParseSettings,
    forceParseSettings,

    -- * Comparing settings
    sameCore,
    sameParse,

    -- * Parsing
    Parse (..),
    parseWithFacts,
    parseSource,
    factsUsed,
    earlyWarnings,
    lexSnippet,

    -- * For tests
    ParsedAst (..),
    parseAst,

    -- * Helpers
    canonicalExtensionNames,
  )
where

import Data.Char (toLower)
import Data.Foldable (toList)
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text.Encoding
import GHC.Data.FastString (mkFastString, unpackFS)
import GHC.Data.StringBuffer (StringBuffer, stringBufferFromByteString)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.DynFlags (DynFlags, language, safeHaskell)
import GHC.Driver.Flags
  ( GeneralFlag (Opt_Haddock),
    OnOff (..),
    extensionName,
    impliedXFlags,
  )
import GHC.Driver.Flags qualified as Ghc (Language (..))
import GHC.Driver.Session
  ( FlagSpec (..),
    defaultDynFlags,
    gopt_set,
    lang_set,
    supportedLanguagesAndExtensions,
    xFlags,
    xopt,
    xopt_set,
    xopt_unset,
  )
import GHC.Hs (GhcPs, HsModule)
import GHC.LanguageExtensions qualified as LangExt
import GHC.Parser qualified as Ghc (parseModule, parseSignature)
import GHC.Parser.Errors.Types (PsHeaderMessage (..), PsMessage (..))
import GHC.Parser.Header (toArgs)
import GHC.Parser.Lexer
  ( P (..),
    PState (..),
    ParseResult (..),
    ParserOpts,
    Token (..),
    getPsErrorMessages,
    initParserState,
    initPragState,
    lexer,
  )
import GHC.Platform (genericPlatform, platformArchOS)
import GHC.Settings
  ( FileSettings (..),
    GhcNameVersion (..),
    PlatformMisc (..),
    ToolSettings (..),
    UnitSettings (..),
  )
import GHC.Settings qualified as Ghc (Settings (..))
import GHC.Settings.Config (cProjectVersion)
import GHC.Types.Error
  ( Diagnostic (..),
    MsgEnvelope (..),
    defaultDiagnosticOpts,
    getMessages,
    unDecorated,
  )
import GHC.Types.SafeHaskell (SafeHaskellMode (..))
import GHC.Types.SrcLoc
  ( GenLocated (..),
    RealSrcLoc,
    SrcSpan (..),
    combineSrcSpans,
    getLoc,
    mkRealSrcLoc,
    mkSrcSpanPs,
    realSrcSpanStart,
    srcSpanToRealSrcSpan,
    unLoc,
  )
import GHC.Unit.Types (stringToUnitId)
import GHC.Utils.Fingerprint (fingerprint0)
import GHC.Utils.Outputable (defaultSDocContext, renderWithContext)
import HaskellReviewer.Core.Cpp
  ( CppEnv (..),
    CppOutput (..),
    FlagSource (..),
    MacroFlag (..),
    MacroFlags (..),
    macroFlag,
    macroFlags,
    runCpp,
    sameLines,
    withoutFacts,
  )
import HaskellReviewer.Core.Cpp.Facts (FactsUsed, agreeOn, noPackageFacts)
import HaskellReviewer.Core.LineRegions (LineRegions, lineRegions)
import HaskellReviewer.Core.ModuleModel
  ( Extensions (..),
    ModuleParse (..),
    ParseError (..),
    ParseWarning (..),
    ParsedModule,
    TextOnlyModule (..),
    TextOnlyReason (..),
    forceModuleParse,
    textOnlyModule,
  )
import HaskellReviewer.Core.Modules
  ( ComponentSettings (..),
    HaskellFile (..),
    Literate (..),
    Tools (..),
    toolsFrom,
  )
import HaskellReviewer.Core.Parser.Convert (convertModule)
import HaskellReviewer.Core.Parser.Helpers (SpanMap (..), toSpan)
import HaskellReviewer.Core.Parser.Lex (Lexed (..), lexTokens)
import HaskellReviewer.Core.Project
  ( Extension (..),
    GhcVersion (..),
    Language,
    Platform (..),
    hostPlatform,
    parserGhcVersion,
  )
import HaskellReviewer.Core.Project qualified as Project (Language (..))
import HaskellReviewer.Core.RelPath (relPathName)
import HaskellReviewer.Core.SourceText
  ( LooseUnlit (..),
    MarkdownCode (..),
    MarkdownLayout,
    blankSpans,
    columnMap,
    hasMarkdownBlock,
    looseReadsMarkdown,
    proseLines,
    stripBom,
    unlitBirdLatex,
    unlitLoose,
    unlitMarkdown,
  )
import HaskellReviewer.Core.Tokens (Tokens, noTokens)

{- Note [Parser settings]

GHC's flags come from three places, in this order (Cabal's):

1. The component: default-language, then default-extensions, then the
   -X... and -cpp words of ghc-options. A name GHC doesn't know: a
   warning, skipped. An unknown language: a warning, Haskell98 (D-84).
   A cpp-options word that isn't -D, -U or -I: a warning.
2. The module's LANGUAGE and OPTIONS_GHC pragmas, read by our copy of
   GHC's getOptions (readPragmas), before and after CPP (Note [Pragmas
   after CPP]). Only -X..., -cpp and the LANGUAGE names are applied.
   -D and -U go to CPP. -F and -pgmF count with ghc-options for "is
   this preprocessed?" (D-103). Any other OPTIONS_GHC word never
   reaches GHC's flag code: it's an IgnoredPragmaFlag warning. -pgmL in
   a pragma does nothing, like in GHC (unlit runs before GHC reads the
   pragmas).
3. Haddock is always on, so we get the doc comments.
4. Safe Haskell, once all flags are in, like GHC's safeFlagCheck: under
   Safe, TemplateHaskell, GeneralizedNewtypeDeriving and DerivingVia are
   turned off, with a warning each. Two different modes (Safe, then
   Unsafe) is an error in GHC, which keeps the first. We keep the first
   too, with a warning, and go on.

The packages of build-depends give no flags: only CPP sees them (Note
[Package facts] in "HaskellReviewer.Core.Cpp.Facts"). ghc-options are
compared as written, so a new -W flag counts as a change.

Only names that were applied go in fromPragmas. Unknown ones are
warnings.

We set the flags ourselves (xopt_set and friends, plus the implied
flags) instead of calling parseDynamicFlags: that one is IO, and it
would act on any flag the code under review gives it.

An unknown name in a LANGUAGE pragma fails the module, with GHC's
error: GHC fails it too. getOptions reports that by throwing in pure
code, so readPragmas is a copy that returns an Either. A lexer error in
the header ends the tokens with an EOF, as in GHC, so a broken LANGUAGE
pragma is an error too.

fakeSettings is from ghc-lib's mini-hlint example. Only the fields the
parser reads are set; the others are left out (-Wno-missing-fields) and
would throw if read. The parser never reads them.
-}

{- Note [Pragmas after CPP]

GHC reads the pragmas twice. First on the file (after unlit): that read
says if CPP runs, and with which -D and -U. Then on the text CPP made.
-F and -pgmF count from both reads (checked with ghc 9.14: an
OPTIONS_GHC -F inside #if 1 runs the preprocessor). The extensions
come from the second read alone, starting again from the component's
flags. So a LANGUAGE pragma inside #if 0 does nothing, and one inside
an #if 1 counts (the first read never sees it: it stops at the first
line that isn't a pragma or a comment). We do the same, and the pragma
warnings come from the second read too.

runCpp decides by itself when the text needs no work (D-129), so CPP
on means we always call it.

GHC's spans are on the CPP text. Tabs are converted on that text, then
mapSpan takes the span back to the file (SpanMap).
-}

-- * Settings

-- | All the parse depends on, apart from the text. Part of the parse
-- key (SPEC §11.4.4). The package facts are in 'cpp'; the rest is the
-- core ('sameCore').
data ParseSettings = ParseSettings
  { language :: Language,
    extensions :: [Extension],
    -- | The component's, as written.
    ghcOptions :: [Text],
    -- | The cpp-options words that are not @-D@, @-U@ or @-I@, for
    -- warnings. The flags are in 'cpp'.
    ignoredCppOptions :: [Text],
    literate :: Literate,
    kind :: FileKind,
    cpp :: CppEnv
  }
  deriving (Eq, Show)

-- | How GHC parses the file.
data FileKind
  = ModuleFile
  | -- | A Backpack signature (.hsig, .lhsig).
    SignatureFile
  deriving (Eq, Show)

-- | GHC2021 and nothing else, as for files outside any component (D-84).
defaultParseSettings :: ParseSettings
defaultParseSettings =
  ParseSettings
    { language = Project.GHC2021,
      extensions = [],
      ghcOptions = [],
      ignoredCppOptions = [],
      literate = NotLiterate,
      kind = ModuleFile,
      cpp =
        CppEnv
          { ghc = parserGhcVersion,
            platform = hostPlatform,
            flags = [],
            facts = noPackageFacts
          }
    }

-- | The settings for a file of the module index, with the project's
-- GHC. A .hsig or .lhsig file is a signature, as for GHC.
moduleParseSettings :: GhcVersion -> ComponentSettings -> HaskellFile -> ParseSettings
moduleParseSettings ghc c file =
  ParseSettings
    { language = c.language,
      extensions = c.extensions,
      ghcOptions = c.ghcOptions,
      ignoredCppOptions = withoutIncludes cppFlags.rest,
      literate = file.literate,
      kind = if signature then SignatureFile else ModuleFile,
      cpp =
        CppEnv
          { ghc = ghc,
            platform = hostPlatform,
            flags = cppFlags.found <> (macroFlags GhcOptions c.ghcOptions).found,
            facts = c.facts
          }
    }
  where
    signature = any (`Text.isSuffixOf` relPathName file.path) [".hsig", ".lhsig"]
    cppFlags = macroFlags CppOptions c.cppOptions

-- | Force the settings fully: workers compare them in STM, so a thunk
-- in there would be forced by many threads at once (Q-RTS-BLACKHOLE).
forceParseSettings :: ParseSettings -> ()
forceParseSettings s =
  language s.language `seq`
    each (\e -> e.name `seq` e.enabled `seq` ()) s.extensions `seq`
      each (`seq` ()) s.ghcOptions `seq`
        each (`seq` ()) s.ignoredCppOptions `seq`
          s.literate `seq`
            s.kind `seq`
              cppEnv s.cpp
  where
    language = \case
      Project.UnknownLanguage t -> t `seq` ()
      l -> l `seq` ()
    cppEnv c =
      let GhcVersion v = c.ghc
       in each (`seq` ()) v `seq`
            c.platform.os `seq`
              c.platform.arch `seq`
                each flag c.flags `seq`
                  c.facts `seq`
                    ()
    flag = \case
      Define n b -> n `seq` b `seq` ()
      Undefine n -> n `seq` ()
    each f = foldr (\x r -> f x `seq` r) ()

-- | Equal, apart from the package facts. A new field is in the core
-- unless it's blanked here.
sameCore :: ParseSettings -> ParseSettings -> Bool
sameCore a b = blank a == blank b
  where
    -- SpanMap has a cpp too: kind tells GHC which record it is.
    blank s = s {kind = s.kind, cpp = withoutFacts s.cpp}

-- | Does a text give the same parse with both settings? Takes the facts
-- used by its parse with one of them, no matter which. See Note
-- [Package facts] in "HaskellReviewer.Core.Cpp.Facts".
sameParse :: FactsUsed -> ParseSettings -> ParseSettings -> Bool
sameParse used a b = agreeOn used a.cpp.facts b.cpp.facts && sameCore a b

-- | Without @-I dir@ and @-Idir@: silent until we read includes.
withoutIncludes :: [Text] -> [Text]
withoutIncludes = \case
  "-I" : _ : ws -> withoutIncludes ws
  w : ws
    | "-I" `Text.isPrefixOf` w -> withoutIncludes ws
    | otherwise -> w : withoutIncludes ws
  [] -> []

-- * Parsing

-- | A module's parse, and the package facts it used.
data Parse = Parse
  { result :: ModuleParse,
    used :: FactsUsed
  }

-- | Parse a module's text. The result is fully forced once it's in WHNF,
-- so nothing in it points at GHC's AST (D-61).
--
-- GHC can still throw on a bug of its own: callers catch that (see
-- "HaskellReviewer.Effects.Parser").
parseWithFacts :: ParseSettings -> Text -> Parse
parseWithFacts settings input = forceModuleParse r `seq` Parse {result = r, used = u}
  where
    (u, r) = run (\p -> Parsed (convertParsed p)) id settings input

-- | 'parseWithFacts', only the parse.
parseSource :: ParseSettings -> Text -> ModuleParse
parseSource settings input = (parseWithFacts settings input).result

{- Note [CPP surely off]

'factsUsed' runs on many modules before the first listing (D-430), and
most of them don't use CPP. Reading the pragmas is the slow part, so we
skip it when a plain look at the text says CPP can't be on. Then no
fact is used.

CPP is on only if the Cpp extension is set after the first read of the
pragmas. Its only name is CPP, no other extension implies it and no
language has it. So it comes from:

- the component: an extension, or -cpp or -XCPP in ghc-options. Any
  extension or option with "cpp" in it, in any case, takes the slow
  path;
- a LANGUAGE pragma. Extension names are case-sensitive and can't be
  escaped, so the text has "CPP";
- an OPTIONS or OPTIONS_GHC pragma. Its words can be quoted and escaped
  ("-X\\67PP"), so we don't look at them: the word OPTIONS is enough.
  GHC puts pragma names in lower case with 'toLower', and so do we
  (that makes an i of the Turkish dotted capital I).

We look at the text after unlit, as GHC does. cpp-options, -F and -pgmF
don't turn CPP on.
-}

-- | The facts 'parseWithFacts' gives, without GHC's parser: it stops
-- after CPP, or before the pragmas (Note [CPP surely off]).
factsUsed :: ParseSettings -> Text -> FactsUsed
factsUsed settings input
  | Right text <- unlit settings input, cppSurelyOff settings text = mempty
  | otherwise = fst (run (const ()) (const ()) settings input)

-- | Takes the text after unlit. See Note [CPP surely off].
cppSurelyOff :: ParseSettings -> Text -> Bool
cppSurelyOff settings text =
  not (any saysCpp (map (.name) settings.extensions <> settings.ghcOptions))
    && not ("CPP" `Text.isInfixOf` text)
    && not (saysOptions text)
  where
    saysCpp = ("cpp" `Text.isInfixOf`) . Text.toLower
    -- "options" in any case, without copying the text.
    saysOptions t = case Text.uncons (Text.dropWhile (\c -> c /= 'o' && c /= 'O') t) of
      Nothing -> False
      Just (_, rest) -> startsWith "ptions" rest || saysOptions rest
    startsWith word t = case (word, Text.uncons t) of
      ([], _) -> True
      (w : ws, Just (c, rest)) -> toLower c == w && startsWith ws rest
      (_, Nothing) -> False

-- | GHC's AST of a module that parsed, with what we need to read it,
-- and our model of it. For tests (the oracles of the occurrence table).
data ParsedAst = ParsedAst
  { ast :: GenLocated SrcSpan (HsModule GhcPs),
    spans :: SpanMap,
    tokens :: Tokens,
    model :: ParsedModule
  }

-- | Like 'parseSource', with GHC's AST when the parse works. For tests.
parseAst :: ParseSettings -> Text -> Either ModuleParse ParsedAst
parseAst settings input = snd (run onParsed Left settings input)
  where
    onParsed p =
      Right
        ParsedAst
          { ast = p.ast,
            spans = p.spans,
            tokens = p.tokens,
            model = convertParsed p
          }

-- | What a successful parse hands to the conversion.
data GhcParse = GhcParse
  { spans :: SpanMap,
    extensions :: Extensions,
    warnings :: [ParseWarning],
    tokens :: Tokens,
    regions :: LineRegions,
    ast :: GenLocated SrcSpan (HsModule GhcPs)
  }

convertParsed :: GhcParse -> ParsedModule
convertParsed p = convertModule p.spans p.extensions p.warnings p.tokens p.regions p.ast

-- | Parse, then the first function on success, the second on anything
-- else. Also the facts used: a lazy pair, so they come without the
-- parse.
run ::
  (GhcParse -> r) -> (ModuleParse -> r) -> ParseSettings -> Text -> (FactsUsed, r)
run onParsed onOther settings input = case unlit settings input of
  -- See Note [Unlit] in HaskellReviewer.Core.SourceText.
  Left layout ->
    noFacts $ textOnly (Preprocessed "markdown-unlit") [MarkdownMovesCode layout]
  Right text -> withText text
  where
    -- CPP didn't run.
    noFacts r = (mempty, r)
    withText text = case readPragmas (initParserOpts comp.dflags) (toBuffer text) of
      Left e ->
        noFacts $
          textOnlyWith
            (lineRegions [] (prose text))
            (PragmaFailed (headerError (plainSpans text) e))
            []
      Right args
        | Just tool <- (toolsFrom (settings.ghcOptions <> args)).pgmF ->
            noFacts $ textOnly (Preprocessed tool) []
        | not (xopt LangExt.Cpp first.dflags) ->
            noFacts $
              parseWith first text (plainSpans text) (lineRegions [] (prose text)) []
        | otherwise ->
            let out = runCpp settings.cpp first.macros text
             in (out.used, afterCpp args (prose text) out)
        where
          first = applyPragmas comp.dflags args
    comp = componentFlags settings
    early = earlyWarnings settings input
    textOnly reason later = onOther (TextOnly (textOnlyModule reason (early <> later)))
    textOnlyWith regions reason later =
      onOther
        ( TextOnly
            TextOnlyModule {reason = reason, warnings = early <> later, regions = regions}
        )
    -- Only literate files have prose.
    prose text = case settings.literate of
      NotLiterate -> []
      _ -> proseLines (stripBom input) text
    -- The pragmas again, on the text after CPP, from the component's
    -- flags (Note [Pragmas after CPP]).
    afterCpp firstArgs proseRanges out =
      let spans = SpanMap {columns = columnMap out.text, cpp = out.positions}
          notes = map FromCpp out.warnings
          regions = lineRegions out.regions proseRanges
          -- -F and -pgmF from both reads.
          tools args = toolsFrom (settings.ghcOptions <> firstArgs <> args)
       in case readPragmas (initParserOpts comp.dflags) (toBuffer out.text) of
            Left e ->
              textOnlyWith regions (PragmaFailed (headerError spans e)) notes
            Right args
              | Just tool <- (tools args).pgmF -> textOnly (Preprocessed tool) notes
              | otherwise ->
                  parseWith (applyPragmas comp.dflags args) out.text spans regions notes
    parseWith pragmas t spans regions notes =
      case unP parser (initParserState opts parseBuf startLoc) of
        PFailed st -> failed (errorsOf st)
        POk st m -> case errorsOf st of
          [] ->
            spans `seq`
              onParsed
                GhcParse
                  { spans = spans,
                    extensions = exts,
                    warnings = early <> later <> lexWarnings,
                    tokens = tokens,
                    regions = regions,
                    ast = m
                  }
          errs -> failed errs
      where
        -- See Note [Second lex] and Note [LINE pragmas] in
        -- HaskellReviewer.Core.Parser.Lex.
        lexed = lexTokens opts spans startLoc (toBuffer t)
        (tokens, lexWarnings) = case lexed of
          Just l -> (l.tokens, [])
          Nothing -> (noTokens, [CouldNotLex])
        parseBuf = case lexed of
          Just l
            | not (null l.positionPragmas) -> toBuffer (blankSpans l.positionPragmas t)
          _ -> toBuffer t
        later = pragmas.warnings <> notes
        parser = case settings.kind of
          ModuleFile -> Ghc.parseModule
          SignatureFile -> Ghc.parseSignature
        opts = initParserOpts pragmas.dflags
        exts = extensionsOf pragmas.dflags pragmas.names
        errorsOf st = toList (getMessages (getPsErrorMessages st))
        -- See Note [Text-only tokens].
        failed errs =
          textOnlyWith regions (ParseFailed (firstError errs) ((.tokens) <$> lexed)) later
        firstError = \case
          e : _ -> diagnosticError spans (errMsgSpan e) (errMsgDiagnostic e)
          -- PFailed always has an error. Just in case.
          [] -> ParseError {message = "parse failed", code = Nothing, span = Nothing}

{- Note [Text-only tokens]

A module that lexes but fails to parse is still highlighted (SPEC
§5.6, §3.1), so a parse failure keeps the tokens of the second lex
(they're built anyway: the parse needs the lex first). If the lex
failed too, there are none.

Other text-only modules get no tokens: no extra lex for a pragma
failure or a markdown file that moves code, and a -pgmF file, a crash
or a timeout stay plain. CPP's regions and literate prose are kept
whenever we have them (all but -pgmF, markdown that moves code, a crash
and a timeout), so a module that fails to lex still shows its #if
lines.
-}

-- | The warnings known before parsing: unlit's and the component's.
-- For a parse that gave up (too slow, crashed). Cheap: no sort, no
-- @top:@ key read (Note [Unlit] in "HaskellReviewer.Core.SourceText").
earlyWarnings :: ParseSettings -> Text -> [ParseWarning]
earlyWarnings settings input = unlitWarnings <> (componentFlags settings).warnings
  where
    unlitWarnings = case settings.literate of
      NotLiterate -> []
      BirdOrLatex -> []
      MarkdownUnlit -> [NoMarkdownCode | not (hasMarkdownBlock (stripBom input))]
      LooseLiterate -> [ReadAsMarkdown | looseReadsMarkdown (stripBom input)]

-- | The text GHC reads. Or, when markdown-unlit would move code, how:
-- then we don't parse.
unlit :: ParseSettings -> Text -> Either MarkdownLayout Text
unlit settings input = case settings.literate of
  NotLiterate -> Right (stripBom input)
  BirdOrLatex -> Right (unlitBirdLatex (stripBom input))
  MarkdownUnlit -> maybe (Right "") markdown (unlitMarkdown (stripBom input))
  LooseLiterate -> case unlitLoose (stripBom input) of
    UsedGhcUnlit t -> Right t
    UsedMarkdownUnlit c -> markdown c
  where
    markdown = \case
      InPlace t -> Right t
      NeedsLayout l -> Left l

-- | The tokens of a piece of Haskell that isn't a module, like a code
-- block in a Markdown file: GHC2021, no pragmas read, no CPP. Spans are
-- on the text given. 'Nothing' if it doesn't lex.
lexSnippet :: Text -> Maybe Tokens
lexSnippet t =
  (.tokens) <$> lexTokens opts (plainSpans t) startLoc (toBuffer t)
  where
    opts = initParserOpts (componentFlags defaultParseSettings).dflags

-- | Spans on text that didn't go through CPP.
plainSpans :: Text -> SpanMap
plainSpans t = SpanMap {columns = columnMap t, cpp = sameLines}

-- | The text as GHC's buffer.
toBuffer :: Text -> StringBuffer
toBuffer = stringBufferFromByteString . Text.Encoding.encodeUtf8

-- | GHC wants a file name in its locations. We never show it.
startLoc :: RealSrcLoc
startLoc = mkRealSrcLoc (mkFastString "input") 1 1

-- * Flags

-- | Flags and what we had to work around.
data Flags = Flags
  { dflags :: DynFlags,
    warnings :: [ParseWarning]
  }

-- | The component's flags. See Note [Parser settings].
componentFlags :: ParseSettings -> Flags
componentFlags settings =
  Flags
    { dflags = withExtensions,
      warnings = langWarnings <> reverse extWarnings <> cppWarnings
    }
  where
    base = gopt_set (defaultDynFlags fakeSettings) Opt_Haddock
    (lang, langWarnings) = case settings.language of
      Project.Haskell98 -> (Ghc.Haskell98, [])
      Project.Haskell2010 -> (Ghc.Haskell2010, [])
      Project.GHC2021 -> (Ghc.GHC2021, [])
      Project.GHC2024 -> (Ghc.GHC2024, [])
      Project.UnknownLanguage t -> (Ghc.Haskell98, [UnknownLanguage t])
    withLanguage = lang_set base (Just lang)
    names =
      [if e.enabled then e.name else "No" <> e.name | e <- settings.extensions]
        <> [n | o <- settings.ghcOptions, Just n <- [Text.stripPrefix "-X" o]]
        <> ["CPP" | "-cpp" `elem` settings.ghcOptions]
    -- Warnings in reverse.
    (withExtensions, extWarnings) = foldl' step (withLanguage, []) names
    step (df, ws) n = case applyName n df of
      Applied df' -> (df', ws)
      AppliedWith w df' -> (df', w : ws)
      Unknown -> (df, UnknownExtension n : ws)
    cppWarnings = map IgnoredCppOption settings.ignoredCppOptions

-- | All the module's flags: the component's, then its pragmas'.
data PragmaFlags = PragmaFlags
  { dflags :: DynFlags,
    -- | The names applied from the pragmas, as written.
    names :: [Text],
    -- | @-D@ and @-U@, in order, for CPP.
    macros :: [MacroFlag],
    warnings :: [ParseWarning]
  }

-- | Apply what readPragmas found, then the Safe Haskell check. See
-- Note [Parser settings].
applyPragmas :: DynFlags -> [Text] -> PragmaFlags
applyPragmas = go [] [] []
  where
    -- Names, macro flags and warnings in reverse.
    go names ms ws df = \case
      [] ->
        let (df', safeWarnings) = safeCheck df
         in PragmaFlags
              { dflags = df',
                -- A name given twice is listed once, first place.
                names = nub (reverse names),
                macros = reverse ms,
                warnings = reverse ws <> safeWarnings
              }
      a : rest
        | Just n <- Text.stripPrefix "-X" a -> named n rest
        | a == "-cpp" -> named "CPP" rest
        | Just m <- macroFlag GhcOptions a -> go names (m : ms) ws df rest
        | a == "-F" -> go names ms ws df rest
        | a `elem` ["-pgmF", "-haddock-opts", "-#include"] ->
            go names ms ws df (drop 1 rest)
        | "-pgmF" `Text.isPrefixOf` a -> go names ms ws df rest
        | otherwise ->
            -- With its arguments, if any: -pgmL tool.
            let (args, rest') = break ("-" `Text.isPrefixOf`) rest
             in go names ms (IgnoredPragmaFlag (Text.unwords (a : args)) : ws) df rest'
      where
        named n rest = case applyName n df of
          Applied df' -> go (n : names) ms ws df' rest
          AppliedWith w df' -> go (n : names) ms (w : ws) df' rest
          Unknown -> go names ms (UnknownExtension n : ws) df rest

-- | Like GHC's safeFlagCheck: under -XSafe, the extensions Safe Haskell
-- forbids are turned off, with a warning each.
safeCheck :: DynFlags -> (DynFlags, [ParseWarning])
safeCheck df
  | safeHaskell df /= Sf_Safe = (df, [])
  | otherwise = foldl' check (df, []) unsafeExtensions
  where
    check (d, ws) e
      | xopt e d = (xopt_unset d e, ws <> [SafeTurnsOff (canonical e)])
      | otherwise = (d, ws)
    -- GHC's unsafeFlags.
    unsafeExtensions =
      [LangExt.GeneralizedNewtypeDeriving, LangExt.DerivingVia, LangExt.TemplateHaskell]

-- | What a -X name does.
data Setting
  = SetLanguage Ghc.Language
  | SetSafe SafeHaskellMode
  | SetExtension LangExt.Extension
  | UnsetExtension LangExt.Extension

-- | The result of one -X name.
data Applied
  = Applied DynFlags
  | -- | Applied, but with something to say.
    AppliedWith ParseWarning DynFlags
  | -- | GHC doesn't know the name.
    Unknown

-- | Apply a -X name: a language, a Safe Haskell mode, @Foo@ or @NoFoo@.
applyName :: Text -> DynFlags -> Applied
applyName n df = maybe Unknown apply (Map.lookup n settingNames)
  where
    apply = \case
      SetLanguage l -> Applied (lang_set df (Just l))
      SetSafe m
        -- GHC's combineSafeFlags: a second, different mode is an error,
        -- and the first one stays.
        | safeHaskell df == Sf_None || safeHaskell df == m ->
            Applied df {safeHaskell = m}
        | otherwise ->
            AppliedWith (SafeModesClash (safeName (safeHaskell df)) n) df
      SetExtension e -> Applied (setExtension e df)
      UnsetExtension e -> Applied (xopt_unset df e)
    safeName = \case
      Sf_Safe -> "Safe"
      Sf_Trustworthy -> "Trustworthy"
      Sf_Unsafe -> "Unsafe"
      _ -> "none"

-- | Like GHC's setExtensionFlag': with the extensions it implies.
setExtension :: LangExt.Extension -> DynFlags -> DynFlags
setExtension e df = foldr implied (xopt_set df e) [x | (e', x) <- impliedXFlags, e' == e]
  where
    implied x d = case x of
      On e2 -> setExtension e2 d
      Off e2 -> xopt_unset d e2

-- | Every -X name GHC knows, with its alternate spellings.
settingNames :: Map Text Setting
settingNames =
  Map.fromList $
    [(Text.pack (show l), SetLanguage l) | l <- [minBound .. maxBound]]
      <> [ ("Safe", SetSafe Sf_Safe),
           ("Trustworthy", SetSafe Sf_Trustworthy),
           ("Unsafe", SetSafe Sf_Unsafe)
         ]
      <> concat
        [ [(n, SetExtension e), ("No" <> n, UnsetExtension e)]
        | f <- xFlags,
          let n = Text.pack (flagSpecName f)
              e = flagSpecFlag f
        ]

-- | The extensions part of the model.
extensionsOf :: DynFlags -> [Text] -> Extensions
extensionsOf df names =
  Extensions
    { language = maybe "Haskell98" (Text.pack . show) (language df),
      enabled = sort [canonical e | e <- [minBound .. maxBound], xopt e df],
      fromPragmas = names
    }

-- | GHC's main name for an extension (the first of its xFlags names).
canonical :: LangExt.Extension -> Text
canonical = Text.pack . extensionName

-- | Every extension's main name, for tests.
canonicalExtensionNames :: [Text]
canonicalExtensionNames = map canonical [minBound .. maxBound]

-- * Pragmas

-- | A header error: GHC's message and where.
data HeaderError = HeaderError SrcSpan PsHeaderMessage

-- | Our copy of GHC's getOptions: the LANGUAGE names (as @-XFoo@) and
-- the OPTIONS_GHC words of the header, in order. GHC's throws on errors;
-- this one returns them. See Note [Parser settings].
--
-- Adapted from GHC's GHC.Parser.Header.getOptions' (BSD-3, © The
-- University Court of the University of Glasgow; see ghc-lib-parser's
-- LICENSE).
readPragmas :: ParserOpts -> StringBuffer -> Either HeaderError [Text]
readPragmas opts buf = go (lexAll (initPragState opts buf startLoc))
  where
    -- Like GHC's getToks: a lexer error ends the list with an EOF.
    lexAll st = case unP (lexer False pure) st of
      POk st' t -> case unLoc t of
        ITeof -> [t]
        _ -> t : lexAll st'
      PFailed st' -> [L (mkSrcSpanPs (last_loc st')) ITeof]
    go = \case
      open : close : rest
        | IToptions_prag str <- unLoc open,
          ITclose_prag <- unLoc close ->
            case srcSpanToRealSrcSpan (getLoc open) of
              Just real -> case toArgs (realSrcSpanStart real) str of
                Left _ ->
                  let loc = combineSrcSpans (getLoc open) (getLoc close)
                   in Left (HeaderError loc (PsErrParseOptionsPragma str))
                Right args -> (map (Text.pack . unLoc) args <>) <$> go rest
              Nothing -> go rest
        | ITinclude_prag str <- unLoc open,
          ITclose_prag <- unLoc close ->
            (["-#include", Text.pack str] <>) <$> go rest
        | ITdocOptions str _ <- unLoc open,
          ITclose_prag <- unLoc close ->
            (["-haddock-opts", Text.pack str] <>) <$> go rest
      open : rest
        | ITlanguage_prag <- unLoc open -> language rest
      t : rest
        | isComment (unLoc t) -> go rest
      _ -> Right []
    language = \case
      L loc (ITconid fs) : rest -> do
        let name = unpackFS fs
        if Set.member name supportedNames
          then ("-X" <> Text.pack name :) <$> languageRest rest
          else Left (HeaderError loc (PsErrUnsupportedExt name []))
      t : _ -> Left (HeaderError (getLoc t) PsErrParseLanguagePragma)
      [] -> Right []
    languageRest = \case
      L _ ITcomma : more -> language more
      L _ ITclose_prag : more -> go more
      t : _ -> Left (HeaderError (getLoc t) PsErrParseLanguagePragma)
      [] -> Right []
    isComment = \case
      ITlineComment {} -> True
      ITblockComment {} -> True
      ITdocComment {} -> True
      _ -> False

-- | What GHC accepts in a LANGUAGE pragma.
supportedNames :: Set String
supportedNames =
  Set.fromList (supportedLanguagesAndExtensions (platformArchOS genericPlatform))

-- * Errors

-- | A header error as a 'ParseError', worded like GHC.
headerError :: SpanMap -> HeaderError -> ParseError
headerError spans (HeaderError loc msg) =
  diagnosticError spans loc (PsHeaderMessage msg)

-- | GHC's message, code and span.
diagnosticError :: SpanMap -> SrcSpan -> PsMessage -> ParseError
diagnosticError spans loc msg =
  ParseError
    { message = Text.intercalate "\n" (map render blocks),
      code = Text.pack . show <$> diagnosticCode msg,
      span = toSpan spans loc
    }
  where
    blocks = unDecorated (diagnosticMessage (defaultDiagnosticOpts @PsMessage) msg)
    render = Text.strip . Text.pack . renderWithContext defaultSDocContext

-- * GHC settings

-- | See Note [Parser settings].
--
-- From ghc-lib's mini-hlint example (github.com/digital-asset/ghc-lib,
-- BSD-3).
fakeSettings :: Ghc.Settings
fakeSettings =
  Ghc.Settings
    { Ghc.sGhcNameVersion =
        GhcNameVersion
          { ghcNameVersion_programName = "ghc",
            ghcNameVersion_projectVersion = cProjectVersion
          },
      Ghc.sFileSettings = FileSettings {},
      Ghc.sTargetPlatform = genericPlatform,
      Ghc.sPlatformMisc = PlatformMisc {},
      Ghc.sToolSettings = ToolSettings {toolSettings_opt_P_fingerprint = fingerprint0},
      Ghc.sUnitSettings = UnitSettings {unitSettings_baseUnitId = stringToUnitId "base"}
    }
