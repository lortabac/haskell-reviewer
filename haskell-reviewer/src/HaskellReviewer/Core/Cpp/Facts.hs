{-# LANGUAGE StrictData #-}

-- | What a component's packages give CPP, and which of it a module's
-- text used (SPEC §11.4.4, D-430). See Note [Package facts].
module HaskellReviewer.Core.Cpp.Facts
  ( -- * Facts
    PackageFacts,
    PackageMacro (..),
    DefinedBy (..),
    Fact (..),
    componentFacts,
    dependFacts,
    packageFacts,
    noPackageFacts,
    factMacros,
    factPrefixes,
    isFactName,

    -- * Facts used
    FactsUsed (..),
    useFact,
    agreeOn,
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import HaskellReviewer.Core.Project
  ( Component (..),
    ComponentName (..),
    Package (..),
    PackageName (..),
  )

{- Note [Package facts]

D-430. The parse settings have a core and package facts: the macros
from build-depends, and from the names and versions of local packages
(D-431). The rest is the core. CPP records each
fact name it asks the macro table for, and a parse keeps those names
('FactsUsed'). Two settings give the same parse of a text if their
cores are equal and they agree on the names recorded ('agreeOn').

Why it's safe: CPP is pure, and it sees the facts only through the
macro table, which is built name by name. So two runs with the same
text and core go the same way until the table gives two different
answers. If the settings agree on every name the first run asked for,
the second run asks for the same names and gives the same output.
It works both ways: the second run records the same names.

Only CPP reads the facts. Unlit, the component's flags and the first
read of the pragmas use the core; the second read and the parse use
what CPP made.

A name counts as used if it has a fact's shape ('isFactName'), even if
the file defines it or no package gives it. Too often is fine, too
rarely is a wrong parse. So:

- the table is read only through lookupMacro and isDefined
  ("HaskellReviewer.Core.Cpp.Macros"), which record;
- isMacroName doesn't record, so it says yes to every fact name, and
  the slow path asks the table.

Searching the text for the names instead would miss pasted names
(MIN_VERSION_/**/x), names split by a backslash-newline, and -D bodies.
-}

-- * Facts

-- | What the packages of a component give CPP, by macro name.
newtype PackageFacts = PackageFacts (Map Text Fact)
  deriving (Eq, Show)

-- | What a package macro expands to.
data PackageMacro
  = -- | @MIN_VERSION_pkg(…)@: 1 with any arguments (D-84).
    MinVersion
  | -- | A string literal: this text, without the quotes.
    StringMacro Text
  deriving (Eq, Show)

-- | Who defines a macro, so who wins against a @-D@ flag (Note [GHC's
-- macros] in "HaskellReviewer.Core.Cpp.Macros").
data DefinedBy
  = -- | GHC, for a dependency: ours wins.
    ByGhc
  | -- | Only Cabal's header: the flag wins.
    ByCabal
  deriving (Eq, Show)

-- | One package macro.
data Fact = Fact
  { macro :: PackageMacro,
    by :: DefinedBy
  }
  deriving (Eq, Show)

-- | @MIN_VERSION_x@ and @VERSION_x@ of these build-depends. The map has
-- the versions of the local packages; the others are @"unknown"@.
-- Forced by its WHNF.
dependFacts :: Map PackageName Text -> [PackageName] -> PackageFacts
dependFacts local deps =
  PackageFacts . Map.fromList $
    concat
      [ versionFacts ByGhc d (Map.findWithDefault "unknown" d local)
      | d <- deps
      ]

-- | 'dependFacts' with no local packages.
packageFacts :: [PackageName] -> PackageFacts
packageFacts = dependFacts Map.empty

-- | What Cabal and GHC give a component: its build-depends, the package
-- itself and @CURRENT_*@. The ids are cabal-install's for a local
-- package. A dependency wins: an exe may depend on its own package.
componentFacts :: Map PackageName Text -> Package -> Component -> PackageFacts
componentFacts local pkg c = PackageFacts (Map.union deps own)
  where
    PackageFacts deps = dependFacts local c.buildDepends
    own =
      Map.fromList $
        versionFacts ByCabal pkg.name pkg.version
          <> [ current "PACKAGE_VERSION" pkg.version,
               current "COMPONENT_ID" componentId
             ]
          <> [current "PACKAGE_KEY" componentId | isLibrary]
    current n v = ("CURRENT_" <> n, Fact (StringMacro v) ByCabal)
    PackageName name = pkg.name
    componentId = name <> "-" <> pkg.version <> "-inplace" <> suffix
    suffix = case c.name of
      Lib -> ""
      SubLib n -> "-" <> n
      Exe n -> "-" <> n
      Test n -> "-" <> n
      Bench n -> "-" <> n
    isLibrary = case c.name of
      Lib -> True
      SubLib _ -> True
      _ -> False

versionFacts :: DefinedBy -> PackageName -> Text -> [(Text, Fact)]
versionFacts who (PackageName p) version =
  [ ("MIN_VERSION_" <> n, Fact MinVersion who),
    ("VERSION_" <> n, Fact (StringMacro version) who)
  ]
  where
    n = Text.replace "-" "_" p

-- | No packages.
noPackageFacts :: PackageFacts
noPackageFacts = PackageFacts Map.empty

-- | The macros, by name.
factMacros :: PackageFacts -> [(Text, Fact)]
factMacros (PackageFacts ms) = Map.toList ms

-- | Every fact name starts with one of these. The tool macros aren't
-- facts, but they're here so the shortcut of @runCpp@ sees them;
-- recording them does no harm, as both sides lack them.
factPrefixes :: [Text]
factPrefixes =
  [ "MIN_VERSION_",
    "VERSION_",
    "MIN_TOOL_VERSION_",
    "TOOL_VERSION_",
    "CURRENT_PACKAGE_KEY",
    "CURRENT_COMPONENT_ID",
    "CURRENT_PACKAGE_VERSION"
  ]

-- | Could a package define this name? @MIN_VERSION_GLASGOW_HASKELL@ and
-- the tool macros count too, which does no harm.
isFactName :: Text -> Bool
isFactName n = any (`Text.isPrefixOf` n) factPrefixes

-- * Facts used

-- | The fact names a CPP run asked for.
data FactsUsed
  = NamesUsed (Set Text)
  | -- | Not known, or too many: every fact counts.
    AnyFact
  deriving (Eq, Show)

instance Semigroup FactsUsed where
  NamesUsed a <> NamesUsed b = NamesUsed (Set.union a b)
  _ <> _ = AnyFact

instance Monoid FactsUsed where
  mempty = NamesUsed Set.empty

-- | Most names kept.
maxNames :: Int
maxNames = 1000

-- | Record a name, if it's a fact name. Copied, so it doesn't keep the
-- file's text alive.
useFact :: Text -> FactsUsed -> FactsUsed
useFact n used = case used of
  NamesUsed ns
    | isFactName n && not (Set.member n ns) ->
        if Set.size ns >= maxNames
          then AnyFact
          else NamesUsed (Set.insert (Text.copy n) ns)
  _ -> used

-- | Do these give the same answer for every name used?
agreeOn :: FactsUsed -> PackageFacts -> PackageFacts -> Bool
agreeOn used fa@(PackageFacts a) fb@(PackageFacts b) = case used of
  NamesUsed ns -> all (\n -> Map.lookup n a == Map.lookup n b) ns
  AnyFact -> fa == fb
