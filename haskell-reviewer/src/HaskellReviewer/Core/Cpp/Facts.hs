{-# LANGUAGE StrictData #-}

-- | What a component's packages give CPP, and which of it a module's
-- text used (SPEC §11.4.4, D-430). See Note [Package facts].
module HaskellReviewer.Core.Cpp.Facts
  ( -- * Facts
    PackageFacts,
    PackageMacro (..),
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
import HaskellReviewer.Core.Project (PackageName (..))

{- Note [Package facts]

D-430. The parse settings have a core and package facts: the macros
that come from build-depends. The rest is the core. CPP records each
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
newtype PackageFacts = PackageFacts (Map Text PackageMacro)
  deriving (Eq, Show)

-- | What a package defines. One kind for now (D-430).
data PackageMacro
  = -- | @MIN_VERSION_pkg(…)@. We don't know the version (D-84).
    MinVersion
  deriving (Eq, Show)

-- | The facts of these build-depends. Forced by its WHNF.
packageFacts :: [PackageName] -> PackageFacts
packageFacts deps =
  PackageFacts $
    Map.fromList
      [("MIN_VERSION_" <> Text.replace "-" "_" d, MinVersion) | PackageName d <- deps]

-- | No packages.
noPackageFacts :: PackageFacts
noPackageFacts = PackageFacts Map.empty

-- | The macros, by name.
factMacros :: PackageFacts -> [(Text, PackageMacro)]
factMacros (PackageFacts ms) = Map.toList ms

-- | Every fact name starts with one of these.
factPrefixes :: [Text]
factPrefixes = ["MIN_VERSION_"]

-- | Could a package define this name? @MIN_VERSION_GLASGOW_HASKELL@
-- counts too, which does no harm.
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
