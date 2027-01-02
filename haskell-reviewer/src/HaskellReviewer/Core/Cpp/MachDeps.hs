{-# LANGUAGE StrictData #-}

-- | GHC's @MachDeps.h@, built in (SPEC §3.1). See Note [MachDeps.h].
module HaskellReviewer.Core.Cpp.MachDeps
  ( -- * The header
    machDeps,
    includeMachDeps,
  )
where

import Data.Text (Text)
import HaskellReviewer.Core.Cpp.Macros
  ( MacroTable,
    defineMacro,
    isDefined,
    parseDefine,
  )
import HaskellReviewer.Core.Project (Platform (..))

{- Note [MachDeps.h]

Code like clash's uses WORD_SIZE_IN_BITS from MachDeps.h. We don't read
the installed GHC's header (no GHC needed, nothing outside the
snapshot), so we make its defines from the platform.

The header is the same in 9.6.6, 9.10.3, 9.12.4 and 9.14.1, and so are
the values. `make cpp-check` compares us with the real one.

- MachDeps.h itself: sizes of the Haskell types, each defined as the
  name of a C one (SIZEOF_HSINT is SIZEOF_VOID_P, so a later #define of
  that one counts, as in gcc), WORD_SIZE_IN_BITS(_FLOAT), TAG_BITS and
  TAG_MASK.
- ghcautoconf.h, which it includes: only SIZEOF_x and ALIGNMENT_x. The
  rest (HAVE_*, USE_*, ...) changes with the GHC build, so a name got
  only through MachDeps.h is not defined here, with no warning.
  WORDS_BIGENDIAN is never defined: wrong on big-endian hosts (s390x,
  powerpc).
- #include "ghcautoconf.h" itself is still read as empty.

Platforms. Only the x86_64 Linux values were read from a real
ghcautoconf.h. All the others (aarch64, macOS, other 64-bit Linux,
32-bit, Windows) were computed with clang -target (sizeof and offsetof).

- A word is 4 bytes on i386, arm, powerpc, wasm32 and javascript, else
  8. So an unknown arch counts as 64-bit.
- A long is 4 with 4-byte words and on mingw32, else 8.
- 8-byte types are aligned to 4 on i386, except on mingw32, else to 8.

Like the header: the second include does nothing (#pragma once, kept by
the caller), and WORD_SIZE_IN_BITS(_FLOAT) and TAG_BITS are left alone
if already defined (#if !defined). The other names replace an earlier
definition.

The names are not package facts, so nothing is recorded.
-}

-- * The header

-- | Every name we define, with its body.
machDeps :: Platform -> [(Text, Text)]
machDeps p = always p <> wordSizes p <> tagBits p

-- | What the include line does to the table (the first one in a file).
includeMachDeps :: Platform -> MacroTable -> MacroTable
includeMachDeps p =
  unlessDefined "TAG_BITS" (tagBits p)
    . unlessDefined "WORD_SIZE_IN_BITS" (wordSizes p)
    . defineAll (always p)

-- * Internal

-- | The header's @#if !defined@. The table 'isDefined' gives back is
-- dropped: it only records fact names, and these aren't.
unlessDefined :: Text -> [(Text, Text)] -> MacroTable -> MacroTable
unlessDefined n ds table
  | fst (isDefined n table) = table
  | otherwise = defineAll ds table

defineAll :: [(Text, Text)] -> MacroTable -> MacroTable
defineAll ds table = foldl' define table ds
  where
    define m (n, body) = case parseDefine [n <> " " <> body] of
      Right (name, macro) -> defineMacro name macro m
      -- Our own text: always good (a test has every name).
      Left _ -> m

-- | The names with no guard.
always :: Platform -> [(Text, Text)]
always p =
  concatMap cType (cTypes p)
    <> concatMap hsType hsTypes
    <> [("TAG_MASK", "((1 << TAG_BITS) - 1)")]
  where
    cType t = [("SIZEOF_" <> t.name, t.size), ("ALIGNMENT_" <> t.name, t.align)]
    hsType (t, c) =
      [("SIZEOF_" <> t, "SIZEOF_" <> c), ("ALIGNMENT_" <> t, "ALIGNMENT_" <> c)]

wordSizes :: Platform -> [(Text, Text)]
wordSizes p =
  [("WORD_SIZE_IN_BITS", bits), ("WORD_SIZE_IN_BITS_FLOAT", bits <> ".0")]
  where
    bits = if is32Bit p then "32" else "64"

tagBits :: Platform -> [(Text, Text)]
tagBits p = [("TAG_BITS", if is32Bit p then "2" else "3")]

is32Bit :: Platform -> Bool
is32Bit p = p.arch `elem` ["i386", "arm", "powerpc", "wasm32", "javascript"]

-- | A C type of ghcautoconf.h.
data CType = CType
  { name :: Text,
    size :: Text,
    align :: Text
  }

cTypes :: Platform -> [CType]
cTypes p =
  same "1" ["CHAR", "UNSIGNED_CHAR", "INT8_T", "UINT8_T"]
    <> same "2" ["SHORT", "UNSIGNED_SHORT", "INT16_T", "UINT16_T"]
    <> same "4" ["INT", "UNSIGNED_INT", "INT32_T", "UINT32_T", "FLOAT"]
    <> [ CType {name = t, size = "8", align = align64}
       | t <- ["LONG_LONG", "UNSIGNED_LONG_LONG", "INT64_T", "UINT64_T", "DOUBLE"]
       ]
    <> same long ["LONG", "UNSIGNED_LONG"]
    <> same word ["VOID_P"]
  where
    same n ts = [CType {name = t, size = n, align = n} | t <- ts]
    word = if is32Bit p then "4" else "8"
    long = if is32Bit p || p.os == "mingw32" then "4" else "8"
    align64 = if p.arch == "i386" && p.os /= "mingw32" then "4" else "8"

-- | MachDeps.h: a Haskell type and the C type it's like.
hsTypes :: [(Text, Text)]
hsTypes =
  [ ("HSCHAR", "WORD32"),
    ("HSINT", "VOID_P"),
    ("HSWORD", "VOID_P"),
    ("HSDOUBLE", "DOUBLE"),
    ("HSFLOAT", "FLOAT"),
    ("HSPTR", "VOID_P"),
    ("HSFUNPTR", "VOID_P"),
    ("HSSTABLEPTR", "VOID_P")
  ]
    <> [("INT" <> n, "INT" <> n <> "_T") | n <- widths]
    <> [("WORD" <> n, "UINT" <> n <> "_T") | n <- widths]
  where
    widths = ["8", "16", "32", "64"] :: [Text]
