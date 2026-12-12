#!/bin/sh
# The Changes view (D-386): one repo with a module per primary class,
# flag, deriving case and edge. Diff HEAD~1..HEAD. Packages: sem
# (modules under sem/src) and flags (settings and CPP flags).
#
# Module (base -> head)      expected
#   Sig       sigF sig Int -> Integer        signature
#   Body      bodyF * 2 -> * 3               body
#   Docs      docsF Haddock edited           docs
#   Fmt       fmtF spaces and a comment      formatting
#   Added     addedF added; New (new module) added
#   Removed   removedT removed; Gone (removed module)   removed
#   MoveFrom  movedF to MoveTo, same text    moved or renamed only, moved
#   Rename    oldName -> newName, same body  moved or renamed only, renamed
#   MoveFrom  movedSig to MoveTo, sig edit   signature, moved
#   Rename    oldBody -> newBody, literal    body, renamed
#   SigDocs   signature + Haddock            signature, docs also
#   BodyDocs  body + Haddock                 body, docs also
#   DerivAdd  deriving Show -> (Show, Eq)    signature + added instance
#   DerivDel  deriving (Show, Eq) -> Show    signature + removed instance
#   Strategy  deriving stock -> newtype      signature + instance
#   Standalone clause <-> standalone deriving  signature + instance, x2
#   Alpha     instance head alpha-renamed    nothing
#   InstCtx   instance context grows         signature
#   Bundle    Fresh added, deriving 3; two   added: Fresh, then two
#             instances of Kept added; App   instance bundles (D-405);
#             added, mtl-style deriving      App's holds MonadReader Env
#   Class     method sig, method added, class context   signature, added
#   Cpp       edits in dead #if 0 branches   other: no-token; formatting
#   Splice    makeLenses -> makePrisms       other: splice
#   Broken    head does not parse            other: not-parsed
#   TextOnly  unknown extension, on both sides: text only   other: not-parsed
#   WasBroken base does not parse, head does   other: not-parsed (base)
#   NewBroken new module that does not parse    other: not-parsed (head)
#   flags/Fast  #ifdef FAST, cpp-options added   body
#   flags/Same  unchanged, but the options changed   other: settings
#   Callers   unchanged; uses sigF, removedT, oldName, movedF and the
#             method area: Affected (not an entry)
#   sem.cabal, flags.cabal, README.md, notes.txt, old.txt   file lines
#
# Usage: /bin/sh semantic.sh DIR
. "$(dirname "$0")/lib.sh"
d=$1
repo_init "$d"
s=$d/sem/src
f=$d/flags/src
mkdir -p "$s" "$f"

# put MODULE: the module's file, from stdin.
put() {
  cat > "$s/$1.hs"
}

printf 'packages: sem flags\n' > "$d/cabal.project"

sem_cabal() {
  cat > "$d/sem/sem.cabal" <<CABAL
cabal-version: 3.0
name: sem
version: 0.1

library
  exposed-modules: $1
  hs-source-dirs: src
  default-language: Haskell2010
CABAL
}

flags_cabal() {
  cat > "$d/flags/flags.cabal" <<CABAL
cabal-version: 3.0
name: flags
version: 0.1

library
  exposed-modules: Fast Same
  hs-source-dirs: src
  default-language: Haskell2010$1
CABAL
}

# ---- base ----

sem_cabal "Sig Body Docs Fmt Added Removed Gone MoveFrom Rename SigDocs
    BodyDocs DerivAdd DerivDel Strategy Standalone Alpha InstCtx Bundle Class
    Cpp Splice Broken TextOnly WasBroken Callers"
flags_cabal ""

put Sig <<'EOF2'
module Sig where

sigF :: Int -> Int
sigF x = x + 1
EOF2

put Body <<'EOF2'
module Body where

bodyF :: Int -> Int
bodyF x = x * 2
EOF2

put Docs <<'EOF2'
module Docs where

-- | Old docs.
docsF :: Int
docsF = 3
EOF2

put Fmt <<'EOF2'
module Fmt where

fmtF :: Int
fmtF = 4
EOF2

put Added <<'EOF2'
module Added where

addedKeep :: Int
addedKeep = 1
EOF2

put Removed <<'EOF2'
module Removed where

removedKeep :: Int
removedKeep = 1

removedT :: Char
removedT = 'x'
EOF2

put Gone <<'EOF2'
module Gone where

goneF :: Double
goneF = 2.5
EOF2

put MoveFrom <<'EOF2'
module MoveFrom where

stay :: Int
stay = 1

movedF :: [Int] -> [Int]
movedF xs = filter even (map (+ 1) xs) ++ [1, 2, 3]

movedSig :: Int -> Int
movedSig n = n * 3 + length (show n) - 1 + n `div` 2
EOF2

put Rename <<'EOF2'
module Rename where

oldName :: [Int] -> [Int]
oldName xs = reverse (filter odd (map (* 2) xs)) ++ [4, 5, 6]

oldBody :: [Int] -> Int
oldBody ys = sum (map (+ 7) (filter even ys)) + length ys + 100 - 3
EOF2

put SigDocs <<'EOF2'
module SigDocs where

-- | Old docs.
sdF :: Int -> Int
sdF x = x
EOF2

put BodyDocs <<'EOF2'
module BodyDocs where

-- | Old docs.
bdF :: Int -> Int
bdF x = x + 1
EOF2

put DerivAdd <<'EOF2'
module DerivAdd where

data DA = DA Int deriving Show
EOF2

put DerivDel <<'EOF2'
module DerivDel where

data DD = DD Int deriving (Show, Eq)
EOF2

put Strategy <<'EOF2'
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module Strategy where

newtype SN = SN Int
  deriving stock (Eq)
EOF2

put Standalone <<'EOF2'
{-# LANGUAGE StandaloneDeriving #-}
module Standalone where

data TS = TS Int
  deriving (Eq)

data TC = TC Bool

deriving instance Eq TC
EOF2

put Alpha <<'EOF2'
module Alpha where

data Box a = Box a

instance Show a => Show (Box a) where
  show (Box x) = "Box " ++ show x
EOF2

put InstCtx <<'EOF2'
module InstCtx where

data Wrap a = Wrap a

instance Show a => Show (Wrap a) where
  show (Wrap x) = "Wrap " ++ show x
EOF2

put Bundle <<'EOF2'
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module Bundle where

data Kept = Kept Int
EOF2

put Class <<'EOF2'
module Class where

class Shape a where
  area :: a -> Int

class Named a where
  name :: a -> String
EOF2

put Cpp <<'EOF2'
{-# LANGUAGE CPP #-}
module Cpp where

cppGap :: Int
#if 0
this is dead code
#endif
cppGap = 1

data CppT
  = CppA
#if 0
  | CppB Int
#endif
  | CppC
EOF2

put Splice <<'EOF2'
{-# LANGUAGE TemplateHaskell #-}
module Splice where

spliceF :: Int
spliceF = 1

makeLenses ''Int
EOF2

put Broken <<'EOF2'
module Broken where

brokenF :: Int
brokenF = 1
EOF2

put TextOnly <<'EOF2'
{-# LANGUAGE NoSuchExtension #-}
module TextOnly where

textF :: Int
textF = 1
EOF2

put WasBroken <<'EOF2'
module WasBroken where

wasF :: Int
wasF = = 1
EOF2

# The same on both sides: it uses what changed.
put Callers <<'EOF2'
module Callers where

import Class (Shape (..))
import MoveFrom (movedF)
import Removed (removedT)
import Rename (oldName)
import Sig (sigF)

useSig :: Int -> Integer
useSig n = sigF n

useRemoved :: Char
useRemoved = removedT

useRenamed :: [Int]
useRenamed = oldName [1, 2]

useMoved :: [Int]
useMoved = movedF [3]

useArea :: Shape a => a -> Int
useArea = area
EOF2

cat > "$f/Fast.hs" <<'EOF2'
{-# LANGUAGE CPP #-}
module Fast where

fast :: Int
#ifdef FAST
fast = 1
#else
fast = 2
#endif
EOF2

printf 'module Same where\n\nsame :: Int\nsame = 1\n' > "$f/Same.hs"
printf '# sem\n\nA package.\n' > "$d/README.md"
printf 'old notes\n' > "$d/old.txt"
g -C "$d" add -A
commit_at "$d" 0 -m base

# ---- head ----

sem_cabal "Sig Body Docs Fmt Added Removed New MoveFrom MoveTo Rename SigDocs
    BodyDocs DerivAdd DerivDel Strategy Standalone Alpha InstCtx Bundle Class
    Cpp Splice Broken TextOnly WasBroken NewBroken Callers"
flags_cabal '
  cpp-options: -DFAST'

put Sig <<'EOF2'
module Sig where

sigF :: Int -> Integer
sigF x = fromIntegral x + 1
EOF2

put Body <<'EOF2'
module Body where

bodyF :: Int -> Int
bodyF x = x * 3
EOF2

put Docs <<'EOF2'
module Docs where

-- | New docs, a bit longer.
docsF :: Int
docsF = 3
EOF2

put Fmt <<'EOF2'
module Fmt where

fmtF :: Int
fmtF   =
  -- plain comment
  4
EOF2

put Added <<'EOF2'
module Added where

addedKeep :: Int
addedKeep = 1

addedF :: [String]
addedF = ["one", "two"]
EOF2

put Removed <<'EOF2'
module Removed where

removedKeep :: Int
removedKeep = 1
EOF2

put New <<'EOF2'
module New where

newF :: Bool
newF = True
EOF2

put MoveFrom <<'EOF2'
module MoveFrom where

stay :: Int
stay = 1
EOF2

put MoveTo <<'EOF2'
module MoveTo where

movedF :: [Int] -> [Int]
movedF xs = filter even (map (+ 1) xs) ++ [1, 2, 3]

movedSig :: Int -> Integer
movedSig n = fromIntegral (n * 3 + length (show n) - 1 + n `div` 2)
EOF2

put Rename <<'EOF2'
module Rename where

newName :: [Int] -> [Int]
newName xs = reverse (filter odd (map (* 2) xs)) ++ [4, 5, 6]

newBody :: [Int] -> Int
newBody ys = sum (map (+ 7) (filter even ys)) + length ys + 200 - 3
EOF2

put SigDocs <<'EOF2'
module SigDocs where

-- | New docs.
sdF :: Int -> Integer
sdF x = fromIntegral x
EOF2

put BodyDocs <<'EOF2'
module BodyDocs where

-- | New docs.
bdF :: Int -> Int
bdF x = x + 2
EOF2

put DerivAdd <<'EOF2'
module DerivAdd where

data DA = DA Int deriving (Show, Eq)
EOF2

put DerivDel <<'EOF2'
module DerivDel where

data DD = DD Int deriving Show
EOF2

put Strategy <<'EOF2'
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module Strategy where

newtype SN = SN Int
  deriving newtype (Eq)
EOF2

put Standalone <<'EOF2'
{-# LANGUAGE StandaloneDeriving #-}
module Standalone where

data TS = TS Int

deriving instance Eq TS

data TC = TC Bool
  deriving (Eq)
EOF2

put Alpha <<'EOF2'
module Alpha where

data Box a = Box a

instance Show b => Show (Box b) where
  show (Box x) = "Box " ++ show x
EOF2

put InstCtx <<'EOF2'
module InstCtx where

data Wrap a = Wrap a

instance (Show a, Eq a) => Show (Wrap a) where
  show (Wrap x) = "Wrap " ++ show x
EOF2

put Bundle <<'EOF2'
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
module Bundle where

data Kept = Kept Int

instance Show Kept where
  show (Kept n) = "Kept " ++ show n

instance Eq Kept where
  Kept a == Kept b = a == b

data Fresh = Fresh Int
  deriving (Show, Eq, Ord)

data Env = Env Int

data S = S Int

newtype App a = App (Env -> S -> (a, S))
  deriving (Functor, Applicative, Monad, MonadReader Env, MonadState S)
EOF2

put Class <<'EOF2'
module Class where

class Shape a where
  area :: a -> Integer
  perimeter :: a -> Int

class Show a => Named a where
  name :: a -> String
EOF2

put Cpp <<'EOF2'
{-# LANGUAGE CPP #-}
module Cpp where

cppGap :: Int
#if 0
this is other dead code
#endif
cppGap = 1

data CppT
  = CppA
#if 0
  | CppB Bool
#endif
  | CppC
EOF2

put Splice <<'EOF2'
{-# LANGUAGE TemplateHaskell #-}
module Splice where

spliceF :: Int
spliceF = 1

makePrisms ''Int
EOF2

put Broken <<'EOF2'
module Broken where

brokenF :: Int
brokenF = = 1
EOF2

put TextOnly <<'EOF2'
{-# LANGUAGE NoSuchExtension #-}
module TextOnly where

textF :: Int
textF = 2
EOF2

put WasBroken <<'EOF2'
module WasBroken where

wasF :: Int
wasF = 1
EOF2

put NewBroken <<'EOF2'
module NewBroken where

newBrokenF :: Int
newBrokenF = = 1
EOF2

rm "$s/Gone.hs"
printf '# sem\n\nA small package.\n' > "$d/README.md"
printf 'new notes\n' > "$d/notes.txt"
rm "$d/old.txt"
g -C "$d" add -A
commit_at "$d" 1 -m head
