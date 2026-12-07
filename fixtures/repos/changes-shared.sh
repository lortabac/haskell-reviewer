#!/bin/sh
# A file in two components (D-387): the Changes view merges what each
# component gives. Diff HEAD~1..HEAD. Package p: a library and a
# test-suite that both list A, M and P (N and Q on head).
#
#   A.Foo      renamed to Bar; its Eq instance follows the rename
#   A          two instances share the key inst:C:T (C1.C and C2.C);
#              C2's changed: a shared-keys notice
#   M          moved to N, same text: a module-moved notice
#   P.Qux      moved to Q and renamed to Quux (P is gone); its Eq
#              instance follows it across modules
#
# Each comes once, listing both components' modules.
#
# Usage: /bin/sh changes-shared.sh DIR
. "$(dirname "$0")/lib.sh"
d=$1
repo_init "$d"
mkdir -p "$d/src" "$d/test"

cabal() {
  cat > "$d/p.cabal" <<EOF
cabal-version: 3.0
name: p
version: 0.1

library
  exposed-modules: A C1 C2 $1 $2
  hs-source-dirs: src

test-suite t
  type: exitcode-stdio-1.0
  main-is: Main.hs
  other-modules: A $1 $2
  hs-source-dirs: src test
EOF
}

side() {
  cat > "$d/src/A.hs" <<EOF
module A where

import qualified C1
import qualified C2

data $1 = $1 Int Int Bool deriving Show

instance Eq $1 where
  $1 a _ _ == $1 b _ _ = a == b

data T = T

instance C1.C T where
  c _ = 1

instance C2.C T where
  c _ = $2
EOF
}

printf 'module C1 (C (..)) where\n\nclass C a where\n  c :: a -> Int\n' > "$d/src/C1.hs"
printf 'module C2 (C (..)) where\n\nclass C a where\n  c :: a -> Int\n' > "$d/src/C2.hs"
printf 'module Main (main) where\n\nmain :: IO ()\nmain = pure ()\n' > "$d/test/Main.hs"

qux() {
  cat > "$d/src/$1.hs" <<EOF
module $1 where

data $2 = $2 Int Int Bool deriving Show

instance Eq $2 where
  $2 a _ _ == $2 b _ _ = a == b
EOF
}

cabal M P
side Foo 2
printf 'module M (m) where\n\nm :: Int\nm = 1\n' > "$d/src/M.hs"
qux P Qux
g -C "$d" add -A
commit_at "$d" 0 -m base

cabal N Q
side Bar 3
rm "$d/src/M.hs" "$d/src/P.hs"
qux Q Quux
printf 'module N (m) where\n\nm :: Int\nm = 1\n' > "$d/src/N.hs"
g -C "$d" add -A
commit_at "$d" 1 -m head
