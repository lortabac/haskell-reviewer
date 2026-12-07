#!/bin/sh
# The Changes view (D-386): one commit with each kind of change, for
# api/changes. Diff HEAD~1..HEAD. Package p: a library of A, B, C (D on
# head) and a test-suite that has A too, so A is in two components: its
# entries are merged, each listing both modules (D-387).
#
#   A.f        signature changed (Int -> Integer)
#   A.g        body changed
#   A.h        docs changed
#   A.k        formatting only
#   A.m        moved to B, same text (A is in two components, so it
#              is removed twice: the similarity pass pairs the
#              library's copy, the test-suite's joins it, D-387)
#   A.oldName  renamed to newName, same body
#   A.T        deriving Show -> (Show, Eq): an Eq instance added
#   A          export list changed
#   C          removed; D added (not alike: no rename)
#   p.cabal, README.md  edited: file lines
#
# Usage: /bin/sh changes.sh DIR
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
  exposed-modules: $1
  hs-source-dirs: src

test-suite t
  type: exitcode-stdio-1.0
  main-is: Main.hs
  other-modules: A
  hs-source-dirs: src test
EOF
}

cabal "A B C"
printf '# p\n\nA package.\n' > "$d/README.md"
cat > "$d/src/A.hs" <<'EOF'
module A (T (..), f, g, h, k, m, oldName) where

data T = T Int deriving Show

f :: Int -> Int
f x = x + 1

g :: Int -> Int
g x = x * 2

-- | Docs for h.
h :: Int
h = 3

k :: Int
k = 4

m :: Int
m = 5

oldName :: [Int] -> [Int]
oldName xs = filter even (map (+ 1) xs) ++ [1, 2, 3]
EOF
printf 'module B (b) where\n\nb :: Int\nb = 1\n' > "$d/src/B.hs"
printf 'module C (c) where\n\nc :: Int\nc = 1\n' > "$d/src/C.hs"
printf 'module Main (main) where\n\nimport A (f)\n\nmain :: IO ()\nmain = print (f 1)\n' \
  > "$d/test/Main.hs"
g -C "$d" add -A
commit_at "$d" 0 -m base

cabal "A B D"
printf '# p\n\nA small package.\n' > "$d/README.md"
cat > "$d/src/A.hs" <<'EOF'
module A (T (..), f, g, h, k, newName) where

data T = T Int deriving (Show, Eq)

f :: Int -> Integer
f x = fromIntegral x + 1

g :: Int -> Int
g x = x * 3

-- | Better docs for h.
h :: Int
h = 3

k :: Int
k   =   4

newName :: [Int] -> [Int]
newName xs = filter even (map (+ 1) xs) ++ [1, 2, 3]
EOF
printf 'module B (b, m) where\n\nb :: Int\nb = 1\n\nm :: Int\nm = 5\n' > "$d/src/B.hs"
rm "$d/src/C.hs"
printf 'module D (d) where\n\nd :: [String]\nd = words "a list of words"\n' > "$d/src/D.hs"
g -C "$d" add -A
commit_at "$d" 1 -m head
