#!/bin/sh
# A file in two components, and the test-suite drops it (D-387): the
# test-suite's module is gone on head, so its declarations are really
# removed there. Diff HEAD~1..HEAD.
#
#   A.f   body changed (library); removed from the test-suite
#   A.g   unchanged; removed from the test-suite
#
# Usage: /bin/sh changes-drop.sh DIR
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
  exposed-modules: A
  hs-source-dirs: src

test-suite t
  type: exitcode-stdio-1.0
  main-is: Main.hs
  other-modules: $1
  hs-source-dirs: src test
EOF
}

printf 'module Main (main) where\n\nmain :: IO ()\nmain = pure ()\n' > "$d/test/Main.hs"
cabal A
printf 'module A where\n\nf :: Int\nf = 1\n\ng :: Int\ng = 2\n' > "$d/src/A.hs"
g -C "$d" add -A
commit_at "$d" 0 -m base

cabal ""
printf 'module A where\n\nf :: Int\nf = 3\n\ng :: Int\ng = 2\n' > "$d/src/A.hs"
g -C "$d" add -A
commit_at "$d" 1 -m head
