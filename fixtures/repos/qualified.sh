#!/bin/sh
# Instance keys keep the module (D-407): two classes of one name on one
# type. Diff HEAD~1..HEAD. Package q.
#
#   A   instance C1.C T and instance C2.C T: keys inst:C1.C:T and
#       inst:C2.C:T. Only C2's body changes: one entry, no notice.
#
# Usage: /bin/sh qualified.sh DIR
. "$(dirname "$0")/lib.sh"
d=$1
repo_init "$d"
mkdir -p "$d/src"

cat > "$d/q.cabal" <<EOF
cabal-version: 3.0
name: q
version: 0.1

library
  exposed-modules: A C1 C2
  hs-source-dirs: src
EOF

printf 'module C1 (C (..)) where\n\nclass C a where\n  c :: a -> Int\n' > "$d/src/C1.hs"
printf 'module C2 (C (..)) where\n\nclass C a where\n  c :: a -> Int\n' > "$d/src/C2.hs"

side() {
  cat > "$d/src/A.hs" <<EOF
module A where

import qualified C1
import qualified C2

data T = T

instance C1.C T where
  c _ = 1

instance C2.C T where
  c _ = $1
EOF
}

side 2
g -C "$d" add -A
commit_at "$d" 0 -m base

side 3
g -C "$d" add -A
commit_at "$d" 1 -m head
