#!/bin/sh
# Heads in lines on /changes (D-418). Diff HEAD~1..HEAD. Package h.
#
#   Big     20-field record, f7's type changes. No docs change: no +.
#   Doc     the same with its doc changed: the + stays.
#   Shape   a constructor added (several constructors).
#   E       a GADT, one constructor's type changes.
#   Logger  a class, MINIMAL changes.
#   Wide    added, 30 fields: 12 lines, then "Show all".
#
# Usage: /bin/sh heads.sh DIR
. "$(dirname "$0")/lib.sh"
d=$1
repo_init "$d"
mkdir -p "$d/src"

cat > "$d/h.cabal" <<EOF
cabal-version: 3.0
name: h
version: 0.1

library
  exposed-modules: Heads
  hs-source-dirs: src
EOF

# fields N NAME T7: a record body, field 7 of type T7.
fields() {
  i=1
  while [ "$i" -le "$1" ]; do
    if [ "$i" -eq 1 ]; then sep='{'; else sep=','; fi
    if [ "$i" -eq 7 ]; then t=$3; else t=Int; fi
    printf '  %s %s%d :: %s\n' "$sep" "$2" "$i" "$t"
    i=$((i + 1))
  done
  printf '  }\n'
}

# side T7 DOC EXTRA
side() {
  {
    printf 'module Heads where\n\n'
    printf 'data Big = Big\n'
    fields 20 b "$1"
    printf '  deriving (Eq, Show)\n\n'
    printf -- '-- | %s\n' "$2"
    printf 'data Doc = Doc\n'
    fields 20 d "$1"
    printf '\n'
    if [ "$3" = head ]; then
      printf 'data Shape = Circle Int | Square Int | Tri Int Int Int\n\n'
      printf 'data E a where\n  I :: Int -> E Int\n  B :: Bool -> Int -> E Bool\n\n'
      printf 'class Monad m => Logger m where\n  {-# MINIMAL logMsg | logText #-}\n'
      printf '  logMsg :: String -> m ()\n  logMsg = logText\n'
      printf '  logText :: String -> m ()\n  logText = logMsg\n\n'
      printf 'data Wide = Wide\n'
      fields 30 w Int
    else
      printf 'data Shape = Circle Int | Square Int\n\n'
      printf 'data E a where\n  I :: Int -> E Int\n  B :: Bool -> E Bool\n\n'
      printf 'class Monad m => Logger m where\n  {-# MINIMAL logMsg #-}\n'
      printf '  logMsg :: String -> m ()\n'
    fi
  } > "$d/src/Heads.hs"
}

side Int "A record." base
g -C "$d" add -A
commit_at "$d" 0 -m base

side Bool "A record, changed." head
g -C "$d" add -A
commit_at "$d" 1 -m head
