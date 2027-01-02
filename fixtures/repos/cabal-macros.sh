#!/bin/sh
# Head bumps p from 0.1 to 0.2; q depends on p (D-431). Only the modules
# whose CPP asks for p's version have other settings. Diff HEAD~1..HEAD.
#
#   p: Plain   no CPP              same
#   p: Own     VERSION_p           settings
#   q: Dep     VERSION_p           settings
#   q: Other   VERSION_q           same
#
# Usage: /bin/sh cabal-macros.sh DIR [sha1|sha256]
. "$(dirname "$0")/lib.sh"
d=$1
repo_init "$d" "${2:-sha1}"
mkdir -p "$d/p/src" "$d/q/src"

# cabal NAME VERSION MODULES DEPENDS
cabal() {
  cat > "$d/$1/$1.cabal" <<CABAL
cabal-version: 3.0
name:          $1
version:       $2

library
  exposed-modules:  $3
  hs-source-dirs:   src
  build-depends:    $4
  default-language: Haskell2010
CABAL
}

# uses PKG MODULE NAME
uses() {
  cat > "$d/$1/src/$2.hs" <<HS
{-# LANGUAGE CPP #-}
module $2 where

v :: String
v = VERSION_$3
HS
}

printf 'packages: p q\n' > "$d/cabal.project"

cat > "$d/p/src/Plain.hs" <<'HS'
module Plain where

x :: Int
x = 1
HS

uses p Own p
uses q Dep p
uses q Other q

cabal p 0.1 'Own Plain' base
cabal q 1.0 'Dep Other' 'base, p'
g -C "$d" add -A
commit_at "$d" 0 -m base

cabal p 0.2 'Own Plain' base
g -C "$d" add -A
commit_at "$d" 1 -m head
