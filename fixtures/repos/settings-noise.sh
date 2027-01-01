#!/bin/sh
# Head drops a package from build-depends (D-430). Only the modules
# whose CPP asks for it have other settings. Head also reorders
# build-depends. Diff HEAD~1..HEAD.
#
#   Plain       no CPP                                 same
#   OtherCpp    #ifdef MIN_VERSION_base                same
#   Mentions    the name in a comment, CPP off         same
#   Uses        #ifdef MIN_VERSION_containers, a decl  settings
#   Pasted      the name made by a macro               settings
#   UsesImport  only an import differs                 settings
#   Edited      text edited, no CPP                    modified
#   EditedCpp   text edited, and it uses the package   modified, settings
#   HeadUses    only head's text uses it               modified, settings
#   BaseUses    only base's text uses it               modified, settings
#   Binary      a NUL in it: never parsed              same
#
# Usage: /bin/sh settings-noise.sh DIR [sha1|sha256]
. "$(dirname "$0")/lib.sh"
d=$1
repo_init "$d" "${2:-sha1}"
mkdir -p "$d/src"

# cabal DEPENDS
cabal() {
  cat > "$d/p.cabal" <<CABAL
cabal-version: 3.0
name:          p
version:       0.1

library
  exposed-modules:
    BaseUses Binary Edited EditedCpp HeadUses Mentions OtherCpp Pasted
    Plain Uses UsesImport
  hs-source-dirs:   src
  build-depends:    $1
  default-language: Haskell2010
CABAL
}

# uses NAME
uses() {
  cat > "$d/src/$1.hs" <<HS
{-# LANGUAGE CPP #-}
module $1 where

#ifdef MIN_VERSION_containers
d :: Int
d = 1
#endif
HS
}

# uses_not NAME
uses_not() {
  printf 'module %s where\n\nd :: Int\nd = 1\n' "$1" > "$d/src/$1.hs"
}

# edited N
edited() {
  printf 'module Edited where\n\ne :: Int\ne = %s\n' "$1" > "$d/src/Edited.hs"
  cat > "$d/src/EditedCpp.hs" <<HS
{-# LANGUAGE CPP #-}
module EditedCpp where

c :: Int
c = $1

#ifdef MIN_VERSION_containers
withContainers :: Int
withContainers = 1
#endif
HS
}

printf 'module Binary where\n\000\n' > "$d/src/Binary.hs"

cat > "$d/src/Plain.hs" <<'HS'
module Plain where

p :: Int
p = 1
HS

cat > "$d/src/OtherCpp.hs" <<'HS'
{-# LANGUAGE CPP #-}
module OtherCpp where

#ifdef MIN_VERSION_base
o :: Int
o = 1
#endif
HS

cat > "$d/src/Mentions.hs" <<'HS'
module Mentions where

-- MIN_VERSION_containers
m :: Int
m = 1
HS

cat > "$d/src/Uses.hs" <<'HS'
{-# LANGUAGE CPP #-}
module Uses where

#ifdef MIN_VERSION_containers
u :: Int
u = 1
#else
u :: Int
u = 2
#endif
HS

cat > "$d/src/Pasted.hs" <<'HS'
{-# LANGUAGE CPP #-}
module Pasted where

#define HAS(p) defined(MIN_VERSION_/**/p)

#if HAS(containers)
pasted :: Int
pasted = 1
#endif
HS

cat > "$d/src/UsesImport.hs" <<'HS'
{-# LANGUAGE CPP #-}
module UsesImport where

#ifdef MIN_VERSION_containers
import Data.Map ()
#endif

i :: Int
i = 1
HS

cabal "base, containers, text"
edited 1
uses BaseUses
uses_not HeadUses
g -C "$d" add -A
commit_at "$d" 0 -m base

cabal "text, base"
edited 2
uses_not BaseUses
uses HeadUses
g -C "$d" add -A
commit_at "$d" 1 -m head
