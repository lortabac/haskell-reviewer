#!/bin/sh
# Runs the spike. Usage: ./run.sh cases | wire | pandoc | det
# Writes to $OUT (default: the scratch out dir) and $RENDER (renderings:
# AGPL/GPL code, never commit them). Each repo run has a timeout.
set -eu
cd "$(dirname "$0")"
: "${CABAL_DIR:?set CABAL_DIR}"
# Defaults: under the main repo's .worktrees/.build (found from git, so
# any checkout or worktree works). Set SCRATCH (or OUT, RENDER) and P to
# use other places.
MAIN=$(dirname "$(git rev-parse --path-format=absolute --git-common-dir)")
SCRATCH=${SCRATCH:-$MAIN/.worktrees/.build/t01-semdiff}
OUT=${OUT:-$SCRATCH/out}
RENDER=${RENDER:-$SCRATCH/render}
P=${P:-$MAIN/.worktrees/.build/t18a1/projects}
WIRE=3f7f621992b9d73057d090307e640c4132c1e740..7568f595e42ece6f0791682336014853a9dfcac4
PANDOC=381230ee36d8fa871c28f8982e22579f1a8f723b..e51c9c6054c8f4ec5c3209d5abe10939dfe2963e
for d in config state cache data; do mkdir -p "$SCRATCH/xdg/$d"; done
export XDG_CONFIG_HOME="$SCRATCH/xdg/config" XDG_STATE_HOME="$SCRATCH/xdg/state"
export XDG_CACHE_HOME="$SCRATCH/xdg/cache" XDG_DATA_HOME="$SCRATCH/xdg/data"
B=$(cabal list-bin -w ghc-9.14.1 semdiff)
RTS="+RTS -N -maxN8 -A64m -T -RTS"

repo() { # name root range out [flags]
  name=$1 root=$2 range=$3 out=$4; shift 4
  mkdir -p "$out"
  touch "$out/stamp"
  echo "uptime before: $(uptime)" > "$out/uptime.txt"
  timeout 3600 "$B" repo "$name" "$root" "$range" "$out" "$RENDER" "$@" $RTS
  echo "uptime after: $(uptime)" >> "$out/uptime.txt"
  # The project copy must be untouched.
  echo "files newer than the stamp in $root: $(find "$root" -newer "$out/stamp" | wc -l)" >> "$out/uptime.txt"
  cat "$out/uptime.txt"
}

case ${1:-} in
  cases) timeout 300 "$B" cases cases/expected.tsv cases/*.txt ;;
  wire) repo wire-server "$P/wire-server" "$WIRE" "$OUT/wire${2:-}" --affected "--picks=results/picks-wire.tsv" ;;
  pandoc) repo pandoc "$P/pandoc" "$PANDOC" "$OUT/pandoc${2:-}" "--picks=results/picks-pandoc.tsv" ;;
  det)
    repo wire-server "$P/wire-server" "$WIRE" "$OUT/wire-rev" --reverse
    repo pandoc "$P/pandoc" "$PANDOC" "$OUT/pandoc-rev" --reverse
    for f in entries.tsv others.tsv; do
      cmp "$OUT/wire1/$f" "$OUT/wire-rev/$f" && echo "wire $f: byte-equal"
      cmp "$OUT/pandoc1/$f" "$OUT/pandoc-rev/$f" && echo "pandoc $f: byte-equal"
    done
    ;;
  *) echo "usage: run.sh cases | wire N | pandoc N | det" >&2; exit 2 ;;
esac
