# semantic-diff (M4 spike, T01)

Throwaway. Tries the semantic diff rules (G1-G8, G17 of the M4 goal)
on real changes and measures their cost: classification, the line rule
vs extent text (G2), the rename pass, and one batched Affected scan. Not
in the main build, not in CI. Results: `results/summary.txt`. Decisions:
D-379 (keys), D-380 (rules). SPEC draft: `results/spec-draft.txt`.

## Build

Own `cabal.project` (imports the root freeze). One GHC:

    cd spikes/semantic-diff
    export CABAL_DIR=<main repo>/.cabal-home
    cabal build -w ghc-9.14.1 semdiff

`CABAL_DIR` is the main repo's `.cabal-home` (absolute), also in a
worktree.

## Run

    ./run.sh cases        # cases/*.txt against cases/expected.tsv: PASS/FAIL
    ./run.sh pandoc N     # $OUT/pandocN
    ./run.sh wire N       # $OUT/wireN, with Affected and the findReferences baseline
    ./run.sh det          # reversed module order; needs wire1 and pandoc1

`P` is the projects dir (default `<main repo>/.worktrees/.build/t18a1/projects`,
read only). `OUT` and `RENDER` default to `out/` and `render/` in
`<main repo>/.worktrees/.build/t01-semdiff/` (`SCRATCH`). The main repo
is found with `git rev-parse --git-common-dir`, so any worktree works.
`det` compares `entries.tsv` and `others.tsv`.
Each repo run writes `entries.tsv`, `others.tsv`, `summary.txt`,
`linerule-offdiag.tsv`, `renames-<t>.tsv`, `samples.tsv`, `affected-*.tsv`
and `uptime.txt` (with a check that no project file changed). Renderings
(HTML and text: picked entries, samples, flagged entries) go to `RENDER`:
they hold AGPL/GPL code, never commit them. `--picks=FILE` lists
`module<TAB>decl` entries (or a module alone, for its Other block) to
render; `run.sh` uses `results/picks-*.tsv` (ids only). A missing picks
file renders nothing and the run goes on.

## How it works

Loads both sides with the product's code (listing, project, module
index, changed modules, the parse workers over whole sides), cuts each
changed module into units (top-level decls, class methods, instances,
family instances; the class minus its methods) with their token streams,
then matches by key, moves, and the similarity pass. Times are min and
median of 3 runs in one process.

## Cases

One file per case, `== base A.hs` / `== head A.hs` sections: not `.hs`
files, so ormolu leaves the whitespace cases alone.
`cases/expected.tsv`: `case decl class flags`; class `none` means no
entry; `other:<area>` is an Other changes line.
