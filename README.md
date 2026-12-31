# haskell-reviewer

Read a Haskell project, or review a change to it, in the browser.

- Hackage-like docs for every module, private declarations included.
- Source view with links to definitions, find references and search.
- Diff view for a branch, a commit range or the working tree.
- Read-only: it never builds, runs or changes the project. Only parsing,
  so it works on code that doesn't compile.

Work in progress: milestones M0–M3 are done. See [SPEC.md](SPEC.md) for
the full design and [ROADMAP.md](ROADMAP.md) for the plan.

## Install

Needs GHC (9.10, 9.12 or 9.14) and `cabal`. Works on Linux. macOS is
best-effort: it should work, but CI doesn't test it.

```sh
git clone https://github.com/lortabac/haskell-reviewer
cd haskell-reviewer
make install
```

This puts the binary in `~/.local/bin` (change it with `PREFIX` or
`BINDIR`) and the highlighting rules in `~/.config/haskell-reviewer/highlight`.

## Run

```sh
haskell-reviewer [ROOT] [--diff REVSPEC | --branch NAME]
```

`ROOT` is the project directory (default: `.`), normally with a
`cabal.project` or `*.cabal` files. Stack and Hpack are not supported.

| Command | Shows |
|---------|-------|
| `haskell-reviewer` | the working tree |
| `haskell-reviewer --branch feature` | `feature` against the default branch, like a PR |
| `haskell-reviewer --diff main..feature` | two commits |
| `haskell-reviewer --diff main...feature` | `feature` against its merge base with `main` |
| `haskell-reviewer --diff HEAD` | the working tree against a commit |

Diff mode needs `git`. Nothing is checked out: files are read from git
objects.

The tool starts a local server on `127.0.0.1`, prints the URL on stderr
and opens the browser. It stops on Ctrl-C, or after 5 minutes with no
open tab. See `haskell-reviewer --help` for the other flags (`--port`,
`--no-open`, `--idle-exit`, `--ghc`, …).

## Use

- **Sidebar**: the module tree. In diff mode, changed modules are marked
  and "changed only" hides the rest.
- **Views**: Docs, Source and (in diff mode) Changes and Diff, switched
  in the header or with `1` `2` `3` `4`.
- **Search**: `/` finds modules, declarations and files; `"text"` in
  double quotes searches file contents.
- **Sides**: in diff mode, `b` shows the same place on the other side
  (base / head).
- **Keys**: `?` lists all the shortcuts.

## Development

```sh
make build   # everything
make test    # Haskell tests
make web     # rebuild the frontend bundle (needs Node)
make e2e     # browser tests
```

## License

GPL-2.0-only. See [LICENSE](LICENSE).
