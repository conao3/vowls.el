# AGENTS.md

`vowls.el` is an Emacs Lisp package: Non-blocking LSP client for many servers per buffer.

## Layout

- `vowls.el`: the package.
- `test/vowls-tests.el`: tests written with cort. The test file does not provide a feature, as MELPA requires.
- `Keg`: package recipe and development dependencies for keg.
- `Makefile`: the build, lint, test, and check targets.
- `flake.nix`: the development shell (Emacs, GNU Make, keg), `nix run` (Emacs with the package loaded), and `nix fmt`.
- `.github/workflows/ci.yml`: runs `make check` on every Emacs version in the matrix.

## Verification

Run the checks inside the development shell:

```sh
nix develop --command make check
```

`make check` runs `keg lint` and the cort tests. CI runs the same target.

## Conventions

- Prefix every symbol with `vowls-`.
- Keep the lower bound of `Package-Requires` in the CI matrix. The lower bound is the latest stable Emacs release at the time the package is created.
- When a workflow or a `uses:` line changes, run `gh actions-lock` and commit `.github/workflows/actions.lock` together with the workflow.
