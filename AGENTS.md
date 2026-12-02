# AGENTS.md

`vowls.el` is an Emacs Lisp package: Non-blocking LSP client for many servers per buffer.

## Layout

- `vowls.el`: the package.
- `test/vowls-tests.el`: tests written with cort. The test file does not provide a feature, as MELPA requires.
- `test/vowls-touchstone.el`: batch driver for the Touchstone strict server.
- `Keg`: package recipe and development dependencies for keg.
- `Makefile`: the build, lint, test, and check targets.
- `flake.nix`: the development shell (Emacs, GNU Make, keg), `nix run` (Emacs with the package loaded), and `nix fmt`.
- `.github/workflows/ci.yml`: runs `make check` on the Emacs matrix and `make check-protocol` in the Nix development shell.

## Design

The design is the spec `specs/ghq-github-com-conao3-vowls-el/001-nonblocking-multi-server-lsp-client.md` in conao3/agents-share. vowls is a client that competes with Eglot and lsp-mode: every request to a server is asynchronous and returns a vow (conao3/vow.el), so no command waits for a server on the main thread, and a buffer can use several servers at once.

## Benchmark

`bench/` replays editing sessions in a graphical Emacs and compares key latency and results with Eglot and lsp-mode. See `bench/README.md`.

```sh
nix run .#bench -- session run --clients eglot lsp-mode --rounds 5
nix run .#bench -- report create --input-dir bench/results/<run>
```

- Without `DISPLAY` the runner starts Xvfb; never pass the display of a desktop someone is using.
- A run of all clients takes several hours; split it with `--first-round` and `--rounds`.
- Commit the results directory of a run that the README cites.

## Verification

Run the checks inside the development shell:

```sh
nix develop --command make check
nix develop --command make check-protocol
```

`make check` runs `keg lint` and the cort tests. `make check-protocol` runs
the Touchstone strict server with and without undeclared request probes and
writes the session records and JSON reports to `test-out/`. The probe
omits three client capabilities during initialization and checks that
vowls still answers the corresponding server requests.

## Conventions

- Prefix every symbol with `vowls-`.
- Keep the lower bound of `Package-Requires` in the CI matrix. The lower bound is the latest stable Emacs release at the time the package is created.
- When a workflow or a `uses:` line changes, run `gh actions-lock` and commit `.github/workflows/actions.lock` together with the workflow.
