# AGENTS.md

`vowls.el` is an Emacs Lisp package: a non-blocking LSP client that attaches multiple language servers to a single buffer.

## Layout

- `vowls.el`: entry point, `vowls-mode`, `vowls-ensure`, server lookup, automatic reconnection, and the `vowls-status` viewer.
- `vowls-server.el`: JSON-RPC server connection lifecycle, initialization and its timeout, log buffer retention, configuration, and `vow`-based async requests.
- `vowls-document.el`: document synchronization, UTF-8/16/32 position conversion, versioned change log, and late edit mapping.
- `vowls-route.el`: capability table (`vowls-feature-capabilities`) and priority-based multi-server routing.
- `vowls-diagnostics.el`: per-server Flymake backends for push (`publishDiagnostics`) and pull (`textDocument/diagnostic`) diagnostics.
- `vowls-completion.el`: non-blocking `completion-at-point`, local fuzzy filtering, `completionItem/resolve` prefetching, and Corfu refresh.
- `vowls-xref.el`: `xref` backend, non-blocking reference streaming (`vowls-find-references`), type/implementation/declaration navigation, and workspace symbols.
- `vowls-edit.el`: `WorkspaceEdit` application, rename, code actions, and buffer/range/on-type/on-save formatting.
- `vowls-display.el`: asynchronous ElDoc hover and signature help, document highlights, semantic tokens (full and delta), inlay hints, `imenu`, and file watches.
- `vowls-inspector.el`: ring-buffered JSON-RPC traffic recorder (`vowls-inspector-record-mode`) and interactive viewer (`vowls-inspector`).
- `vowls-remote.el`: asynchronous TRAMP process spawning, input queued until a remote tty is ready, persistent remote line reader, and remote directory watching without blocking TRAMP round-trips.
- `test/fake-server.py`: configurable Python mock language server used by the unit test suite.
- `test/vowls-tests.el`: unit, regression, TRAMP (`vowlsdirect` / `vowlstty`), and property-based tests written with `cort` (does not `provide` a feature, as MELPA requires).
- `test/vowls-integration.el`: integration tests running real `ruff` and `ty` servers simultaneously on a Python buffer.
- `test/vowls-touchstone.el`: batch client driver for `lsp-touchstone` protocol conformance checks.
- `Keg`: package recipe and development dependencies for `keg`.
- `Makefile`: `build`, `lint`, `version-check`, `test`, `check`, `integration`, and `check-protocol` targets.
- `flake.nix`: Nix package build, `checks.default`, development shell (`emacs`, `keg`, `elsmith`, `lsp-touchstone`, `ruff`, `ty`), `nix run`, and `.#bench`.
- `.github/workflows/ci.yml`: runs `make check` across the Emacs matrix and `make version-check check-protocol integration` plus `nix flake check` in the Nix job.
- `.github/workflows/release.yml`: bumps `VERSION_FILES`, verifies CI and `make check`, tags the release, and publishes the GitHub Release.

## Design

The architecture follows `specs/ghq-github-com-conao3-vowls-el/001-nonblocking-multi-server-lsp-client.md` in `conao3/agents-share`. Every server request is asynchronous and returns a `vow` (`conao3/vow.el`), so no operation blocks the Emacs main thread while waiting on I/O, and multiple servers can cooperate in the same buffer.

## Benchmark

`bench/` replays editing sessions in a graphical Emacs and compares key latency and output fidelity against Eglot and `lsp-mode`. See `bench/README.md`.

```sh
nix run .#bench -- target prepare
nix run .#bench -- session run --clients eglot lsp-mode --rounds 3 --time-budget 1800 --output-dir bench/results/<baseline>
nix run .#bench -- session run --clients vowls --rounds 5 --time-budget 1800 --output-dir bench/results/<run>
nix run .#bench -- report create --input-dir bench/results/<run> --baseline-dir bench/results/<baseline>
```

- Run `target prepare` once beforehand so `rust-analyzer` finishes compiling build scripts and procedural macros in the cached target repository.
- Without `DISPLAY`, the runner starts its own Xvfb and window manager; never pass an active user desktop `DISPLAY` (unset `DISPLAY` with `env -u DISPLAY` when needed).
- `--time-budget` caps total wall-clock seconds per invocation (default 1800s = 30 minutes); incomplete rounds stopped by the budget are excluded from aggregation. Split long multi-client runs with `--clients`, `--first-round`, and `--rounds`.
- Commit the results directory of any benchmark run cited by `README.org`.

## Verification

Run the verification targets inside the Nix development shell:

```sh
nix develop --command make check
nix develop --command make version-check
nix develop --command make integration
nix develop --command make check-protocol
```

- `make check` runs `make lint` (`keg build`, `package-lint`, `byte-compile`, `checkdoc`, strict byte-compilation of `test/*.el`, and syntax checks on `bench/`) followed by `make test` (`cort` unit and PBT tests).
- `make version-check` runs `elsmith` against every package source file to verify compatibility with the `Package-Requires` minimum Emacs version.
- `make integration` verifies real multi-server attachment with `ruff` and `ty`.
- `make check-protocol` runs `lsp-touchstone` in both strict and `--probe-undeclared-requests` modes and writes session records and JSON reports to `test-out/`, failing on any unexpected client or counterpart finding.

## Conventions

- Prefix every package symbol with `vowls-` (or `vowls--` for internal symbols).
- Send input to processes from `vowls--make-process` with `vowls--process-send`, because a remote tty may not be ready yet.
- Run LSP notifications through `vowls-server-notification-functions` and events of vowls itself through `vowls--server-event-functions`.
- Keep the lower bound of `Package-Requires` in the CI matrix. The lower bound is the latest stable Emacs release when the package was created (`31.1`).
- When a workflow or any `uses:` line changes, run `gh actions-lock` and commit `.github/workflows/actions.lock` together with the workflow.
