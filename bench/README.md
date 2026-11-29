# Responsiveness benchmark

This benchmark replays the same editing sessions with several Emacs LSP
clients and compares how long each key waits before Emacs has handled it.
It is the yardstick for vowls.el: vowls aims to keep every key fast while
returning the same results as Eglot and lsp-mode.

```sh
nix run .#bench -- target prepare  # once per machine
nix run .#bench -- session run
nix run .#bench -- report create --input-dir bench/results/<run> --baseline-dir bench/results/<baseline>
```

A run takes at most 30 minutes (`--time-budget 1800`): by default five
rounds of `vowls`.  The other clients do not change with vowls, so they
are measured once and kept as a baseline.  Run them with `--clients none
eglot lsp-mode` (with `--rounds` and `--first-round` to split them into
runs of 30 minutes in the same output directory) when the harness, the
target, nixpkgs or the machine changes.  `report create --baseline-dir`
adds the clients of the baseline to the report; it refuses a baseline
measured under other conditions (CPU, Emacs, nixpkgs, target, harness
files) or with other client files.  When the budget ends inside a round, `report create`
leaves that round out.  Building the Emacs of the flake and the proc
macros of the target the first time is not counted.

`session run` prints one JSON line per session and writes
`records.jsonl` and `environment.json` into the output directory (default
`bench/results/<UTC time>`). `report create` writes `report.md` and charts
next to them.

## What is measured

A graphical Emacs (`emacs -Q`) replays scripted sessions on
[conao3/rust-t3code-gpui](https://github.com/conao3/rust-t3code-gpui), a
60,000 line Rust workspace that uses GPUI, at a pinned commit, with
rust-analyzer from that commit's flake.

Keys are injected one at a time at scheduled times by timers inside Emacs
and run through the real command loop.

- **Key latency**: from the scheduled time of a key until its command has
  finished and the frame is redisplayed. When Emacs is busy, the timer
  that injects the key fires late, and that delay counts too.
  In the scenes that type during a slow request, the report counts the
  keys from the command that starts the request, not the moves before it.
- **Main-thread stall**: the delay of a 10 ms repeating timer.  Each
  stall over 50 ms is recorded with its time in the scene and the
  command that ran last.
- **Garbage collection**: the number of collections and their time in
  each scene.
- **Operation results**: for go-to-definition and find-references, the
  time until the results are shown and how many there are. A client that
  times out or shows nothing is reported as "without results", not as
  fast.
- **Completion popups**: how many times corfu opened its popup, how
  long after the last key, and the line it opened on.
- **Formatting**: the formatting scene inserts one unformatted line at
  the top first, and records whether it was formatted.

Every key record also checks that the key Emacs read
(`last-command-event`) is the key that was injected.

## Scenes

| Scene | What happens |
|---|---|
| `typing` | Type two blocks of statements inside a method (about 270 keys), pausing at `cx.no`, `window.fo` and `Ar` and accepting the completion with RET. |
| `navigation` | Go to a definition and back, list the references of a project function, move down 20 lines. |
| `type-during-references` | List the references of std's `HashMap::get` (280 results, about 26 s in rust-analyzer) and keep typing 40 keys without waiting. |
| `type-during-format` | Format a 3,093 line file and keep typing 38 keys without waiting. |
| `scroll` | Page through the same file with `C-v` and jump to both ends. |

## Clients

| Client | Setup |
|---|---|
| `none` | No language server: rust-mode and corfu only.  Its latencies are the floor of what the editor costs on the machine. |
| `eglot` | Eglot with its default settings. |
| `eglot-booster-io` | Eglot with the events buffer off and emacs-lsp-booster in I/O only mode, as eglot-booster recommends on Emacs 30 and later. |
| `control-async` | Positive control: Eglot with the events buffer off, where `M-?` sends the references request with `jsonrpc-async-request` and shows the results when they arrive. It shows that the harness tells a client that does not wait from one that does. |
| `lsp-mode` | lsp-mode byte-compiled with `LSP_USE_PLISTS=true`, as its performance guide recommends. |
| `lsp-mode-booster` | The same lsp-mode wrapped with emacs-lsp-booster as the booster README describes. |
| `vowls` | vowls with its default settings, using rust-analyzer from `eglot-server-programs`.  When the bench directory is inside a checkout, the checkout is loaded (byte-compile it with `make build`); otherwise the package of the flake. |

Each client runs with its own defaults otherwise (Eglot and vowls
enable semantic tokens and inlay hints; lsp-mode enables lens and
breadcrumb).  The versions and features of each client, and the commit
of vowls.el, are recorded in the results.

One session of a client, with one Emacs and one server, replays every
scene.  The typing scene runs with two corfu settings: `default`
(`corfu-auto` on, the default delay and prefix) and `aggressive`
(`corfu-auto-delay` 0, `corfu-auto-prefix` 1).  The other scenes run once,
with `default` in odd rounds and `aggressive` in even rounds.  The text of
the first file is put back after each scene.  The references scene is
last, because a server may go on searching after its client gave up.

## Fairness

- All clients run in the same Emacs, with the real `rust-mode`, on the same
  checkout of the target, with the same rust-analyzer.
- The client order rotates every round.
- rust-analyzer uses one cargo, the one of the development shell.  A
  session whose server is not ready after 240 s ends with a failure, and
  its round is left out.
- The server is considered ready when the processes under Emacs stay
  idle (less than 0.05 s of CPU in each of five consecutive 1 s windows,
  after at least 15 s), and one completion is run before measuring.
- Before each scene, the runner waits until the processes under Emacs
  are idle again (three consecutive 0.5 s windows, at most 30 s).  The
  stall timer starts after this wait.
- The load average at the start and the end of each session is in the
  report.  Run on a machine that does nothing else.
- The references window is displayed without being selected, so the keys
  typed while waiting go to the source buffer for every client.

## Display and key input

Without `DISPLAY`, the runner starts Xvfb and openbox. Pass `--display`
to use another X display.

`--key-input xdotool` types the keys as X key events with xdotool instead
of `unread-command-events`, to check that both ways of injecting keys
behave the same (see the latest results).

On Xvfb with Eglot and the `default` corfu profile, both ways gave the
same popups (8), the same wait while the std references were pending
(26 to 28 s) and the same tail while formatting (p99 0.6 s). The
xdotool medians were 10 to 15 ms higher, the cost of spawning xdotool
for each key, so the runs use `unread-command-events`.

## Finding causes

- `VOWLS_BENCH_PROFILE=<dir>` writes a CPU profile of each scene to
  `<dir>/<client>-<corfu>-<round>-<scene>.txt`: the hot functions with
  their callers, then the call tree.  With
  `VOWLS_BENCH_PROFILE_MODE=mem` it profiles allocations instead.
- `VOWLS_BENCH_TRACE_WAITS=1` records every call of
  `process-send-string`, `accept-process-output`, `sit-for` and
  `sleep-for` that takes over 10 ms, with its callers.  A key that is
  slow while the stall timer keeps running waits in one of these, for
  example a write to a server whose input pipe is full.
- `VOWLS_BENCH_DIR=$PWD/bench` runs the harness of the checkout instead
  of the copy in the flake.
