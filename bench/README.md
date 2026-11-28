# Responsiveness benchmark

This benchmark replays the same editing sessions with several Emacs LSP
clients and compares how long each key waits before Emacs has handled it.
It is the yardstick for vowls.el: vowls aims to keep every key fast while
returning the same results as Eglot and lsp-mode.

```sh
nix run .#bench -- session run --clients eglot eglot-booster-io lsp-mode lsp-mode-booster --rounds 5
nix run .#bench -- report create --input-dir bench/results/<run>
```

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
- **Main-thread stall**: the delay of a 10 ms repeating timer.
- **Operation results**: for go-to-definition and find-references, the
  time until the results are shown and how many there are. A client that
  times out or shows nothing is reported as "without results", not as
  fast.
- **Completion popups**: how many times corfu opened its popup and how
  long after the last key.

Every key record also checks that the key Emacs read
(`last-command-event`) is the key that was injected.

## Scenes

| Scene | What happens |
|---|---|
| `typing` | Type four blocks of statements inside a method (about 540 keys), pausing at `cx.no`, `window.fo` and `Ar` and accepting the completion with RET. |
| `navigation` | Go to a definition and back, list the references of a project function, move down 20 lines. |
| `type-during-references` | List the references of std's `HashMap::get` (280 results, about 26 s in rust-analyzer) and keep typing 40 keys without waiting. |
| `type-during-format` | Format a 3,093 line file and keep typing 38 keys without waiting. |
| `scroll` | Page through the same file with `C-v` and jump to both ends. |

## Clients

| Client | Setup |
|---|---|
| `eglot` | Eglot with its default settings. |
| `eglot-booster-io` | Eglot with the events buffer off and emacs-lsp-booster in I/O only mode, as eglot-booster recommends on Emacs 30 and later. |
| `control-async` | Positive control: Eglot with the events buffer off, where `M-?` sends the references request with `jsonrpc-async-request` and shows the results when they arrive. It shows that the harness tells a client that does not wait from one that does. |
| `lsp-mode` | lsp-mode byte-compiled with `LSP_USE_PLISTS=true`, as its performance guide recommends. |
| `lsp-mode-booster` | The same lsp-mode wrapped with emacs-lsp-booster as the booster README describes. |

Each client runs with its own defaults otherwise (Eglot enables semantic
tokens and inlay hints; lsp-mode enables lens and breadcrumb). The
versions and features of each client are recorded in the results.

Every session runs with two corfu settings: `default` (`corfu-auto` on,
the default delay and prefix) and `aggressive` (`corfu-auto-delay` 0,
`corfu-auto-prefix` 1).

## Fairness

- All clients run in the same Emacs, with the real `rust-mode`, on the same
  checkout of the target, with the same rust-analyzer.
- The client order rotates every round.
- The server is considered ready when the processes under Emacs stay
  idle (less than 0.25 s of CPU in each of three consecutive 5 s windows),
  and one completion is run before measuring.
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
