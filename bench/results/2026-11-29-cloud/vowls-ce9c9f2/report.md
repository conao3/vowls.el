# Benchmark report

Emacs 31.1, Intel(R) Xeon(R) Processor @ 2.10GHz (4 threads), target https://github.com/conao3/rust-t3code-gpui at `d5cfde1`, 5 rounds, display: Xvfb, key input: unread, date 2026-11-29T04:38:41Z, vowls.el at `ce9c9f2`.

From the baseline `baseline` (2026-11-29T03:06:15Z): eglot, lsp-mode (plists), no LSP (floor). The other clients were measured in this run.

Load average (1 minute) at the start and the end of the sessions: 1.24 to 0.92 (vowls, round 1), 0.92 to 1.03 (vowls, round 2), 1.03 to 1.05 (vowls, round 3), 1.05 to 1.05 (vowls, round 4), 1.05 to 1.06 (vowls, round 5), 1.79 to 0.27 (none, round 1), 0.84 to 0.20 (none, round 2), 0.81 to 0.23 (none, round 3), 0.27 to 1.38 (eglot, round 1), 1.03 to 1.17 (eglot, round 2), 0.23 to 1.21 (eglot, round 3), 1.38 to 1.03 (lsp-mode, round 1), 1.17 to 0.84 (lsp-mode, round 2), 0.20 to 0.81 (lsp-mode, round 3).

## Corfu profile: aggressive

Key latency in ms, from the scheduled time of a key until its command has finished and the frame is redisplayed.

| scene | client | keys | p50 | p95 | p99 | max | stall max | GC ms | popups | keys lost | typed text kept | formatted | key mismatches |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| typing | no LSP (floor) | 813 | 3 | 20 | 27 | 45 | 49 | 1,033 | 0.0 | 0 | - | - | 0 |
| typing | eglot | 813 | 9 | 120 | 278 | 434 | 56 | 5,354 | 5.3 | 0 | - | - | 0 |
| typing | lsp-mode (plists) | 813 | 4 | 41 | 52 | 61 | 85 | 2,342 | 5.7 | 0 | - | - | 0 |
| typing | vowls | 1355 | 6 | 35 | 44 | 72 | 52 | 3,619 | 36.6 | 0 | - | - | 0 |
| navigation | no LSP (floor) | 24 | 1 | 4 | 19 | 19 | 19 | 54 | 0.0 | 0 | - | - | 0 |
| navigation | eglot | 24 | 2 | 14 | 16 | 16 | 39 | 398 | 0.0 | 0 | - | - | 0 |
| navigation | lsp-mode (plists) | 24 | 2 | 18 | 25 | 25 | 42 | 258 | 0.0 | 0 | - | - | 0 |
| navigation | vowls | 48 | 2 | 11 | 49 | 49 | 39 | 293 | 0.0 | 0 | - | - | 0 |
| type-during-format | no LSP (floor) | 38 | 2 | 5 | 9 | 9 | 35 | 118 | 0.0 | 0 | 1/1 | 0/1 | 0 |
| type-during-format | eglot | 38 | 5 | 926 | 987 | 987 | 63 | 855 | 0.0 | 0 | 1/1 | 1/1 | 0 |
| type-during-format | lsp-mode (plists) | 38 | 4 | 675 | 764 | 764 | 65 | 309 | 0.0 | 0 | 1/1 | 1/1 | 0 |
| type-during-format | vowls | 76 | 2 | 6 | 59 | 59 | 55 | 336 | 0.0 | 0 | 1/2 | 2/2 | 0 |
| scroll | no LSP (floor) | 28 | 5 | 376 | 521 | 521 | 514 | 72 | 0.0 | 0 | - | - | 0 |
| scroll | eglot | 28 | 14 | 55 | 63 | 63 | 56 | 681 | 0.0 | 0 | - | - | 0 |
| scroll | lsp-mode (plists) | 28 | 8 | 51 | 63 | 63 | 51 | 171 | 0.0 | 0 | - | - | 0 |
| scroll | vowls | 56 | 10 | 35 | 46 | 46 | 41 | 202 | 0.0 | 0 | - | - | 0 |
| type-during-references | no LSP (floor) | 41 | 3 | 7 | 24 | 24 | 24 | 63 | 0.0 | 0 | 1/1 | - | 0 |
| type-during-references | eglot | 41 | 32,355 | 33,934 | 34,167 | 34,167 | 354 | 601 | 0.0 | 0 | 1/1 | - | 0 |
| type-during-references | lsp-mode (plists) | 2 | 10,002 | 10,002 | 10,002 | 10,002 | 38 | 109 | 0.0 | 39 | 0/1 | - | 1 |
| type-during-references | vowls | 82 | 4 | 33 | 40 | 40 | 64 | 496 | 1.0 | 0 | 2/2 | - | 0 |

Operations: time from the key until the results are shown, and the number of results (median over rounds).

| operation | client | results | elapsed ms | rounds without results |
|---|---|---|---|---|
| definition | no LSP (floor) | - | - | 1 |
| definition | eglot | 1 | 3 | 0 |
| definition | lsp-mode (plists) | 1 | 3 | 0 |
| definition | vowls | 1 | 9 | 0 |
| references-local | no LSP (floor) | - | - | 1 |
| references-local | eglot | 6 | 4 | 0 |
| references-local | lsp-mode (plists) | 6 | 5 | 0 |
| references-local | vowls | 6 | 22 | 0 |
| references-std | no LSP (floor) | - | - | 1 |
| references-std | eglot | 280 | 32,438 | 0 |
| references-std | lsp-mode (plists) | - | - | 1 |
| references-std | vowls | 280 | 36,897 | 0 |

Main-thread stalls over 100 ms: how many, and the command that ran last before the most common ones.

| scene | client | stalls over 100 ms | longest ms | most common last commands |
|---|---|---|---|---|
| scroll | no LSP (floor) | 1 | 514 | `scroll-up-command` ×1 |
| type-during-references | eglot | 1 | 354 | `backward-char` ×1 |

Completion popups in the typing scene, per round: how many opened, at how many places (the text of the line up to point), and the median time from the last key.

| client | popups | places | median ms |
|---|---|---|---|
| eglot | 5.3 | 5.3 | 569 |
| lsp-mode (plists) | 5.7 | 5.7 | 447 |
| vowls | 36.6 | 33.2 | 74 |

Commands that signaled an error: lsp-mode (plists) type-during-references `xref-find-references` ×1, no LSP (floor) navigation `xref-go-back` ×1

![Keys per second at the p99 latency, corfu profile aggressive (higher is better)](aggressive-p99.svg)

## Corfu profile: default

Key latency in ms, from the scheduled time of a key until its command has finished and the frame is redisplayed.

| scene | client | keys | p50 | p95 | p99 | max | stall max | GC ms | popups | keys lost | typed text kept | formatted | key mismatches |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| typing | no LSP (floor) | 813 | 3 | 11 | 25 | 32 | 31 | 1,056 | 0.0 | 0 | - | - | 0 |
| typing | eglot | 813 | 5 | 99 | 229 | 357 | 85 | 3,331 | 4.0 | 0 | - | - | 0 |
| typing | lsp-mode (plists) | 813 | 4 | 39 | 52 | 185 | 191 | 2,179 | 4.0 | 0 | - | - | 0 |
| typing | vowls | 1355 | 5 | 34 | 42 | 56 | 46 | 2,380 | 14.4 | 0 | - | - | 0 |
| navigation | no LSP (floor) | 48 | 1 | 5 | 26 | 26 | 23 | 83 | 0.0 | 0 | - | - | 0 |
| navigation | eglot | 48 | 2 | 22 | 44 | 44 | 36 | 406 | 0.0 | 0 | - | - | 0 |
| navigation | lsp-mode (plists) | 48 | 2 | 13 | 19 | 19 | 79 | 236 | 0.0 | 0 | - | - | 0 |
| navigation | vowls | 72 | 2 | 15 | 37 | 37 | 52 | 302 | 0.0 | 0 | - | - | 0 |
| type-during-format | no LSP (floor) | 76 | 2 | 4 | 20 | 20 | 37 | 114 | 0.0 | 0 | 2/2 | 0/2 | 0 |
| type-during-format | eglot | 76 | 16 | 940 | 1,143 | 1,143 | 64 | 1,060 | 0.0 | 0 | 2/2 | 2/2 | 0 |
| type-during-format | lsp-mode (plists) | 76 | 3 | 701 | 904 | 904 | 85 | 323 | 0.0 | 0 | 2/2 | 2/2 | 0 |
| type-during-format | vowls | 114 | 2 | 12 | 38 | 39 | 60 | 312 | 0.0 | 0 | 3/3 | 3/3 | 0 |
| scroll | no LSP (floor) | 56 | 6 | 23 | 33 | 33 | 24 | 71 | 0.0 | 0 | - | - | 0 |
| scroll | eglot | 56 | 12 | 43 | 51 | 51 | 47 | 608 | 0.0 | 0 | - | - | 0 |
| scroll | lsp-mode (plists) | 56 | 6 | 44 | 53 | 53 | 41 | 147 | 0.0 | 0 | - | - | 0 |
| scroll | vowls | 84 | 10 | 41 | 46 | 46 | 41 | 224 | 0.0 | 0 | - | - | 0 |
| type-during-references | no LSP (floor) | 82 | 3 | 9 | 31 | 31 | 27 | 83 | 0.0 | 0 | 2/2 | - | 0 |
| type-during-references | eglot | 82 | 34,817 | 38,115 | 38,488 | 38,488 | 342 | 597 | 0.0 | 0 | 2/2 | - | 0 |
| type-during-references | lsp-mode (plists) | 4 | 10,002 | 10,004 | 10,004 | 10,004 | 67 | 118 | 0.0 | 78 | 0/2 | - | 2 |
| type-during-references | vowls | 123 | 4 | 11 | 32 | 33 | 42 | 372 | 0.0 | 0 | 3/3 | - | 0 |

Operations: time from the key until the results are shown, and the number of results (median over rounds).

| operation | client | results | elapsed ms | rounds without results |
|---|---|---|---|---|
| definition | no LSP (floor) | - | - | 2 |
| definition | eglot | 1 | 3 | 0 |
| definition | lsp-mode (plists) | 1 | 3 | 0 |
| definition | vowls | 1 | 11 | 0 |
| references-local | no LSP (floor) | - | - | 2 |
| references-local | eglot | 6 | 7 | 0 |
| references-local | lsp-mode (plists) | 6 | 4 | 0 |
| references-local | vowls | 6 | 40 | 0 |
| references-std | no LSP (floor) | - | - | 2 |
| references-std | eglot | 280 | 34,490 | 0 |
| references-std | lsp-mode (plists) | - | - | 2 |
| references-std | vowls | 280 | 35,742 | 0 |

Main-thread stalls over 100 ms: how many, and the command that ran last before the most common ones.

| scene | client | stalls over 100 ms | longest ms | most common last commands |
|---|---|---|---|---|
| typing | lsp-mode (plists) | 1 | 191 | `self-insert-command` ×1 |
| type-during-references | eglot | 2 | 342 | `backward-char` ×2 |

Completion popups in the typing scene, per round: how many opened, at how many places (the text of the line up to point), and the median time from the last key.

| client | popups | places | median ms |
|---|---|---|---|
| eglot | 4.0 | 4.0 | 634 |
| lsp-mode (plists) | 4.0 | 4.0 | 544 |
| vowls | 14.4 | 14.4 | 103 |

Commands that signaled an error: no LSP (floor) navigation `xref-go-back` ×2, lsp-mode (plists) type-during-references `xref-find-references` ×2

![Keys per second at the p99 latency, corfu profile default (higher is better)](default-p99.svg)

## Client features

- vowls: `{"version": "0.0.1", "compiled": true, "events-buffer": 0, "semantic-tokens": true, "inlay-hints": true, "on-type-formatting": true}`
- no LSP (floor): `{"lsp": false}`
- eglot: `{"version": "1.24", "events-buffer": "(:size 2000000 :format full)", "semantic-tokens": true, "inlay-hints": true}`
- lsp-mode (plists): `{"version": "20261020.1728", "use-plists": true, "semantic-tokens": false, "inlay-hints": false, "lens": true, "breadcrumb": true}`
