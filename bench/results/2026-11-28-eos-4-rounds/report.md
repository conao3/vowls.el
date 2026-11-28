# Benchmark report

Emacs 31.1, Intel(R) Core(TM) Ultra 5 225U (14 threads), target https://github.com/conao3/rust-t3code-gpui at `d5cfde1`, 4 rounds, display: Xvfb, key input: unread, date 2026-11-28T10:23:31Z.

## Corfu profile: aggressive

Key latency in ms, from the scheduled time of a key until its command has finished and the frame is redisplayed.

| scene | client | keys | p50 | p95 | p99 | max | stall max | popups | keys lost | typed text kept | key mismatches |
|---|---|---|---|---|---|---|---|---|---|---|---|
| typing | eglot | 2164 | 10 | 99 | 217 | 357 | 628 | 12.0 | 0 | - | 0 |
| typing | eglot + booster (I/O) | 2164 | 10 | 101 | 235 | 350 | 630 | 12.0 | 0 | - | 0 |
| typing | control: eglot + async references | 2164 | 9 | 96 | 263 | 404 | 701 | 12.0 | 0 | - | 0 |
| typing | lsp-mode (plists) | 2164 | 8 | 58 | 138 | 267 | 711 | 22.0 | 0 | - | 0 |
| typing | lsp-mode + booster | 2164 | 8 | 53 | 131 | 226 | 632 | 22.0 | 0 | - | 0 |
| navigation | eglot | 96 | 3 | 42 | 61 | 61 | 46 | 0.0 | 0 | - | 0 |
| navigation | eglot + booster (I/O) | 96 | 3 | 44 | 58 | 58 | 49 | 0.0 | 0 | - | 0 |
| navigation | control: eglot + async references | 96 | 3 | 34 | 59 | 59 | 47 | 0.0 | 0 | - | 0 |
| navigation | lsp-mode (plists) | 96 | 3 | 26 | 64 | 64 | 55 | 0.0 | 0 | - | 0 |
| navigation | lsp-mode + booster | 96 | 3 | 33 | 85 | 85 | 64 | 0.0 | 0 | - | 0 |
| type-during-references | eglot | 168 | 23,401 | 25,312 | 25,855 | 25,970 | 284 | 0.0 | 0 | 4/4 | 0 |
| type-during-references | eglot + booster (I/O) | 168 | 23,832 | 25,616 | 26,236 | 26,353 | 303 | 0.0 | 0 | 4/4 | 0 |
| type-during-references | control: eglot + async references | 168 | 9 | 107 | 269 | 334 | 215 | 0.0 | 0 | 4/4 | 0 |
| type-during-references | lsp-mode (plists) | 12 | 9,704 | 10,002 | 10,002 | 10,002 | 56 | 0.0 | 156 | 0/4 | 4 |
| type-during-references | lsp-mode + booster | 12 | 9,703 | 10,002 | 10,002 | 10,002 | 48 | 0.0 | 156 | 0/4 | 4 |
| type-during-format | eglot | 156 | 9 | 442 | 641 | 665 | 65 | 0.0 | 0 | 4/4 | 0 |
| type-during-format | eglot + booster (I/O) | 156 | 9 | 489 | 696 | 807 | 59 | 0.0 | 0 | 4/4 | 0 |
| type-during-format | control: eglot + async references | 156 | 698 | 2,569 | 2,826 | 2,827 | 56 | 0.0 | 0 | 4/4 | 0 |
| type-during-format | lsp-mode (plists) | 156 | 3 | 476 | 656 | 673 | 109 | 0.0 | 0 | 4/4 | 0 |
| type-during-format | lsp-mode + booster | 156 | 3 | 483 | 676 | 695 | 51 | 0.0 | 0 | 4/4 | 0 |
| scroll | eglot | 112 | 21 | 49 | 57 | 61 | 47 | 0.0 | 0 | - | 0 |
| scroll | eglot + booster (I/O) | 112 | 20 | 50 | 55 | 57 | 46 | 0.0 | 0 | - | 0 |
| scroll | control: eglot + async references | 112 | 20 | 51 | 56 | 59 | 51 | 0.0 | 0 | - | 0 |
| scroll | lsp-mode (plists) | 112 | 11 | 48 | 58 | 60 | 56 | 0.0 | 0 | - | 0 |
| scroll | lsp-mode + booster | 112 | 12 | 47 | 58 | 76 | 69 | 0.0 | 0 | - | 0 |

Operations: time from the key until the results are shown, and the number of results (median over rounds).

| operation | client | results | elapsed ms | rounds without results |
|---|---|---|---|---|
| definition | eglot | 1 | 3 | 0 |
| definition | eglot + booster (I/O) | 1 | 3 | 0 |
| definition | control: eglot + async references | 1 | 2 | 0 |
| definition | lsp-mode (plists) | 1 | 3 | 0 |
| definition | lsp-mode + booster | 1 | 2 | 0 |
| references-local | eglot | 6 | 6 | 0 |
| references-local | eglot + booster (I/O) | 6 | 7 | 0 |
| references-local | control: eglot + async references | 6 | 6 | 0 |
| references-local | lsp-mode (plists) | 6 | 4 | 0 |
| references-local | lsp-mode + booster | 6 | 5 | 0 |
| references-std | eglot | 280 | 23,819 | 0 |
| references-std | eglot + booster (I/O) | 280 | 23,770 | 0 |
| references-std | control: eglot + async references | 280 | 29,474 | 0 |
| references-std | lsp-mode (plists) | - | - | 4 |
| references-std | lsp-mode + booster | - | - | 4 |

Commands that signaled an error: lsp-mode (plists) type-during-references `xref-find-references` ×4, lsp-mode + booster type-during-references `xref-find-references` ×4

![Keys per second at the p99 latency, corfu profile aggressive (higher is better)](aggressive-p99.svg)

## Corfu profile: default

Key latency in ms, from the scheduled time of a key until its command has finished and the frame is redisplayed.

| scene | client | keys | p50 | p95 | p99 | max | stall max | popups | keys lost | typed text kept | key mismatches |
|---|---|---|---|---|---|---|---|---|---|---|---|
| typing | eglot | 2164 | 11 | 101 | 218 | 376 | 810 | 8.0 | 0 | - | 0 |
| typing | eglot + booster (I/O) | 2164 | 10 | 104 | 237 | 368 | 836 | 8.0 | 0 | - | 0 |
| typing | control: eglot + async references | 2164 | 11 | 103 | 224 | 342 | 634 | 8.0 | 0 | - | 0 |
| typing | lsp-mode (plists) | 2164 | 7 | 37 | 56 | 244 | 634 | 8.0 | 0 | - | 0 |
| typing | lsp-mode + booster | 2164 | 7 | 34 | 56 | 264 | 684 | 8.0 | 0 | - | 0 |
| navigation | eglot | 96 | 3 | 37 | 75 | 75 | 50 | 0.0 | 0 | - | 0 |
| navigation | eglot + booster (I/O) | 96 | 3 | 48 | 72 | 72 | 51 | 0.0 | 0 | - | 0 |
| navigation | control: eglot + async references | 96 | 3 | 40 | 70 | 70 | 47 | 0.0 | 0 | - | 0 |
| navigation | lsp-mode (plists) | 96 | 3 | 26 | 61 | 61 | 61 | 0.0 | 0 | - | 0 |
| navigation | lsp-mode + booster | 96 | 3 | 30 | 65 | 65 | 56 | 0.0 | 0 | - | 0 |
| type-during-references | eglot | 168 | 23,921 | 25,785 | 26,216 | 26,329 | 322 | 0.0 | 0 | 4/4 | 0 |
| type-during-references | eglot + booster (I/O) | 168 | 22,860 | 24,841 | 25,454 | 25,569 | 253 | 0.0 | 0 | 4/4 | 0 |
| type-during-references | control: eglot + async references | 168 | 12 | 177 | 346 | 408 | 216 | 0.0 | 0 | 4/4 | 0 |
| type-during-references | lsp-mode (plists) | 12 | 9,703 | 10,002 | 10,002 | 10,002 | 47 | 0.0 | 156 | 0/4 | 4 |
| type-during-references | lsp-mode + booster | 12 | 9,704 | 10,002 | 10,002 | 10,002 | 59 | 0.0 | 156 | 0/4 | 4 |
| type-during-format | eglot | 156 | 8 | 481 | 645 | 711 | 65 | 0.0 | 0 | 4/4 | 0 |
| type-during-format | eglot + booster (I/O) | 156 | 8 | 489 | 686 | 799 | 75 | 0.0 | 0 | 4/4 | 0 |
| type-during-format | control: eglot + async references | 156 | 1,070 | 2,781 | 2,954 | 2,968 | 66 | 0.0 | 0 | 4/4 | 0 |
| type-during-format | lsp-mode (plists) | 156 | 3 | 444 | 577 | 586 | 58 | 0.0 | 0 | 4/4 | 0 |
| type-during-format | lsp-mode + booster | 156 | 3 | 449 | 605 | 631 | 68 | 0.0 | 0 | 4/4 | 0 |
| scroll | eglot | 112 | 21 | 56 | 63 | 67 | 51 | 0.0 | 0 | - | 0 |
| scroll | eglot + booster (I/O) | 112 | 20 | 50 | 56 | 57 | 57 | 0.0 | 0 | - | 0 |
| scroll | control: eglot + async references | 112 | 21 | 50 | 57 | 57 | 57 | 0.0 | 0 | - | 0 |
| scroll | lsp-mode (plists) | 112 | 13 | 41 | 65 | 70 | 55 | 0.0 | 0 | - | 0 |
| scroll | lsp-mode + booster | 112 | 12 | 53 | 59 | 67 | 60 | 0.0 | 0 | - | 0 |

Operations: time from the key until the results are shown, and the number of results (median over rounds).

| operation | client | results | elapsed ms | rounds without results |
|---|---|---|---|---|
| definition | eglot | 1 | 3 | 0 |
| definition | eglot + booster (I/O) | 1 | 3 | 0 |
| definition | control: eglot + async references | 1 | 3 | 0 |
| definition | lsp-mode (plists) | 1 | 3 | 0 |
| definition | lsp-mode + booster | 1 | 3 | 0 |
| references-local | eglot | 6 | 6 | 0 |
| references-local | eglot + booster (I/O) | 6 | 6 | 0 |
| references-local | control: eglot + async references | 6 | 6 | 0 |
| references-local | lsp-mode (plists) | 6 | 3 | 0 |
| references-local | lsp-mode + booster | 6 | 5 | 0 |
| references-std | eglot | 280 | 24,349 | 0 |
| references-std | eglot + booster (I/O) | 280 | 22,745 | 0 |
| references-std | control: eglot + async references | 280 | 26,955 | 0 |
| references-std | lsp-mode (plists) | - | - | 4 |
| references-std | lsp-mode + booster | - | - | 4 |

Commands that signaled an error: lsp-mode (plists) type-during-references `xref-find-references` ×4, lsp-mode + booster type-during-references `xref-find-references` ×4

![Keys per second at the p99 latency, corfu profile default (higher is better)](default-p99.svg)

## Client features

- eglot: `{"version": "1.24", "events-buffer": "(:size 2000000 :format full)", "semantic-tokens": true, "inlay-hints": true}`
- eglot + booster (I/O): `{"version": "1.24", "events-buffer": "(:size 0 :format full)", "semantic-tokens": true, "inlay-hints": true, "booster": "io-only"}`
- control: eglot + async references: `{"version": "1.24", "events-buffer": "(:size 2000000 :format full)", "semantic-tokens": true, "inlay-hints": true, "references": "async"}`
- lsp-mode (plists): `{"version": {}, "use-plists": true, "semantic-tokens": false, "inlay-hints": false, "lens": true, "breadcrumb": true}`
- lsp-mode + booster: `{"version": {}, "use-plists": true, "semantic-tokens": false, "inlay-hints": false, "lens": true, "breadcrumb": true, "booster": "bytecode"}`
