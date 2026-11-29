Key latency p99 in ms (lower is better), main-thread stall max in ms, and what each client did.

corfu profile `aggressive`:

| scene | no LSP (floor) | eglot | lsp-mode (plists) | vowls |
|---|---|---|---|---|
| typing | 27 (stall 49) | 278 (stall 56) | 52 (stall 85) | 44 (stall 60) |
| type-during-references | 24 (stall 24) | 34,167 (stall 354); results 280 | 10,002 (stall 38); 39 keys lost; typed text kept 0/1; results none | 38 (stall 47); results 280 |
| type-during-format | 9 (stall 35) | 987 (stall 63); formatted 1/1 | 764 (stall 65); formatted 1/1 | 41 (stall 58); formatted 2/2 |
| scroll | 521 (stall 514) | 63 (stall 56) | 63 (stall 51) | 40 (stall 36) |

![Keys per second at the p99 latency, corfu aggressive (higher is better)](summary-aggressive.svg)

corfu profile `default`:

| scene | no LSP (floor) | eglot | lsp-mode (plists) | vowls |
|---|---|---|---|---|
| typing | 25 (stall 31) | 229 (stall 85) | 52 (stall 191) | 43 (stall 48) |
| type-during-references | 31 (stall 27) | 38,488 (stall 342); results 280 | 10,004 (stall 67); 78 keys lost; typed text kept 0/2; results none | 35 (stall 45); results 280 |
| type-during-format | 20 (stall 37) | 1,143 (stall 64); formatted 2/2 | 904 (stall 85); formatted 2/2 | 33 (stall 61); formatted 3/3 |
| scroll | 33 (stall 24) | 51 (stall 47) | 53 (stall 41) | 54 (stall 42) |

![Keys per second at the p99 latency, corfu default (higher is better)](summary-default.svg)
