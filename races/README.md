# races/

The wasm races' contestants and host: this compiler's module of a kava
program against Roc's module of the same program, both run by node under
one host. `scripts/race.shale` runs a race; docs/RACES.md has the method
and the verdicts. Nothing here is read from roc-js-interpreter at run time:
the repository owns its races, as it owns its corpus.

## What is here, and where it came from

Every copied file was copied byte for byte from roc-js-interpreter at
commit 13fc2eb6; each was last changed there at 10eacb3d (2026-12-08).

| here | what | origin (roc-js-interpreter) |
|---|---|---|
| `roc/nibble_machine_wasm.roc`, `roc/NibbleMachine.roc` | the nibble race's Roc contestant | `benchmark_roc_programs/`, same names |
| `roc/fibonacci_bignum_wasm.roc`, `roc/FibonacciBignum.roc` | the fib race's Roc contestant | `benchmark_roc_programs/`, same names |
| `roc/squares_race_wasm.roc`, `roc/SquaresRace.roc`, `roc/SquaresSolution.roc` | the squares race's Roc contestant | `benchmark_roc_programs/`, same names |
| `roc/wasm_platform/main.roc`, `roc/wasm_platform/host.c` | the Roc contestants' platform: a WASI command whose `_start` reads the race's numbers and writes the Roc's bytes | `benchmark_roc_programs/wasm_platform/` |
| `fib_verify.js` | the fib race's oracle, F(N) by BigInt (run untimed, for an N with no stored hash) | `benchmark_races/fib/verify.js` |
| `kava/nibble_machine.kava`, `kava/fibonacci_bignum.kava` | our contestants | this repository's `oracles/middle/programs/benchmark_kava_programs/` |
| `kava/squares_race.kava` | our contestant | this repository's `oracles/wasm/programs/races/squares_race.kava` |
| `race_host.mjs` | the one host both contestants run under | written here, on `checks/wasi_host.mjs` |

The kava copies are held to their corpus originals byte for byte by
`scripts/race.shale`, which stops on any difference, so an edit to either
can't change a race silently; a deliberate change copies the corpus's file
over the race's in a commit that says why.

The Roc contestants import nothing outside this folder (SquaresRace.roc
imports SquaresSolution.roc; the others import nothing).
`roc/wasm_platform/targets/` is written by the script (clang's object of
host.c, where Roc's link finds it) and is ignored by git.
