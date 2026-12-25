# benchmark_races/

The wasm races: this compiler's module of a kava program against Roc's
module of the same program, both run by node under one host.
`benchmark_races/run_wasm_race.shale` runs a race; docs/RACES.md has the
method and the verdicts. The contestants live beside this folder, in
benchmark_kava_programs/ and benchmark_roc_programs/. Nothing is read from
roc-js-interpreter at run time: the repository owns its races, as it owns
its corpus.

## Focused races

`benchmark_races/focused/` holds tiny programs, each timing one
optimization alone before the big races (and, by name, the big races themselves, nibble, fib and squares: `race=nibble`, at the middle size unless `size=` says small or full, each output held to the race's oracle): kava against kava, the module of
this checkout's compiler against the module of another checkout's (master's,
`repos:kava-compiler`, by default), no Roc side. Each takes its size as its
argument; both modules must print the same. `benchmark_races/run_focused_race.shale`
runs one, timed as the wasm races are. First, when the base has
`commands/kava_to_counted_wasm.ml`, it prints the instructions each module
executes (wasm/counter.ml's count, the COUNTED gate's, one run each under
`wasm_counted_host.mjs`): exact, where times on this box differ by about 15%
run to run, so a small step shows in the count before it shows in the time.
`run_wasm_race.shale` prints the same counts when given a `base=`.
`remove_prod_modules.shale` sweeps modules left on the prod box (each
script deletes what it ships):

    shale benchmark_races/run_focused_race.shale race=division              # the full size: a warm-up, 3 rounds (9 when a run is under 2 s), the verdict
    shale benchmark_races/run_focused_race.shale race=division size=small   # one round, a check
    shale benchmark_races/run_focused_race.shale race=nibble                # a big race, the middle size, against master
    shale benchmark_races/run_focused_race.shale race=division base=build:lanes/<lane>
    shale benchmark_races/run_focused_race.shale race=fib box=here          # the timed rounds on this box, whose rounds differ by about 15% (the prod box, an idle shared vCPU whose rounds differ by about 1% in quiet stretches, is the default)

| program | what it times |
|---|---|
| `focused/division.kava` | div_trunc, div_floor and `%` on i32s and i64s, the i64s inside and past the 31-bit bound of W10's run-time guard, which an i64 division by a divisor the wasm doesn't carry as a constant takes (wasm/lowering/narrow_division.ml) |
| `focused/outlined_short_inner.kava` | Outlining's cost where it costs most: a main that runs once, its outer loop's every pass a call to the moved round, an inner loop of 2 passes over a tiny body (wasm/lowering/outlining.ml) |
| `focused/outlined_few_rounds.kava` | Outlining searched again: 3 outer passes around a long middle loop, so the moved round's own middle loop moves too and leaves Liftoff |
| `focused/array_stores.kava` | an i64[]'s item stores and reads in a hot loop, `a[i] = a[i] + b[i]` with no push: the fib study's cost (each store a call to the runtime's `array_word_store`, each read its header reloaded and its bounds checked) |

## Studies

Scripts for a performance study's questions, timed as the races are (the
prod box's lock and this checkout's folder there, prod_box.shale; the
order, medians, spreads and verdicts, race_timing.shale), each with
`box=here`, its self-check on this box with no prod box. Build the modules
first (this checkout's `commands/kava_to_wasm.exe`, Roc's, or a variant by
hand); the scripts time them.

    shale benchmark_races/time_wasm_modules.shale modules=build:x/roc.wasm,build:x/kava.wasm given=2500   # modules against each other, --no-liftoff
    shale benchmark_races/time_wasm_modules.shale --args-stdin <<'EOF'     # one module under node's flag sets: a value with a | goes on stdin
    modules=build:x/kava.wasm
    given=2500
    flag_sets=--no-liftoff|
    EOF
    shale benchmark_races/probe_cpu_costs.shale                       # the prod box's CPU costs; box=here for this box's

| script | what it gives |
|---|---|
| `time_wasm_modules.shale` | each module's median and spread under each flag set, and the verdicts: each module against the first under each set, each set against the first for each module; every run must print the same |
| `probe_cpu_costs.shale` (`probe_cpu_costs.wat`, `probe_cpu_costs.mjs`) | nanoseconds a pass of four wasm loops: plain, branchy, an i32 divide and an i64 divide by a divisor the wasm doesn't carry as a constant, so two boxes' race times can be read against each other; needs binaryen's `wasm-as` on this box, even for `box=prod` |

The two questions "these modules against each other" and "one module under
these flag sets" are one script because a Shale library can't call another
library's functions: the rounds that join race_timing.shale and
prod_box.shale live in a script, so one script keeps them in one copy.

## What is where, and where it came from

Every copied file was copied byte for byte from roc-js-interpreter at
commit 13fc2eb6; each was last changed there at 10eacb3d (2026-12-08).

| here | what | origin |
|---|---|---|
| `benchmark_roc_programs/nibble_machine_wasm.roc`, `NibbleMachine.roc` | the nibble race's Roc contestant | roc-js-interpreter `benchmark_roc_programs/`, same names |
| `benchmark_roc_programs/fibonacci_bignum_wasm.roc`, `FibonacciBignum.roc` | the fib race's Roc contestant | the same |
| `benchmark_roc_programs/squares_race_wasm.roc`, `SquaresRace.roc`, `SquaresSolution.roc` | the squares race's Roc contestant | the same |
| `benchmark_roc_programs/city_wasm.roc`, `CityRace.roc` | the city race's Roc contestant (copied 2026-12-17 from roc-js-interpreter at 13fc2eb6, last changed there at 10eacb3d; benchmark_races/city/README.md has the race) | the same |
| `benchmark_roc_programs/bank_race_wasm.roc` | the bank race's Roc contestant: roc-js-interpreter's `bank_race.roc` (copied 2026-12-17 from 13fc2eb6), its definitions byte for byte, its `main!` made `race_bytes` (benchmark_races/bank/README.md has the race) | roc-js-interpreter `benchmark_roc_programs/bank_race.roc` |
| `benchmark_roc_programs/rocco_wasm.roc`, `RoccoVector.roc`, `RoccoRotation.roc`, `RoccoPose.roc` | the rocco race's Roc contestant: roc-js-interpreter's `rocco.roc` (copied 2026-12-17 from 13fc2eb6, last changed there at 10eacb3d), its definitions byte for byte, its `main!` made `race_bytes`, and its three Rocco files byte for byte (benchmark_races/rocco/README.md has the race) | roc-js-interpreter `benchmark_roc_programs/`, `rocco.roc` and the same names |
| `benchmark_roc_programs/wasm_platform/main.roc`, `host.c` | the Roc contestants' platform: a WASI command whose `_start` reads the race's numbers and writes the Roc's bytes | roc-js-interpreter `benchmark_roc_programs/wasm_platform/` |
| `benchmark_kava_programs/nibble_machine.kava`, `fibonacci_bignum.kava` | our contestants | this repository's `oracles/middle/programs/benchmark_kava_programs/` |
| `benchmark_kava_programs/squares_race.kava` | our contestant | this repository's own, also a wasm program |
| `benchmark_kava_programs/city.kava` | our contestant, refused until the Map and Set columns (docs/BAND.md, columns 5 and 6), since it writes `new Map` and `new Set` | this repository's own, also a wasm plant (roc-js-interpreter's `benchmark_kava_programs/city.kava` with the fair rewrite, benchmark_races/city/README.md) |
| `benchmark_kava_programs/bank.kava` | our contestant, refused until the Map column (docs/BAND.md, column 5), since it writes `new Map` | this repository's own, also a wasm plant (a port of bank_race.roc, benchmark_races/bank/README.md) |
| `benchmark_kava_programs/rocco.kava` | our contestant | this repository's own, also a wasm plant (a port of rocco.roc, benchmark_races/rocco/README.md) |
| `benchmark_races/verify_fibonacci_with_bigint.js` | the fib race's oracle, F(N) by BigInt (run untimed, for an N with no stored hash) | roc-js-interpreter `benchmark_races/fib/verify.js` |
| `benchmark_races/wasm_race_host.mjs` | the one host both contestants run under | written here, on `checks/wasi_host.mjs` |
| `benchmark_races/wasm_race_contestants.shale` | the races, their oracles and the two contestants' builds, a library both scripts use | written here |
| `benchmark_races/profile_wasm_race.shale`, `summarize_wasm_cpu_profile.mjs` | each contestant profiled under node, its wasm functions by self time (no timing, no verdict) | ported from roc-js-interpreter `wasm/frame_profile.shale` and `wasm/profile_summary.mjs` |
| `benchmark_races/race_timing.shale`, `test_race_timing.shale`, `sampled_run.shale` | the timing rules and their test; the timed program that samples the box around a contestant's run | ported from roc-js-interpreter `benchmark_races/pinned_runs_and_box_health.shale`, `timing_rules.shale`, `test_timing_rules.shale` |

The kava copies are held to their corpus originals byte for byte by
`benchmark_races/run_wasm_race.shale`, which stops on any difference, so an edit to either
can't change a race silently; a deliberate change copies the corpus's file
over the race's in a commit that says why.

The Roc contestants import nothing outside benchmark_roc_programs/ (SquaresRace.roc
imports SquaresSolution.roc; the others import nothing).
`benchmark_roc_programs/wasm_platform/targets/` is written by the script (clang's object of
host.c, where Roc's link finds it) and is ignored by git.
