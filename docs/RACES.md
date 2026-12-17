# The races

Each race is one kava program compiled two ways and run as wasm under
node: `kava-wasm`, this compiler's module (commands/kava_to_wasm.exe),
against `roc-wasm`, Roc's module of the program's Roc port. The races are
nibble, fib, squares, city and bank; the contestants are in benchmark_kava_programs/ and
benchmark_roc_programs/, the script and host in benchmark_races/
(benchmark_races/README.md says where each came from). `benchmark_races/run_wasm_race.shale` runs one:

    shale benchmark_races/run_wasm_race.shale race=nibble               # the full size on the prod box: the verdicts
    shale benchmark_races/run_wasm_race.shale race=nibble size=middle   # a few seconds a run, timed the same way
    shale benchmark_races/run_wasm_race.shale race=nibble size=small    # the small size: a check, no verdict
    shale benchmark_races/run_wasm_race.shale race=nibble box=here      # timed on this box, not the prod box

A focused race times one optimization alone, kava against kava:
benchmark_races/README.md, "Focused races".

## The method

- **One host, one engine, the same arguments.** Both modules run as
  `node <flags> benchmark_races/wasm_race_host.mjs <module> <numbers>`, under
  checks/wasi_host.mjs's WASI, argument 0 the same string for both, then
  the race's numbers, so nothing of the race is known when either compiler
  compiles it.
- **Two flag sets, two columns, two verdicts** (since 2026-12-17): every
  race times each contestant under `--no-liftoff` and under node's
  defaults. V8 has no on-stack replacement for wasm: under the defaults a
  function starts in Liftoff, V8's baseline compiler, and TurboFan's code
  is used only from its next call, so a hot loop in a function called once
  stays in Liftoff for the whole run. `--no-liftoff` compiles every
  function with TurboFan first, so it times the two compilers' code at its
  best; the defaults are what a user runs. (LLVM inlines Roc's hot loops
  into functions called once, so the defaults' column is where that costs
  Roc, and where a kava loop left in a function called once costs us.)
- **On the prod box by default** (benchmark_races/prod_box.shale): an idle
  one-core machine, where this box's rounds differ by about 15%. Its rounds
  differ by about 1% only in quiet stretches: it is a shared vCPU, and its
  neighbours on the hypervisor contend in phases several rounds long that
  neither the load nor steal shows. An A/A study of rocco there (12-17), one
  module raced against a copy of itself, had rounds 1 to 7 at 1.05 to 1.15 s,
  then rounds 8 to 11 slow for both copies at once, to 1.57 s, while the box
  was idle at 0% steal. So a verdict reads the mins beside the medians, a
  short race runs 9 rounds, and a small gap is settled by counts (below).
  `box=here` times on this box instead, as the next two
  points describe; on the prod box each run is timed there by
  `/usr/bin/time` and holds its timing lock, so two lanes' runs never
  overlap, and the modules a script ships there are deleted when its runs
  end or stop.
- **Timed on core 1, from outside.** Each run takes the box's timing lock
  (Shale's `timing = true`: core 1, every other `shale` moved to core 0,
  core 1 quiet first), at nice 0, timed start to exit, with its CPU time
  and peak memory beside.
- **The box's health, measured around every run,** inside the timing once
  core 1 has gone quiet, so the lock's wait is not counted as others' work
  (`benchmark_races/sampled_run.shale`, since 12-17): the hypervisor's steal
  at most 3%, other processes' share of core 1 at most 5%, the load
  average at most 3.00. A run past a bound is tried again up to twice,
  then the timing stops.
- **A warm-up round, discarded, then 3 rounds, or 9 when every warm-up run
  took under 2 s** (race_timing.shale's `rounds_for`, since 12-17: a
  phase of the neighbours' contention can cover 3 short rounds whole), the
  four runs (two contestants under two flag sets) taking turns within each
  round, each round starting one run further along (since 12-17), and no
  run ever following itself; on the prod box too. What's left
  (race_order): over 3 rounds the fourth run never leads a round, and each
  run follows the same one in all rounds but at most one; over 9, the
  first run leads three rounds and the others two each, and each run
  follows the same one in every round it doesn't lead.
- **Each flag set's verdict is the median of its wall times, its min
  beside** (since 12-17): every column prints each side's median with its
  min, max and spread, and the verdict words the mins' gap after the
  medians' (`medians 1.03 s against 1.04 s; mins 1.00 s against 1.02 s, 2%
  faster`). A min is the run the neighbours slowed least; where the mins
  and the medians disagree, contention moved the medians. Every run's output
  must be the race's oracle exactly (nibble's lines from its count; fib's
  sha256 at the full size, else BigInt's; squares' stored totals; city's
  sha256 of node's whole output over its strip, at each of its sizes; bank's
  verify.js lines, the final checksum stored by N). When the
  medians' gap is no wider than the wider spread, the verdict says so.
- **city's middle size carries roc-wasm's start-up** (V8 compiling its
  1.29 MB module, about 1.5 s under `--no-liftoff`), so a city middle
  verdict is read beside its per-day figure (the middle and small sizes'
  medians' difference over the days between them), and the full size,
  waiting on kava-wasm's frees, is the honest verdict
  (benchmark_races/city/README.md).
- **A small gap is settled by counts, not times.** A gap inside the
  spread is no verdict, and a gap of a few percent between two kava modules
  is inside the neighbours' phases. For those, `base=` (run_wasm_race.shale's
  and run_focused_race.shale's) compiles the race's program counted by both
  checkouts (wasm/counter.ml, the COUNTED gate's count) and runs each once
  under benchmark_races/wasm_counted_host.mjs: the instructions executed,
  exact, the same on any box. A count says which module does less work; it
  says nothing of V8's tiers, so a large gap is still the times' to judge
  (see "Steer optimizations by timed races" below).
- **The words:** faster as the share of the other's time saved ("11%
  faster"), slower as the share added under 2x ("2% slower"), and as a
  multiple from 2x ("2.27x slower").

The rules are benchmark_races/race_timing.shale's, held to planted numbers by
benchmark_races/test_race_timing.shale. They port roc-js-interpreter's races
(RACES.md, "The method"; benchmark_races/), with one change: the core is
held by Shale's timing lock rather than by pinning alone.

## The frame every verdict carries

Date; this repository's commit; Roc's version and the Roc sources' origin
commit; node's version and flags; the sizes; the method above; the box as
measured (load, steal, others on core 1, and any other job that ran);
both medians with their spreads; the verdict in words. The script prints
the commit, the versions, the sizes, the box and the medians; the date,
the Roc sources' origin and any other job are added by whoever records
the verdict. The kava side has no optimization levels: kava_to_wasm
writes one module, with the real free (`Listing`, not the debugging
`Poisoning`).

## Profiling

`shale benchmark_races/profile_wasm_race.shale race=nibble|fib|squares` (add
`size=middle` or `size=full` for those sizes) builds both contestants as the race does, runs
each under node with `--cpu-prof` (the same host, flags and sampling interval),
checks its output against the oracle, and prints each side's wasm functions by
self time, the top 15. It is not a timing: no pinning, no timing lock, no
verdict, and the profiler's cost is in every figure. Profiles go under the
race's build folder. A function with no name in the module's name section
shows as `wasm-function[N]`: kava-wasm names the program's own functions and
its runtime routines, while the Roc module under `--opt=speed` keeps no names
and inlines the whole program into one or two functions, so the two sides
compare by total and by shape, not function for function.

**Steer optimizations by timed races and the profiler, not by wasm
instruction counts**, except to settle a gap the timing can't tell
("A small gap is settled by counts", above). Nibble's module at the first verdict ran about 0.62
of the instruction count of the module before it, yet timed about the
same: V8's optimizing tier erases much of what a count sees, and keeps
costs a count weighs as one instruction (a call, a 64-bit divide).

## Verdicts

### Bank and rocco against Roc, on the prod box, after x86's middle-layer fixes (X2.0) (2026-12-17)

kava-compiler c840fd6d (X2.0: a literal's kind decided once in Node_kinds; top-level constants read as literals through Constant_bindings, so a division by a constant such as bank's `MODULUS` needs no guard and an inlined call passing one gets a constant parameter; i64 negation unchecked, an i64 being held to ±(2^53−1); a case's declarations are its own). Roc 0.1.0_RC1; node v22.23.2; `run_wasm_race.shale race=<race> base=repos:kava-compiler` (base: master 27e6333b). Every run matched. fib, nibble, squares and city count the same instructions on both sides, so they were not timed.

| race | flags | roc-wasm median | kava-wasm median | verdict | kava instructions, this against base |
|---|---|---|---|---|---|
| bank, 110,000,000 transfers | `--no-liftoff` | 54.56 s | 29.26 s | 46% faster | 3.0% fewer |
| bank, 110,000,000 transfers | defaults | 68.76 s | 28.37 s | 59% faster | |
| rocco, 60,000 rounds (9 rounds) | `--no-liftoff` | 0.87 s | 1.17 s | 34% slower, inside the spread | 0.0% fewer |
| rocco, 60,000 rounds (9 rounds) | defaults | 1.51 s | 1.15 s | 24% faster, inside the spread | |

- **Bank:** 3.0% fewer instructions and about 20% less wall time than an hour earlier (36.82 s to 29.26 s under `--no-liftoff`, 36.49 s to 28.37 s under the defaults, the same box): the guards removed were i64 divisions by `MODULUS` and `PRIME` in the transfer loop, where one guarded division costs far more than its instruction count.
- **Rocco:** the count is unchanged; this run's `--no-liftoff` gap (34%) against the hour before's (62%) is the box's noise.

### The six races against Roc, on the prod box, after string reference counting (2026-12-17)

kava-compiler c8011c84 (string-rc: kava-wasm's runtime counts string references as Roc does, so strings are freed instead of leaked); Roc 0.1.0_RC1, the same Roc sources; node v22.23.2; `run_wasm_race.shale race=<race> base=repos:kava-compiler` on the prod box (base: master 273bd330, before the change), one after another, the four runs taking turns. Every run matched its oracle. City at its middle size, the others at full size. The instruction counts are the exact counted runs of the two kava modules at the race's size.

| race | flags | roc-wasm median | kava-wasm median | verdict | kava instructions, this against base |
|---|---|---|---|---|---|
| city, 1,000 days | `--no-liftoff` | 4.15 s | 2.28 s | 45% faster | 6.2% more |
| city, 1,000 days | defaults | 5.18 s | 2.35 s | 55% faster | |
| rocco, 60,000 rounds (9 rounds) | `--no-liftoff` | 0.90 s | 1.46 s | 62% slower | 0.0% more |
| rocco, 60,000 rounds (9 rounds) | defaults | 1.88 s | 1.34 s | 29% faster, inside the spread | |
| bank, 110,000,000 transfers | `--no-liftoff` | 56.12 s | 36.82 s | 34% faster | 0.0% more |
| bank, 110,000,000 transfers | defaults | 78.17 s | 36.49 s | 53% faster | |
| nibble, 21,000 rounds | `--no-liftoff` | 10.98 s | 4.86 s | 56% faster | 0.0% more |
| nibble, 21,000 rounds | defaults | 17.47 s | 5.04 s | 71% faster | |
| squares, 400 maps | `--no-liftoff` | 9.90 s | 5.10 s | 48% faster | 0.0% more |
| squares, 400 maps | defaults | 11.58 s | 4.88 s | 58% faster | |
| fib, F(740,000) | `--no-liftoff` | 54.68 s | 23.78 s | 57% faster | 0.0% more |
| fib, F(740,000) | defaults | 95.90 s | 25.08 s | 74% faster | |

- **The cost of freeing strings shows where strings are made:** city executes 6.2% more instructions (17.46G to 18.54G) and is still 45% and 55% faster than roc-wasm; the other five races make almost no strings, and their counts moved by under 0.01%.
- **Rocco:** its count is unchanged, so the 62% is not the change; its earlier entries read 27%, 34% and 44% slower under `--no-liftoff`. In this first 9-round run the mins (1.26 s against 0.83 s) are as far apart as the medians, so the `--no-liftoff` gap is real in kind; its size still needs a quiet stretch.
- **Fair fight:** before this change kava-wasm leaked every string it made, a cost roc-wasm paid. Short strings that Roc keeps inline (up to 11 bytes on wasm32) are still allocated and freed by kava-wasm.

### City and rocco against Roc, on the prod box, after the city residents change on both sides (2026-12-17)

kava-compiler city-residents 59f1a443 (Q8, an `): own` result bound to a plain name, refused; city's residents changed the same way in both programs, the oldest kept as an index and sorting lent, disclosed as item 8 of benchmark_races/city/README.md; rocco's locals written `own const`). Every run matched its oracle. fib, nibble, squares and bank compile to the same bytes as on master 02f96dda, so they were not raced.

| race | flags | roc-wasm median (spread) | kava-wasm median (spread) | verdict |
|---|---|---|---|---|
| city, 1,000 days | `--no-liftoff` | 3.49 s (4.6%) | 2.19 s (12.3%) | 37% faster |
| city, 1,000 days | defaults | 4.14 s (15.2%) | 2.10 s (10.0%) | 49% faster |
| rocco, 60,000 rounds | `--no-liftoff` | 0.87 s (29.9%) | 1.25 s (12.8%) | 44% slower |
| rocco, 60,000 rounds | defaults | 1.48 s (13.5%) | 1.21 s (24.0%) | 18% faster, inside the spread |

- **City:** both programs changed, so this verdict does not compare with the earlier city entry's (51% and 58% faster); it is the race as it now stands. Still the middle size: the full size waits on kava-wasm's frees (string counts, then records and arrays no owner holds).
- **Rocco did not slow down:** its kava module changed (34,806 to 34,299 bytes), so it was timed against master's module on the prod box, 9 rounds, `time_wasm_modules.shale`: 10% slower under `--no-liftoff` and 5% under the defaults, each inside spreads of 65% and 24%. The exact count settles it: at 3,000 rounds the branch executes 1,313,999,809 instructions against master's 1,307,996,809, 0.46% more. The 44% above, against a44ff4a6's 27%, is the prod box's noise today at about one second a run, not the change; rocco's full-size verdict still needs repeated runs.

### Rocco against Roc, full size, on the prod box, after wrapped remainders and per-site inlining (2026-12-17)

kava-compiler a44ff4a6 (since c5577427: `i % n` of a loop index kept as a wrapping counter; the inliner decides per call site, so `rotationRotate` is copied into the hot points loop; owned values freed). 60,000 rounds, 63 nodes, 1,000 points; load 0.00 before; every run matched.

| flags | roc-wasm median (spread) | kava-wasm median (spread) | verdict |
|---|---|---|---|
| `--no-liftoff` | 0.86 s (26.7%) | 1.09 s (26.6%) | 27% slower, inside the spread |
| defaults | 1.57 s (38.9%) | 1.25 s (16.0%) | 20% faster, inside the spread |

- **kava-wasm's own move:** 1.29 s at c5577427 to 1.09 s here under `--no-liftoff` (both on the prod box), about 15%.
- **The SIMD finding:** roc-wasm's 70 `f64x2` instructions explain none of the gap: rewriting its points loop as scalar left its time unchanged, and adding the same pairing to kava-wasm gained nothing (measured on the development box). What remains is where the time goes, not SIMD.
- Spreads are wide at these times (one slow round per side); a verdict at this size needs repeated runs before it is quoted.

### Rocco against Roc, middle and full size, on the prod box, after value records phase 2 (2026-12-17)

kava-compiler c5577427 (value records: records whose identity no program can observe live as wasm values, and arrays of them inline; a frame allocates nothing, memory flat at 0.5 MiB after the run at both sizes); Roc 0.1.0_RC1; node v22.23.2; `run_wasm_race.shale race=rocco [size=middle]`. Every run matched its oracle. Modules: roc-wasm 22,490 bytes, kava-wasm 32,829.

| size | flags | roc-wasm median (spread) | kava-wasm median (spread) | verdict |
|---|---|---|---|---|
| 3,000 rounds | `--no-liftoff` | 0.18 s (22.2%) | 0.18 s (38.9%) | the same, inside the spread |
| 3,000 rounds | defaults | 0.14 s (28.6%) | 0.11 s (18.2%) | 21% faster, inside the spread |
| 60,000 rounds | `--no-liftoff` | 0.96 s (26.0%) | 1.29 s (8.5%) | 34% slower |
| 60,000 rounds | defaults | 1.52 s (7.2%) | 1.30 s (16.9%) | 14% faster, inside the spread |

- **What moved today:** at 3,000 rounds kava-wasm took about 2.7 s on this box before value records; the full size could not run (out of memory at 4,500 rounds). The full size is now the verdict.
- **The remaining `--no-liftoff` gap:** roc-wasm's frame uses SIMD (70 `f64x2` instructions); kava-wasm has none. Disclosed in benchmark_races/rocco/README.md as Roc's own speed-up.

### Rocco against Roc, middle size, on the prod box, after value records (2026-12-17)

kava-compiler a5fc66a6 (value records, phase 1: records whose identity no program can observe kept off the heap); otherwise as the entry below. Every run matched.

| flags | roc-wasm median (spread) | kava-wasm median (spread) | verdict |
|---|---|---|---|
| `--no-liftoff` | 0.09 s (22.2%) | 0.11 s (45.5%) | 22% slower, inside the spread |
| defaults | 0.08 s (25.0%) | 0.08 s (12.5%) | the same, inside the spread |

- **From 3.92x and 5.00x slower to a tie** at this size, one commit apart. At 300 rounds both sides are now mostly start-up, so this size no longer separates them; the middle moves to 3,000 rounds (memory now about 41 KB a round: 128 MiB there), and the full size waits on phase 2 (arrays of values laid out inline), which makes memory flat.

### Rocco against Roc, middle size, on the prod box, both flag sets: provisional (2026-12-17)

kava-compiler 51f354c4 (item loans part B landed: the frame reads poses by `lent worlds[k]`); Roc 0.1.0_RC1 (rocco_wasm.roc: rocco.roc's definitions with only `main!` made `race_bytes`); node v22.23.2; `run_wasm_race.shale race=rocco size=middle` (300 rounds, 63 nodes, 1000 points), a warm-up and 3 rounds. Every run matched its oracle. Modules: roc-wasm 22,490 bytes, kava-wasm 28,980.

| flags | roc-wasm median (spread) | kava-wasm median (spread) | verdict |
|---|---|---|---|
| `--no-liftoff` | 0.13 s (30.8%) | 0.51 s (49.0%) | 3.92x slower |
| defaults | 0.08 s (0.0%) | 0.40 s (17.5%) | 5.00x slower |

- **Why, measured:** kava-wasm allocates every vector, rotation and pose record a routine returns (over 8,000 a round) and frees none; roc-wasm allocates nothing in a frame and uses SIMD (70 `f64x2` instructions) where kava-wasm has none (benchmark_races/rocco/README.md). Past start-up the gap is larger than the middle size shows: about 16 µs a round for roc-wasm against 0.9 ms for kava-wasm, on this box.
- **The fix in flight:** value records (records whose identity no program can observe kept off the heap). Hand-written probes of rocco took 3,000 rounds from 2.68 s to 0.32 s (records off the heap in the frame) and 0.20 s (nothing on the heap), against roc-wasm's 0.16 s, on this box.
- **Sizes:** the middle is 300 rounds and the full size (60,000) waits: kava-wasm grows about 1 MiB a round (355 MiB at 300, out of memory at 4,500), and the prod box also serves a live site.

### Bank against Roc, middle and full size, on the prod box, both flag sets (2026-12-17)

kava-compiler dbe45119; Roc 0.1.0_RC1 (bank_race_wasm.roc: roc-js-interpreter's bank_race.roc with only its platform wrapper changed); node v22.23.2; `run_wasm_race.shale race=bank [size=middle]`, one after another, a warm-up and 3 rounds each, the four runs taking turns. Every run matched its oracle (verify.js's checksum at each size). Modules: roc-wasm 103,678 bytes, kava-wasm 30,870. Peak memory flat on both sides (kava-wasm about 52 MB, roc-wasm about 72 MB at full size, measured on this box).

| size | flags | roc-wasm median (spread) | kava-wasm median (spread) | verdict |
|---|---|---|---|---|
| 5,000,000 transfers | `--no-liftoff` | 2.35 s (1.3%) | 1.51 s (4.6%) | 36% faster |
| 5,000,000 transfers | defaults | 2.94 s (14.6%) | 1.50 s (4.7%) | 49% faster |
| 110,000,000 transfers | `--no-liftoff` | 49.22 s (3.4%) | 31.88 s (1.3%) | 35% faster |
| 110,000,000 transfers | defaults | 61.71 s (7.2%) | 31.98 s (10.5%) | 48% faster |

- **What the margin holds:** benchmark_races/bank/README.md's audit. Two differences cost Roc and are kept from the original, not forced: Roc looks accounts up and re-inserts them into its Dict (4 hashed lookups per transfer that moves money, 3 per decline, against kava's 2; Roc's Dict has `update`), and Roc multiplies in U64, which on wasm32 goes through a 128-bit helper (I64 untested). Kava's Account is a record taking `inout` where the JS original uses a class (decided 12-17).
- **The defaults column** nearly equals `--no-liftoff` for kava-wasm: bank's hot loop is not in a once-run function's body that outlining would need.

### City against Roc, middle size, on the prod box, both flag sets: provisional (2026-12-17)

kava-compiler eed65f9a; Roc 0.1.0_RC1 (CityRace.roc and city_wasm.roc, byte-identical to roc-js-interpreter's); node v22.23.2; `run_wasm_race.shale race=city size=middle` (1,000 rounds, SIZE 10), a warm-up and 3 rounds, the four runs taking turns. Every run matched its oracle (node's sha256). Modules: roc-wasm 1,292,194 bytes, kava-wasm 74,496.

| flags | roc-wasm median (spread) | kava-wasm median (spread) | verdict |
|---|---|---|---|
| `--no-liftoff` | 4.22 s (7.8%) | 2.05 s (1.5%) | 51% faster |
| defaults | 4.81 s (10.4%) | 2.04 s (2.5%) | 58% faster |

- **Per day, start-up set aside:** the small size (30 rounds, one check round, `--no-liftoff`) took roc-wasm 1.31 s and kava-wasm 0.19 s on the same box minutes earlier, so the 970 extra days cost about 3.0 ms a day in roc-wasm and 1.9 ms in kava-wasm: kava about 36% faster a day. The middle verdict above still carries roc-wasm's compile of a 1.29 MB module.
- **Provisional:** kava-wasm frees nothing across rounds (512 MB at this size; benchmark_races/city/README.md), so the full size (15,000 rounds) waits on the memory work, and the cost of freeing is not yet in kava's time. The README's audit lists every difference, removed or forced; one is not forced (Roc's extra Dict insert per street, which costs Roc) and is held for a decision.

### Division widths from ranges (A2), measured and not built (2026-12-17, night)

The nibble lane's last planned step would have used range facts to divide in 32 bits (unsigned, no zero test) wherever the operands are proved to fit. Its ceiling was measured first, on the prod box, with a throwaway switch giving the best case (`run_focused_race box=prod` against master 5b807df3, medians of 3, never committed):

- **squares** (guarded variable divisions made plain unsigned i32): 41% and 23% slower under `--no-liftoff` in two runs, inside the spread under defaults, with 0.3% fewer instructions. The guard's speed on squares is not simply a 32-bit divide beating a 64-bit one.
- **fib:** no hot division (`rest % 2` runs once).
- **nibble:** 7% to 32% faster under `--no-liftoff` and 11% faster to 3% slower under defaults across runs, with 9.4% more instructions: not told apart on a box whose spreads were 20-47% that hour.

A2 is not built: its soundness surface (interprocedural ranges) buys no measured gain. Re-measure nibble alone on a quiet box before reopening it.

### The three races against Roc, full size, on the prod box, both flag sets (2026-12-17, night)

kava-compiler 40f26b8d (if-conversion, range facts, outlining, the nibble lane's division and unroll, the division guard by divisor kind; f919db03 since, which changes no generated code); Roc 0.1.0_RC1, the same Roc sources; node v22.23.2; `run_wasm_race.shale race=<race>` (full size) on the prod box, one after another, a warm-up and 3 rounds each, the four runs taking turns. Every run matched its oracle.

| race | size | flags | roc-wasm median (spread) | kava-wasm median (spread) | verdict |
|---|---|---|---|---|---|
| nibble | 21,000 rounds | `--no-liftoff` | 10.88 s (2.8%) | 5.07 s (12.4%) | 53% faster |
| nibble | 21,000 rounds | defaults | 16.51 s (3.0%) | 6.06 s (23.8%) | 63% faster |
| squares | 400 maps | `--no-liftoff` | 8.83 s (7.2%) | 4.50 s (6.9%) | 49% faster |
| squares | 400 maps | defaults | 10.61 s (12.5%) | 4.86 s (32.5%) | 54% faster |
| fib | F(740,000) | `--no-liftoff` | 56.71 s (11.4%) | 25.56 s (10.9%) | 55% faster |
| fib | F(740,000) | defaults | 98.28 s (1.9%) | 24.60 s (10.2%) | 75% faster |

- **What moved since the 12-16 full-size verdicts** (same box, `--no-liftoff`): nibble from 97% slower to 53% faster, fib from 73% slower to 55% faster, squares from 2% slower (inside the spread) to 49% faster.
- **Spreads:** the wide ones come from one round each (kava's nibble defaults 4.64 s against 6.06 and 6.08; squares defaults 6.09 s against 4.51 and 4.86); the medians are the verdicts.
- **A regression found and fixed tonight:** removing W10's division guard (A0) made squares 47% slower; the guard is back for divisors the wasm doesn't carry as a constant (the division-guard entry below). These verdicts are after the fix.

### Outlining, kava against kava, on the prod box, both flag sets (2026-12-17)

kava-this df4cb631 (Outlining, wasm/lowering/outlining.ml) against kava-base f9ec2f6d (the commit before); `run_focused_race.shale race=<race> base=<a checkout of f9ec2f6d>`, a warm-up and 3 rounds each, medians. Every run printed the same as the base's (nibble: its oracle).

| race | size | no-liftoff base / this | verdict | defaults base / this | verdict |
|---|---|---|---|---|---|
| nibble | 2,500 rounds | 1.65 s / 1.59 s | 4% faster, inside the spread (9.7%) | 4.28 s / 1.54 s | 64% faster |
| outlined_short_inner | 50,000,000 rounds | 0.66 s / 0.69 s | 5% slower median; the spreads (3.0%, 5.8%) too wide to call | 1.25 s / 0.75 s | 40% faster |
| outlined_few_rounds | 3 rounds of 20,000,000 | 1.56 s / 1.69 s | 8% slower | 3.23 s / 1.61 s | 50% faster |

- **nibble under the defaults now runs as fast as under --no-liftoff:** main runs once, so its round moved into
  main_outlined_1 (5 in, 3 out), and f's copy inside it into main_outlined_2. Instructions executed: 0.9% more
  (the calls and their locals' moves).
- **The cost, where the races were built to show it:** a call per outer pass. Under --no-liftoff it is all
  cost: outlined_few_rounds 8% slower (its middle loop's pass, 4 inner passes, is a call); outlined_short_inner
  5% slower by its median, too close for its spreads to call. Its first run (0.67 s against 0.81 s, 21% slower
  by the median) had one slow round of 1.02 s, a 40.7% spread; the row is its rerun (9c3385ed's code, the
  same module). Instructions: 3.1% and 1.7% more.
- **Kept, nested search included (Steve's decision, 2026-12-17):** the nested search (outlining again inside the
  functions it added) stays, accepting the --no-liftoff cost on few-outer-round shapes (outlined_few_rounds 8%
  slower) for the defaults gain (50% faster).

### The three races against Roc, middle size, on the prod box, both flag sets (2026-12-17)

kava-compiler 9bbeebd5 (if-conversion and range facts landed; raced from the tier-up lane's checkout at f9ec2f6d, which is 9bbeebd5 plus the race script's second flag set and no compiler change); Roc 0.1.0_RC1, the same Roc sources; node v22.23.2; `run_wasm_race.shale race=<race> size=middle` on the prod box, one after another, a warm-up and 3 rounds each, the four runs taking turns in each round. Every run matched its oracle.

| race | size | flags | roc-wasm median (spread) | kava-wasm median (spread) | verdict |
|---|---|---|---|---|---|
| fib | F(140,000) | `--no-liftoff` | 1.88 s (21.8%) | 0.86 s (27.9%) | 54% faster |
| fib | F(140,000) | defaults | 3.26 s (6.7%) | 0.86 s (1.2%) | 74% faster |
| squares | 100 maps | `--no-liftoff` | 2.20 s (0.9%) | 1.23 s (4.9%) | 44% faster |
| squares | 100 maps | defaults | 2.64 s (1.9%) | 1.27 s (11.8%) | 52% faster |
| nibble | 2,500 rounds | `--no-liftoff` | 1.30 s (0.8%) | 1.65 s (1.8%) | 27% slower |
| nibble | 2,500 rounds | defaults | 1.93 s (1.0%) | 4.35 s (3.0%) | 2.25x slower |

- **What moved since 12-16** (same box, same size, `--no-liftoff`): fib from 71% slower to 54% faster, squares from a tie to 44% faster, nibble from 90% to 27% slower. The changes: conditionals and `&&`/`||` of light parts lowered without branches, guarded boolean reads and `if (c) x++` as `x + c` (If_conversion); range checks as one unsigned compare, and steps, sums and differences the ranges prove left unchecked (Range_facts).
- **fib's spreads** at `--no-liftoff` come from one slow first round each (2.23 s and 1.09 s); the other rounds are within 3%.
- **Defaults:** nibble's hot loop sits in a function called once, which V8 never moves to its optimizing tier (no wasm on-stack replacement); the tier-up lane outlines such loop bodies. Roc's fib is slower under defaults for the same reason.
- **Not yet run:** the full sizes.

### The three races against Roc, middle and full size, on the prod box (2026-12-16)

kava-compiler dfd49b6f; Roc 0.1.0_RC1, the Roc sources as the 12-15 verdicts'; node v22.23.2, `--no-liftoff`; `run_wasm_race.shale race=<race> [size=middle] box=prod`, run one after another, a warm-up and 3 rounds each. Modules: roc-wasm 8488 (nibble), 19371 (fib) and 7759 (squares) bytes; kava-wasm 22078, 24742 and 23391. Every run matched its oracle.

| race | size | roc-wasm median (spread) | kava-wasm median (spread) | verdict |
|---|---|---|---|---|
| nibble | 2,500 rounds | 1.32 s (3.0%) | 2.51 s (2.4%) | 90% slower |
| nibble | 21,000 rounds | 10.58 s (1.7%) | 20.86 s (1.9%) | 97% slower |
| fib | F(140,000) | 1.86 s (9.1%) | 3.18 s (1.3%) | 71% slower |
| fib | F(740,000) | 51.26 s (14.3%) | 88.82 s (6.5%) | 73% slower |
| squares | 100 maps | 2.11 s (4.7%) | 2.12 s (5.7%) | 0% slower, inside the spread |
| squares | 400 maps | 8.45 s (5.0%) | 8.63 s (8.7%) | 2% slower, inside the spread |

- **The box:** the prod box's load average was 0.00 before the first race and
  0.33 to 1.33 between them (the races' own runs hold one core); it reports
  no steal or core-1 figures, so none is given. Its spreads are not always
  under 1%: Roc's fib spread was 9.1% at the middle size and 14.3% at the
  full (one slow round each, 2.00 s and 57.96 s).
- **The middle size against the full:** each middle verdict is within 7
  points of its full one (90% against 97%, 71% against 73%, 0% against 2%),
  and on the same side. A middle verdict is a fair quick look; a change
  smaller than about 0.1x still needs the full size, or repeated runs, to show.
- **What moved since the 12-15 verdicts** (this box, not the prod box, so the
  absolute times don't compare): squares went from 2.08x slower to a tie,
  nibble from 72% to 97% slower, fib from 3.10x to 73% slower. The ratios
  compare more fairly than the times; a verdict on the two boxes for the
  same commit would settle how much of the move is the box.

### fib, F(140,000) (middle size), kava against kava, on the prod box: the fib lane 18% faster (2026-12-16)

| contestant | median | min | max | spread |
|---|---|---|---|---|
| kava-base (1a4ae0e8, before loop_spans) | 3.69 s | 3.69 s | 3.71 s | 0.5% |
| kava-this (e1013c1e, loop_spans merged) | 3.01 s | 3.01 s | 3.03 s | 0.7% |

- **Verdict:** Loop_spans (an innermost loop's span tested once, then a copy
  with no bounds checks) makes fib 18% faster (medians of 3;
  run_focused_race.shale race=fib size=middle box=prod
  base=build:lanes/pre-loop-spans). The base already had Item_stores and
  Small_products. Instructions executed: 38,638,492,588 against
  28,399,612,233, 26.5% fewer. Every run matched the oracle. Modules 24363
  and 24742 bytes.
- **The first verdict timed on the prod box** (one idle core, load 0.00 at
  the start): spreads under 1%, where this box's runs of the same modules
  differ by about 15%.

### Division guard re-decided by the divisor's kind: squares back, nibble kept (2026-12-17)

A0 (64401544, the guard's removal, decided on nibble and the focused
division race alone) made **squares 47% slower** on the prod box (42d62b6e
1.25 s to 64401544 1.84 s with --no-liftoff, 1.14 s to 1.82 s with node's
defaults, 0.8% fewer instructions). Squares divides by its `width`, a
variable, where the guard's i32 path is cheaper than an i64 idiv; nibble's
hot divisions are by literals and, since the unroll, by each copy's
constant item, which V8 strength-reduces, so the guard there only costs.
The rule is now the divisor's kind (Narrow_division.planned): an i64
division whose divisor the wasm carries as a constant in its lowering
context (a whole literal, an unrolled copy's item, an inlined copy's
constant parameter) is plain i64; any other divisor takes W10's run-time
guard. A first try that guarded every non-literal divisor (d23f0843) won
squares back but made nibble 24% slower (0.58 s to 0.72 s): its unrolled
item is a name in the tree.

| race (division-guard 08e21658 against master 5c9bf3cc) | --no-liftoff | node's defaults |
|---|---|---|
| squares, middle | 1.79 s to 1.12 s, 37% faster | 1.76 s to 1.20 s, 32% faster |
| nibble, middle | 0.57 s to 0.58 s, inside the spread | 0.55 s to 0.56 s, inside the spread |
| fib, middle | 0.85 s to 0.86 s, inside the spread | 0.87 s to 0.83 s, inside the spread |
| focused division, full | 1.32 s to 1.38 s, inside the spread | 2.14 s to 2.07 s, inside the spread |

- **Box:** run_focused_race.shale box=prod, medians of 3, every run
  printed its oracle's lines (the focused race: the base's). Squares runs
  0.3% more instructions with the guard, nibble the same, the focused
  division race 21.7% more (its divisors are variables).

### nibble lane (A0, A1, B) against master, nibble middle size: 64% faster (2026-12-17)

| flags | kava-base (master 42d62b6e) | kava-this (nibble lane 246334da) | verdict |
|---|---|---|---|
| --no-liftoff | 1.71 s (spread 38.6%) | 0.62 s (4.8%) | 64% faster |
| node's defaults | 1.67 s (10.8%) | 0.55 s (47.3%) | 67% faster |

- **What moved:** W10's run-time i64 guard removed (A0); no zero test for
  a division by a nonzero literal (A1); and B, Unrolled_loops writing f's
  `for (const place of places)` six times, once per item, the name read as
  each item's literal. 57.2% fewer instructions (27.7 to 11.9 billion).
- **What B does not do:** a copy's `divTrunc(program, place)` still writes
  its zero test. Range_facts' item range (R3) reaches sums and steps, not
  Narrow_division.planned, which reads a literal divisor alone; V8 sees
  each copy's constant divisor and folds what it can.
- **The steps alone** (the same race, prod, --no-liftoff, each against the
  commit before it): A0 1.62 s to 1.38 s; A1 1.35 s to 1.36 s, inside the
  spread (5.9% fewer instructions); B 1.38 s to 0.57 s.
- **Box:** run_focused_race.shale box=prod, medians of 3, every run printed
  the oracle's lines. The base's --no-liftoff spread is one slow round
  (2.27 s); the other two were 1.61 s and 1.71 s.

### q201: W10's run-time i64 guard removed, nibble 14% faster (2026-12-17)

| race, contestant | median | spread |
|---|---|---|
| nibble middle, guard on (master 7ce3e598) | 1.65 s | 7.9% |
| nibble middle, guard off (the same, `is_i64_guarded = false`) | 1.42 s | 6.3% |
| focused division, guard on | 1.47 s | 11.6% |
| focused division, guard off | 1.41 s | 1.4% |

- **Verdict:** on the prod box (run_focused_race.shale box=prod, medians of
  3, --no-liftoff), plain i64 division makes nibble 14% faster than the
  guard (31.4% fewer instructions), and the focused division race 4%
  faster, inside the spread. So the guard went, switch and all: an i64
  division divided as i64s (Narrow_division). **Corrected the same day:**
  this decision was taken without squares, which it made 47% slower; the
  guard is back for divisors that aren't constants in the wasm (the entry
  "Division guard re-decided by the divisor's kind", above). It supersedes the W10
  entries below, whose "the guard stays" was this box's verdict before the
  races moved to the prod box.
- **The lane's own run of the removal** (nibble lane d8c384c8 against master
  7ce3e598, the same race): 1.62 s (spread 10.5%) to 1.38 s (7.2%), 15%
  faster.

### nibble, 2,500 rounds (middle size), kava against kava: W10 23% faster (2026-12-16)

| contestant | median | min | max | spread |
|---|---|---|---|---|
| kava-base (ad17a3f5, before W10) | 4.75 s | 4.67 s | 4.93 s | 5.5% |
| kava-this (9640af2b, W10 merged) | 3.66 s | 3.63 s | 4.13 s | 13.5% |

- **Verdict:** W10 (Narrow_division) makes nibble 23% faster (medians of 3;
  run_focused_race.shale race=nibble base=build:lanes/pre-w10). Box: steal at
  most 0.2%, others on core 1 0.0%, load 0.71 to 0.87; every run matched the
  oracle. Modules 21618 and 22078 bytes.

### focused division, 25,000,000 rounds: W10's lane 19% faster than master (2026-12-16)

| contestant | median | min | max | spread |
|---|---|---|---|---|
| kava-base (master ad17a3f5) | 4.23 s | 4.22 s | 4.38 s | 3.8% |
| kava-this (W10, dac03117) | 3.42 s | 2.93 s | 3.49 s | 16.4% |

- **Verdict:** W10 (Narrow_division, its i64 guard on) is 19% faster than
  master on `benchmark_races/focused/division.kava` (medians of 3; the
  lane's spread is wide). Kava against kava, no Roc: a focused race times
  one optimization. Two earlier runs the same day, before the base's
  compiler was rebuilt every time: guard on 32% faster (3.19 s against
  4.65 s), guard off 14% faster (3.81 s against 4.43 s).
- **What the guard costs in counts:** COUNTED fell from 57 to 50 of 78 at or
  below Roc (seven division programs above), and nibble's counted
  instructions rose 53%; the timed races decide, so the guard stays.
  Superseded on 2026-12-17: the prod box's q201 run (above) removed it, and
  the same day it came back for divisors the wasm doesn't carry as a
  constant (the entry "Division guard re-decided by the divisor's kind").
- **Box:** steal at most 0.2%, others on core 1 at most 0.0%, load 0.28 to
  0.60; both printed `817015169 -451446`.

### nibble, 2,500 rounds (middle size): kava-wasm 53% slower (2026-12-16)

| contestant | median | min | max | spread |
|---|---|---|---|---|
| roc-wasm | 2.39 s | 2.37 s | 2.42 s | 2.1% |
| kava-wasm | 3.66 s | 3.48 s | 3.89 s | 11.0% |

- **Verdict:** kava-wasm is 53% slower than roc-wasm at the middle size,
  W10 merged (kava-compiler dac03117). The first middle-size verdict, so
  there is no before-W10 number at this size; W10's effect on nibble is
  not measured yet. Box: steal 0.0%, others on core 1 0.0%, load 0.67 to
  0.75; every run matched.

### A repeat of the three, on a quiet box (2026-12-15, evening)

The same modules as the three verdicts below (kava-compiler 94e67e0f, whose
compiler is 33033c0d's; every module the same size), run again with no
other job on the box, to see how far a verdict moves between runs.

| race | roc-wasm median (spread) | kava-wasm median (spread) | verdict | the afternoon's |
|---|---|---|---|---|
| nibble, 21,000 rounds | 18.53 s (1.1%) | 31.85 s (1.2%) | 72% slower | 76% slower |
| squares, 400 maps | 7.69 s (2.6%) | 15.98 s (1.3%) | 2.08x slower | 100% slower |
| fib, F(740,000) | 57.13 s (6.8%) | 177.19 s (2.7%) | 3.10x slower | 2.92x slower |

- **The box over each race's 6 timed runs:** steal at most 0.0%, 0.1% and
  0.2%; others on core 1 at most 0.0%; load 0.62 to 0.97, 0.90 to 0.97 and
  1.00 to 1.25 (nibble, squares, fib). Every run matched its oracle.
- **What moved:** Roc's medians fell 8% to 13% against the afternoon's
  (fib 65.37 s to 57.13 s), kava's 5% to 10%; the spreads are narrower. A
  verdict here moves by up to about 0.2x between quiet runs, so a change
  smaller than that needs repeated runs to show.

### nibble, 21,000 rounds: kava-wasm 76% slower (2026-12-15, after W9's inliner)

| contestant | median | min | max | spread |
|---|---|---|---|---|
| roc-wasm | 20.19 s | 19.43 s | 20.28 s | 4.2% |
| kava-wasm | 35.57 s | 35.39 s | 38.79 s | 9.6% |

- **Verdict:** kava-wasm is 76% slower than roc-wasm (medians of 3; the
  gap is far wider than either spread). At the first verdict it was 2.32x
  slower; W9 inlines `step` and `f`, nibble's hot calls.
- **Commit:** kava-compiler 33033c0d (merged fast-forward, so the hash is master's).
- **Contestants:** as the first verdict's; roc-wasm's module 8488 bytes,
  kava-wasm's 21618 bytes.
- **Engine:** node v22.23.2, `--no-liftoff`.
- **Box, as measured over the 6 timed runs:** steal at most 0.8%, others on
  core 1 at most 0.0%, load 1.02 to 1.13; no other job ran. Peak memory
  50.0 MiB for both. Every run's output matched the oracle.

### fib, F(740,000): kava-wasm 2.92x slower (2026-12-15)

| contestant | median | min | max | spread |
|---|---|---|---|---|
| roc-wasm | 65.37 s | 60.11 s | 68.46 s | 12.8% |
| kava-wasm | 190.74 s | 182.29 s | 204.03 s | 11.4% |

- **Verdict:** kava-wasm is 2.92x slower than roc-wasm (medians of 3; the
  gap is far wider than either spread). fib's first verdict.
- **Commit:** kava-compiler 33033c0d.
- **Contestants:** as nibble's; roc-wasm's module 19371 bytes, kava-wasm's
  24533 bytes.
- **Engine:** node v22.23.2, `--no-liftoff`.
- **Box, as measured over the 6 timed runs:** steal at most 1.1%, others on
  core 1 at most 0.0%, load 1.00 to 1.04; no other job ran. Peak memory
  52.7 MiB and 52.4 MiB. Every run's output matched the oracle (sha256).

### squares, 400 maps: kava-wasm 100% slower (2026-12-15)

| contestant | median | min | max | spread |
|---|---|---|---|---|
| roc-wasm | 8.45 s | 8.36 s | 9.95 s | 18.9% |
| kava-wasm | 16.87 s | 16.17 s | 17.32 s | 6.8% |

- **Verdict:** kava-wasm is 100% slower than roc-wasm (medians of 3; the
  gap is far wider than either spread), just under 2x. squares' first
  verdict; W9 inlines nothing in it (its module is byte for byte the one
  before W9).
- **A forced difference, disclosed:** Roc's wasm32 build multiplies its
  checked U64s through `__multi3`, a call that is about 27% of roc-wasm's
  work per map (the 12-07 audit, roc-js-interpreter's races); kava's i64
  multiply is one instruction. The language pair forces it, so the race
  keeps it and says so.
- **Commit:** kava-compiler 33033c0d; the arguments `400 200 40 20261203`.
- **Contestants:** as nibble's; roc-wasm's module 7759 bytes, kava-wasm's
  23221 bytes.
- **Engine:** node v22.23.2, `--no-liftoff`.
- **Box, as measured over the 6 timed runs:** steal at most 0.5%, others on
  core 1 at most 0.0%, load 0.98 to 1.07; no other job ran. Peak memory
  50.1 MiB and 50.0 MiB. Every run's output matched the oracle.

### nibble, 21,000 rounds: kava-wasm 2.32x slower (2026-12-15)

| contestant | median | min | max | spread |
|---|---|---|---|---|
| roc-wasm | 19.01 s | 18.98 s | 19.67 s | 3.7% |
| kava-wasm | 44.14 s | 44.04 s | 44.91 s | 2.0% |

- **Verdict:** kava-wasm is 2.32x slower than roc-wasm (medians of 3;
  the gap is far wider than either spread).
- **Commit:** kava-compiler 255fc04f (merged fast-forward, so the hash is master's).
- **Contestants:** Roc 0.1.0_RC1 (`--opt=speed --target=wasm32`), its
  sources copied from roc-js-interpreter 13fc2eb6, last changed there at
  10eacb3d; roc-wasm's module 8488 bytes, kava-wasm's 21027 bytes.
- **Engine:** node v22.23.2, `--no-liftoff`.
- **Box, as measured over the 6 timed runs:** steal at most 0.3%, others on
  core 1 at most 0.0%, load 0.77 to 0.99 (the race's own runs); no other
  job ran. Peak memory 49.9 MiB and 49.8 MiB. Every run's output matched
  the oracle.
