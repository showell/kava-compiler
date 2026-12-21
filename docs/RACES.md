# The races

## The rules (Steve)

- **Fair fights** ("I feel like I've said over and over that benchmarks
  should be fair fights."): the two programs mirror each other (functions,
  call counts, loop shapes, widths, checks), the host treats them alike
  (wasm: `--no-liftoff` for both), wasm against wasm or ELF against ELF.
  Fix every difference the languages don't force; disclosure is not a fix.
  Audit before any number goes outside.
- **Roc is the opponent; node is out of every race** (and no gate's
  oracle, LANGUAGE.md 2.19). The contestant is always the .kava version.
- **Race against ourselves first** (12-16): "There is almost no excuse for
  us to be slower than Roc." Time each optimization kava against kava;
  Roc's gap only ranks which programs have room.
- **Precise reports:** race, size, contestants, metric, direction, in ratio
  wording: "33% faster", "2.48x slower", never a bare 0.41.
- **Ordinary algorithms, general tricks only;** a standard optimization
  merges on correctness and instruction counts even when timing noise
  hides it.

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
- **Two flag sets, two columns, two verdicts**: every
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
  neither the load nor steal shows. So a verdict reads the mins beside the medians, a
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
  (`benchmark_races/sampled_run.shale`): the hypervisor's steal
  at most 3%, other processes' share of core 1 at most 5%, the load
  average at most 3.00. A run past a bound is tried again up to twice,
  then the timing stops.
- **A warm-up round, discarded, then 3 rounds, or 9 when every warm-up run
  took under 2 s** (race_timing.shale's `rounds_for`: a
  phase of the neighbours' contention can cover 3 short rounds whole), the
  four runs (two contestants under two flag sets) taking turns within each
  round, each round starting one run further along, and no
  run ever following itself; on the prod box too. What's left
  (race_order): over 3 rounds the fourth run never leads a round, and each
  run follows the same one in all rounds but at most one; over 9, the
  first run leads three rounds and the others two each, and each run
  follows the same one in every round it doesn't lead.
- **Each flag set's verdict is the median of its wall times, its min
  beside**: every column prints each side's median with its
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

The rules are benchmark_races/race_timing.shale's, held to pinned numbers by
benchmark_races/test_race_timing.shale.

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
("A small gap is settled by counts", above). V8's optimizing tier erases much of what a count sees, and keeps costs
a count weighs as one instruction (a call, a 64-bit divide).

## The standings

Each race's latest verdict, on the prod box, every run matching its
oracle; the medians, kava-wasm against roc-wasm. A new verdict replaces its
race's row here (its frame in the commit message); git keeps the old ones.

| race | size | `--no-liftoff` | defaults | kava-compiler |
|---|---|---|---|---|
| fib | F(740,000) | 26.70 s vs 60.62 s, 56% faster | 23.68 s vs 104.81 s, 77% faster | bbfef558 |
| nibble | 21,000 rounds | 4.86 s vs 10.98 s, 56% faster | 5.04 s vs 17.47 s, 71% faster | c8011c84 |
| squares | 400 maps | 5.10 s vs 9.90 s, 48% faster | 4.88 s vs 11.58 s, 58% faster | c8011c84 |
| city | 1,000 days (middle) | 2.28 s vs 4.15 s, 45% faster | 2.35 s vs 5.18 s, 55% faster | c8011c84 |
| bank | 110,000,000 transfers | 29.26 s vs 54.56 s, 46% faster | 28.37 s vs 68.76 s, 59% faster | c840fd6d |
| rocco | 60,000 rounds | 1.17 s vs 0.87 s, 34% slower, inside the spread | 1.15 s vs 1.51 s, 24% faster, inside the spread | c840fd6d |

- **city** runs at its middle size, which carries roc-wasm's start-up; its
  full size waits on kava-wasm freeing records and arrays.
- **rocco**'s `--no-liftoff` gap moves with the prod box's contention at
  about a second a run; its exact count is unchanged across the recent
  commits. roc-wasm's SIMD explains none of it (rewriting its loop as
  scalar left its time unchanged).
- **bank**'s margin holds two costs Roc's original pays by its own design
  (re-inserting accounts in its Dict; U64 multiplies through a 128-bit
  helper on wasm32): benchmark_races/bank/README.md's audit.
