# The races

Each race is one kava program compiled two ways and run as wasm under
node: `kava-wasm`, this compiler's module (commands/kava_to_wasm.exe),
against `roc-wasm`, Roc's module of the program's Roc port. The races are
nibble, fib and squares; the contestants are in benchmark_kava_programs/ and
benchmark_roc_programs/, the script and host in benchmark_races/
(benchmark_races/README.md says where each came from). `benchmark_races/run_wasm_race.shale` runs one:

    shale benchmark_races/run_wasm_race.shale race=nibble             # the full size: the verdict
    shale benchmark_races/run_wasm_race.shale race=nibble small=true  # the small size: a check, no verdict

## The method

- **One host, one engine, the same arguments.** Both modules run as
  `node --no-liftoff benchmark_races/wasm_race_host.mjs <module> <numbers>`, under
  checks/wasi_host.mjs's WASI, argument 0 the same string for both, then
  the race's numbers, so nothing of the race is known when either compiler
  compiles it. `--no-liftoff`: V8 optimizes a wasm function only at its
  next call, and LLVM inlines Roc's hot loops into functions called once,
  so under default tiering Roc's hot loop would stay in V8's baseline
  compiler while ours was optimized.
- **Timed on core 1, from outside.** Each run takes the box's timing lock
  (Shale's `timing = true`: core 1, every other `shale` moved to core 0,
  core 1 quiet first), at nice 0, timed start to exit, with its CPU time
  and peak memory beside.
- **The box's health, measured around every run:** the hypervisor's steal
  at most 3%, other processes' share of core 1 at most 5%, the load
  average at most 3.00. A run past a bound is tried again up to twice,
  then the timing stops.
- **A warm-up round, discarded, then 3 rounds,** the two contestants
  taking turns within each round.
- **The verdict is the median of the 3 wall times.** Every run's output
  must be the race's oracle exactly (nibble's lines from its count; fib's
  sha256 at the full size, else BigInt's; squares' stored totals). When the
  medians' gap is no wider than the wider spread, the verdict says so.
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
both medians with their spreads; the verdict in words.

## Verdicts

None yet.
