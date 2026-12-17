# The rocco race

A float race: a frame of a game's 3D math from Rocco, Braeden Foster's game
engine ([rocco-engine](https://github.com/Pixelsprout/rocco-engine), in Roc
with an Odin host), in doubles. NODES poses (63) in a binary tree, node i's
parent node (i - 1) // 2, and POINTS points (1,000), point j in node
j % NODES's space. A frame turns each node's local rotation by its spin and
normalises it (A), composes every world pose from its parent's (B), takes
`between` from each node's position's direction to its turned axis (C),
and moves every point to the world (D). The checksum is the sum, over
every frame, of each `between`'s four components and each world point's
three, times a million, truncated. Every operation is `+ - * /`, a
square root or an absolute value, each exact or rounded the same way by
IEEE, so every contestant prints it bit for bit. It came from
roc-js-interpreter (its benchmark_races/rocco/README.md has the history,
rocco.js, the x86 races and the audit of 2026-12-06); this folder holds the
wasm race's own record.

| here | what |
|---|---|
| `benchmark_kava_programs/rocco.kava` | the kava contestant, a port of roc-js-interpreter's benchmark_roc_programs/rocco.roc with RoccoVector.roc, RoccoRotation.roc and RoccoPose.roc (Rocco's packages/linalg/ Vec3, Quat and Pose at b1194ae, in F64), a copy of its corpus program `oracles/wasm/extra/rocco.kava` (held to it byte for byte by run_wasm_race.shale) |
| `benchmark_roc_programs/rocco_wasm.roc`, `RoccoVector.roc`, `RoccoRotation.roc`, `RoccoPose.roc` | the Roc contestant: rocco.roc's definitions byte for byte, its `main!` made `race_bytes` on wasm_platform/, and its three Rocco files byte for byte (benchmark_races/README.md, "What is where") |
| `benchmark_races/wasm_race_contestants.shale` | the RACES entry (`40 63 1000`, `3000 63 1000`, `60000 63 1000`) and `ROCCO_CHECKSUMS`, the oracle |

    shale benchmark_races/run_wasm_race.shale race=rocco size=small    # a check
    shale benchmark_races/run_wasm_race.shale race=rocco size=middle   # 3,000 rounds: a provisional verdict, until the full size

The port compiles since item loans part B landed (master d9133a7f). The
corpus copy runs at `2 63 1000` in scripts/wasm_programs_compare.shale.

The sizes are the run's three arguments, ROUNDS, NODES and POINTS, in
rocco.roc's order, so no compiler knows them before the run; with none,
the run is the full size.

| size | arguments | checksum |
|---|---|---|
| small | `40 63 1000` | -27649710216 |
| 300 rounds, the middle size before value records | `300 63 1000` | -205615632042 |
| middle, roc-js-interpreter's medium | `3000 63 1000` | -2182098052971 |
| full | `60000 63 1000` | -42564921633626 |

**The oracle** is node over the port's strip (each run prints
`ROUNDS rounds of NODES nodes and POINTS points`, then `checksum N`),
run on 2026-12-17 at roc-js-interpreter's three sizes, named as it names them. At 40 and 300 rounds the checksums are the ones roc-js-interpreter's
rocco.js and rocco.roc printed (-27649710216 and -205615632042, its README),
and at 1, 40 and 300 rounds and at `5 10 37` and `7 1 5` the strip's output
is rocco.js's, byte for byte (rocco.js's constants set to each size). The medium and full checksums were checked independently too: roc-js-interpreter's rocco.js, run by node from its own folder with ROUNDS set to 3,000 and 60,000, prints the same two. rocco.js differs from rocco.roc only where the checksum can't see it (a reused array of draws, worlds that share the locals' objects until a frame overwrites them, Math.trunc of a number for `to_i64_wrap`), and its checksum equals the Roc's at 40 and 300 rounds.
Before part B, kava_strip refused the port, so the first oracle was
made from a copy with each of its 8 pose loans replaced by a held pose,
the 8 reads written back into the strip text; the port's own strip, once
it compiled, printed the same at every size above, and so did kava-wasm.
Both contestants must print the checksum's two lines exactly, every run.

**The full size waits on memory.** kava-wasm hands back none of the
records a routine returns (the discovery of 2026-12-17: Escapes is one
class per program, and `rotationRotate(points[j], ...)` puts the scene's
items in the helpers' class), and an overwritten pose in `locals[i] = ...`
and `worlds[i] = ...` isn't freed either. So kava-wasm's memory grows
about 1 MiB a round: node's peak was 91 MiB at 40 rounds, 355 MiB at 300,
1,066 MiB at 1,000, 2,080 MiB at 2,000, 3,096 MiB at 3,000 and 3,603 MiB at 3,500, and
at 4,500 the module stops, `kava: out of memory: the heap can't grow past
what wasm32's memory holds` (/usr/bin/time's maximum resident size, `--no-liftoff`, 2026-12-17; the race's own peaks agree).
roc-wasm's peak is 53 MiB at every size, 60,000 rounds included. The middle
size was 300 rounds then (kava-wasm's peak 355 MiB): the prod box, where
verdicts are timed, also serves a live site, so no run there takes
gigabytes.

**Since value records (master a5fc66a6)** the vectors, rotations and poses a
routine returns are wasm values, not blocks (wasm/lowering/value_records.ml),
and only a pose stored into the locals or the worlds is a block: about 41
KiB a round, kava-wasm's memory 128 MiB after 3,000 rounds (16 MiB after
300; its memory's size after the run, this box, 2026-12-17), node's peak 172
MiB at 3,000 (the race's own peak, box=here; roc-wasm's 53 MiB). **So the middle
size is roc-js-interpreter's medium again, 3,000 rounds.**

**Since inline arrays (value records' phase 2, rule 6 of
wasm/lowering/value_records.mli)** the locals and the worlds hold each pose
as its seven numbers in the array's own memory, and `locals[i] = ...` writes
them in place: a frame allocates nothing. kava-wasm's memory is 0.5 MiB after
3,000 rounds and after 60,000, node's peak 50 MiB at both (roc-wasm's 53
MiB), so **the full size, 60,000 rounds, runs**: box=here (2026-12-17),
medians of 3, kava-wasm 1.29 s against roc-wasm's 0.71 s under
`--no-liftoff`, and 1.24 s against 1.36 s under node's defaults (inside the
spread); at 3,000 rounds 0.18 s against 0.13 s, and 0.15 s against 0.16 s.
The verdict is the prod box's.

**The middle size is mostly roc-wasm's start-up.** roc-wasm's module is 22
KB and kava-wasm's 29 KB, so neither side's compile is a large share, but
roc-wasm's whole run at 300 rounds is 0.13 s, about 0.12 s of it the
process's start (its time at 1 round). So the middle verdict understates
the gap; each is read beside the per-round figure (below), and the full
size is the honest verdict.

## A first timing, on this box (2026-12-17, not the verdict)

`run_wasm_race.shale race=rocco size=middle box=here` (Roc 0.1.0_RC1,
node v22.23.2, steal at most 0.3%), a warm-up and 3 rounds each, every
run matched. Medians of 3:

| rounds | flags | roc-wasm median (spread) | kava-wasm median (spread) | ratio |
|---|---|---|---|---|
| 300 (the middle) | `--no-liftoff` | 0.13 s (9.2%) | 0.48 s (19.3%) | kava-wasm 3.66x slower |
| 300 (the middle) | defaults | 0.12 s (31.4%) | 0.40 s (42.3%) | kava-wasm 3.36x slower |
| 3,000 (an earlier middle, at b9e5ffcf) | `--no-liftoff` | 0.14 s (45.8%) | 2.85 s (22.4%) | kava-wasm 20.06x slower |
| 3,000 (an earlier middle, at b9e5ffcf) | defaults | 0.15 s (4.7%) | 2.77 s (1.5%) | kava-wasm 18.72x slower |

Past the start-up the gap is wider: roc-wasm ran 60,000 rounds in 1.08 s
(about 16 µs a round), kava-wasm about 0.9 ms a round (its 3,000-round
median less its 40-round time, over 2,960 rounds). Roc allocates nothing in
a frame; kava-wasm allocates every record a routine returns, over 8,000 a
round, and grows its memory to 3,096 MiB doing it at 3,000 rounds. The verdict is the prod
box's (docs/RACES.md), not yet run.

## The fair-fight audit (2026-12-17)

`rocco.kava` against `rocco.roc` and the three Rocco files, line by
line. The port started from roc-js-interpreter's draft
(`parked/rocco-kava-draft`, a port of rocco.js) and the frame
ITEM_LOANS.md sketches, and was moved to the Roc.

**Removed: the kava program moved to the Roc's shape.**

1. **The scene's numbers.** rocco.js draws into one 15-slot array it reuses; rocco.roc's `draws(seed, count)` makes a fresh list of `count` numbers and the seed after, 15 for each node and 3 for each point, read by `vector_at`. The port has `draws` and `vectorAt`, so it makes the same lists.
2. **The sizes and the frame's arguments.** rocco.js's sizes are constants; the port reads all three from the arguments, as rocco.roc's `size_given` does, and the frame takes the scene, `nodes` and `points`, as Roc's `Fixed`.
3. **The worlds start as the locals' values,** as rocco.roc's `$worlds = made.locals`; rocco.js pushes the same objects into both arrays. (A frame writes every world before it reads one, so only the length matters.)
4. **The names and the records.** Roc's: a pose is `{ position, rotation }` (rocco.js's `pos` and `rot`), and each routine is its module's name and its own (RoccoVector.add is `vectorAdd`, RoccoRotation.multiply `rotationMultiply`). `between`'s norm is split as RoccoRotation.roc splits it, `crossedSquared` the first three terms of the one left-to-right sum, so the additions keep their order.
5. **The checksum is an i64,** Roc's `to_i64_wrap` of the sum times a million (kava's `toI64(Math.trunc(...))`); rocco.js prints a number.

**Checked the same, nothing to change:** every routine the race calls
(`add`, `scale`, `dot`, `cross`, `length`, `normalize`; `multiply`,
`between`, `rotate`; `compose`), every expression and its order; the
quaternion normalise, `normalized_turn`, the one routine that isn't
Rocco's; the seed, the multiplier, the modulus and `unit_of`; the order of
the scene's draws and of the four lists' appends; the frame's four loops
and their order; the parent's index, `divTrunc(i - 1, 2)` against Roc's
`(i - 1) // 2` of a U64; `j % nodes`; each sum, term by term in Roc's order
(`sum + turn.x + turn.y + turn.z + turn.w`); each frame's sum starting at
0 and added to the total; the two lines printed at the end.

**Different, forced: disclosed.** None is the program's algorithm.

1. **Records are heap values in kava, values in kava-wasm where nothing can tell.** Rocco's records are unboxed in Roc (in registers, on the stack, in a list's own memory); kava's are records with identity (it has no value marker, x86/ALLOCATION.md in roc-js-interpreter). kava-wasm keeps a record type no program use can tell from a copy as wasm values (wasm/lowering/value_records.ml: no field written, no `===`, every use on an allow-list), in locals, parameters, multi-value results and an array's own memory, as Roc does; Vector, Rotation and Pose are such types here, so neither side allocates in a frame. Until value records (2026-12-17) kava-wasm allocated each record a routine returned, over 8,000 a frame.
2. **The frame reads its poses through four small routines.** A loan stands only as an argument to a `lent` parameter (ITEM_LOANS.md, R5a: no `const w = lent xs[k]`), so each step's pose reads go into a routine of their own: `turned` (A), `copied` (B's first world), `worldTurn` (C) and `movedPoint` (D), each the Roc's expression for that step. Roc binds `local` and `world` with `item_at` and its LLVM build inlines everything; whether kava-wasm's calls cost is not measured. C's routine answers the turn, not its components' sum, so the frame adds them to `sum` in the Roc's order.
3. **Copies are written out.** Roc copies a pose's values wherever it puts one: `worlds[0]` from the locals, a local's position into its turned pose, and the worlds' first copy of the locals in the first frame. kava must store a new value (ITEM_LOANS.md, A1), so `copied` and `turned` build the copies field by field. ITEM_LOANS.md sketches `{ ...local.pos }`, but kava-wasm refuses a spread in an object (`not compiled yet`), so the fields are written out: the same values. The worlds' first copy is made before the first frame, one pose at a time, where Roc copies the list once in the first frame.
4. **In place: `inout`.** Roc's frame takes the locals and worlds in a record and hands them back, each the one reference to its list, so `List.set` writes in place; kava's takes them `inout` and stores in place. The scene is lent.
5. **Integers.** kava's are i64, every overflow checked; Roc's are U64, its arithmetic checked too. Only the scene multiplies (`seed * 16807`, below 2^46); a frame's integer work is its counters, `(i - 1) // 2` and `j % nodes`.
6. **The routines the race doesn't call** (`subtract`, `negate`, `lerp`, `conjugate`, `from_yaw`, `from_axis_angle`, `relative`, the constants) and the three files' expects are not ported; Roc's build drops what `main!` doesn't reach.
7. **The arguments' error paths.** With none, Roc crashes with its usage line; kava runs the full size, as city's and bank's ports do. kava reads each size with `toI64(Number(...))`, so it accepts `1e3`, `0x10` and spaces around the digits, which Roc's `U64.from_str` refuses, and a fraction traps where Roc crashes. A size below 1, a negative one included: Roc crashes (`U64.from_str` refuses a negative); typed kava can't exit, so it prints the usage line and runs no frame. The race always gives three plain whole numbers, so only error paths differ.
8. **Index checks.** Roc's `item_at` crashes on a miss, kava's read traps; both check every read. A loan keeps the read's bounds test (ITEM_LOANS.md, "Cost").
9. **Floats.** Both are F64; `Math.sqrt` and `F64.sqrt` are wasm's `f64.sqrt`, `Math.abs` and `F64.abs` its `f64.abs`, and wasm has no fused multiply-add. **Roc's wasm32 build uses simd128; kava-wasm's doesn't.** In roc-wasm's module (wasm-dis, 2026-12-17) the whole race is inlined into one function, which holds 70 `f64x2` arithmetic instructions (35 `mul`, 21 `add`, 14 `sub`), with 45 `v128` loads and stores and 13 shuffles, beside 449 scalar `f64` ones: LLVM's vectoriser pairs lanes of the vector math, as its x86 build did with AVX2. Which loops the pairs sit in was not traced. kava-wasm's module has no `v128` instruction. Each `f64x2` lane rounds as its scalar twin does and none is fused (no relaxed-SIMD), so the checksums agree; it is Roc's compiler's own speed-up, part of the race, and a cost to kava.
10. **Output.** kava prints each line with `console.log`; Roc answers its bytes at the end. Two lines, so neither costs.
