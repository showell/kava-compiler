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
| `benchmark_kava_programs/rocco.kava` | the kava contestant, a port of roc-js-interpreter's benchmark_roc_programs/rocco.roc with RoccoVector.roc, RoccoRotation.roc and RoccoPose.roc (Rocco's packages/linalg/ Vec3, Quat and Pose at b1194ae, in F64) |
| the Roc contestant | not built yet: rocco.roc and its three files with a wasm wrapper, as bank_race_wasm.roc is bank_race.roc's |

**It doesn't compile yet.** kava refuses its first index read of the
pose arrays, `turned(lent locals[i], ...)`: `an item read of a { position:
..., rotation: ... }[] would share the item, which can change` (line 231).
It waits on item loans part B (docs/ITEM_LOANS.md), the loan
`f(lent worlds[k])`, and so on its parts A1 and A2. "What still blocks
it", below, lists everything.

The sizes are the run's three arguments, ROUNDS, NODES and POINTS, in
rocco.roc's order, so no compiler knows them before the run; with none,
the run is the full size.

| size | arguments | checksum |
|---|---|---|
| small | `40 63 1000` | -27649710216 |
| medium | `3000 63 1000` | -2182098052971 |
| full | `60000 63 1000` | -42564921633626 |

**The oracle** is node over the port's strip (each run prints
`ROUNDS rounds of NODES nodes and POINTS points`, then `checksum N`),
run on 2026-12-17 at roc-js-interpreter's three sizes, named as it names them. At 40 and 300 rounds the checksums are the ones roc-js-interpreter's
rocco.js and rocco.roc printed (-27649710216 and -205615632042, its README),
and at 1, 40 and 300 rounds and at `5 10 37` and `7 1 5` the strip's output
is rocco.js's, byte for byte (rocco.js's constants set to each size). The medium and full checksums were checked independently too: roc-js-interpreter's rocco.js, run by node from its own folder with ROUNDS set to 3,000 and 60,000, prints the same two. rocco.js differs from rocco.roc only where the checksum can't see it (a reused array of draws, worlds that share the locals' objects until a frame overwrites them, Math.trunc of a number for `to_i64_wrap`), and its checksum equals the Roc's at 40 and 300 rounds.
kava_strip refuses the port until part B, as typing does, so the strip was
made from a copy of the port with each of its 8 pose loans
(`lent locals[i]` and the like) replaced by a held pose of its own, then
the 8 reads written back into the strip text; the strip of the port
itself will be that text, since strip mode deletes `lent`
(ITEM_LOANS.md, "The targets").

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

1. **Records are heap values in kava.** Rocco's records are unboxed in Roc (in registers, on the stack, in a list's own memory); kava's are records with identity (it has no value marker, x86/ALLOCATION.md in roc-js-interpreter), and kava-wasm allocates each one a routine returns: 8 for each point moved (`rotationRotate`'s 7 and the last add), over 8,000 a frame. Roc allocates nothing in a frame.
2. **The frame reads its poses through four small routines.** A loan stands only as an argument to a `lent` parameter (ITEM_LOANS.md, R5a: no `const w = lent xs[k]`), so each step's pose reads go into a routine of their own: `turned` (A), `copied` (B's first world), `worldTurn` (C) and `movedPoint` (D), each the Roc's expression for that step. Roc binds `local` and `world` with `item_at` and its LLVM build inlines everything; whether kava-wasm's calls cost is not measured. C's routine answers the turn, not its components' sum, so the frame adds them to `sum` in the Roc's order.
3. **Copies are written out.** Roc copies a pose's values wherever it puts one: `worlds[0]` from the locals, a local's position into its turned pose, and the worlds' first copy of the locals in the first frame. kava must store a new value (ITEM_LOANS.md, A1), so `copied` and `turned` build the copies field by field. ITEM_LOANS.md sketches `{ ...local.pos }`, but kava-wasm refuses a spread in an object (`not compiled yet`), so the fields are written out: the same values. The worlds' first copy is made before the first frame, one pose at a time, where Roc copies the list once in the first frame.
4. **In place: `inout`.** Roc's frame takes the locals and worlds in a record and hands them back, each the one reference to its list, so `List.set` writes in place; kava's takes them `inout` and stores in place. The scene is lent.
5. **Integers.** kava's are i64, every overflow checked; Roc's are U64, its arithmetic checked too. Only the scene multiplies (`seed * 16807`, below 2^46); a frame's integer work is its counters, `(i - 1) // 2` and `j % nodes`.
6. **The routines the race doesn't call** (`subtract`, `negate`, `lerp`, `conjugate`, `from_yaw`, `from_axis_angle`, `relative`, the constants) and the three files' expects are not ported; Roc's build drops what `main!` doesn't reach.
7. **The arguments' error paths.** With none, Roc crashes with its usage line; kava runs the full size, as city's and bank's ports do. kava reads each size with `toI64(Number(...))`, so it accepts `1e3`, `0x10` and spaces around the digits, which Roc's `U64.from_str` refuses, and a fraction traps where Roc crashes. A size below 1, a negative one included: Roc crashes (`U64.from_str` refuses a negative); typed kava can't exit, so it prints the usage line and runs no frame. The race always gives three plain whole numbers, so only error paths differ.
8. **Index checks.** Roc's `item_at` crashes on a miss, kava's read traps; both check every read. A loan keeps the read's bounds test (ITEM_LOANS.md, "Cost").
9. **Floats.** Both are F64; `Math.sqrt` and `F64.sqrt` are wasm's `f64.sqrt`, `Math.abs` and `F64.abs` its `f64.abs`, and wasm has no fused multiply-add. Whether Roc's wasm32 build uses simd128 (its x86 build vectorised the point loop with AVX2) is to be checked when its contestant is built.
10. **Output.** kava prints each line with `console.log`; Roc answers its bytes at the end. Two lines, so neither costs.

## What still blocks it

1. **Typing: the 8 loans of a pose.** Lines 231, 233, 235 (two), 238 and 242 in `frame`, and 271 and 272 in `main` (`lent made.locals[i]`): an index read of a `Pose[]`, refused today (LANGUAGE.md, section 2.6). Lifted by item loans part B, which rests on A1 and A2. Each root is held, as B requires: `locals` and `worlds` are `inout` parameters, `given` a `lent` one, `made` an `own const`. The loans of `given.spins[i]`, `given.axes[i]` and `given.points[j]` (records of numbers) are accepted today.
2. **A1, when it is built,** judges every store into a held value; the port is written for it (every stored value is a literal of numbers or a call declared `): own`, as ITEM_LOANS.md's "What a pose-tree port needs" lists), but that can't be checked until A1 exists.
3. **Nothing else in the front end, the types, ownership or wasm.** With each pose loan replaced by a held pose of its own, the copy passes kava_strip and kava_to_wasm (kava-compiler 12ec12c6), and its wasm module prints what node prints over its strip.
4. **Memory, the full size: not a refusal.** That copy's module peaked at 93 MB at 40 rounds and 468 MB at 400 (/usr/bin/time, node `--no-liftoff`): about 1 MB a frame, since kava-wasm frees none of the records the routines return (the discovery of 2026-12-17: Escapes is one class per program, and `quatRotate(points[j], ...)` puts the scene's items in the helpers' class). So 3,000 rounds would come near wasm32's 4 GiB and 60,000 can't run. Lifted by kava-wasm's frees of a call's result (or returning small records without the heap), not by loans; the overwritten poses in `locals[i] = ...` and `worlds[i] = ...` must be freed at the store too.
