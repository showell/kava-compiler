# The plan: porting the VM to OCaml

The director's call (2026-12-11): port the VM next, before the rest of
kava's middle layers, "transpiling UP from the bottom layers before
continuing down". The VM runs plain JavaScript (a kava program is stripped
to JavaScript first), so it needs only the front end, which is ported and
hand-owned (docs/PLAN.md). This doc plans the port of roc-js-interpreter's
bytecode compiler and VM, the way docs/MIDDLE.md plans the middle: units,
oracles, the probe, transpile or hand-write per unit, risks, and the order
of lanes. It writes no port code.

The standing decisions it follows: the VM is ported **as is** (its design
is not changed in the port; improvements come after the cutover); the
playground's programs are preserved; the OCaml VM is held to the canvas
golden logs and to the plain-JavaScript corpus against node; the Roc VM
stays unchanged. The method is the front end's: transpile, match the
oracle byte for byte, cut over, improve by hand.

Everything below was read at roc-js-interpreter 4ed59954 (the oracles'
commit then; they are at f7166ccb now, oracles/vm/MANIFEST) and
kava-compiler a396c5a, but where a section says otherwise.
**History.** The transpiler (transpiler/), port/ and generated/ that this
doc names were deleted with the scaffolding at f490236, as were the
probes (scripts/probe_kava.shale) and scripts/transpile.shale; they stay
in git history. Where this doc speaks of them in the present, it records
the lane that used them.

**Where the VM lives now.** The modules the transpiler wrote (Heap,
Inspect, ValueRules, Bytecode, Compile, ArrayRules, CollectionRules,
StringRules, BuiltinRules, Canvas, Collector, Events, Machine,
Instructions, Vm; and BytecodeLines, the printer, until S8) were cut over
from generated/ to `vm/`, their own dune library `vm`, at
roc-js-interpreter f7166ccb, their bodies unchanged but for what the
middle's regenerated tree types required (Compile matches
`Patterned { items; rest }` by field; Node's global names moved to
vm/node_globals.ml). Beside them, written by hand since, each behind an .mli:
vm/text_value.ml (a string's value), vm/run_status.ml (how a run stands,
its transitions, and the one refusal exception), vm/heap_store.ml (the
cells and the free list, the allocator and the sweep),
vm/builtin_arguments.ml (a builtin's arguments), and vm/machine.mli, which
makes the machine abstract. They are hand-owned now and read the hand Ast alone
(lane 7, done: Compile reads `Ast.program`, and the VM's data holds the
hand Ast's operators, forms, function definitions, expressions, property
patterns and library). vm/dune's library depends on `roc` and `compiler`
only, and gate 1 fails if any file under vm/ names `Roc_shaped`
(docs/GATES.md, "1. Build"). The bytecode oracle (`.dump`) retired with
its printer; what holds the compiler now is the end-to-end compare and the
places oracle, `.places` and `.canvas-places` (docs/GATES.md, "The
bytecode oracle retired at the VM cutover's S8" and "The places oracle
and its compare").

## 1. The pipeline

```
text -> Lexer, Parser, Resolve (hand OCaml) ---> Ast.Program
     -> Compile.program -----------------------> Bytecode.Program, or
                                                 `unsupported (vm): ...`
     -> Vm.run! / Vm.start! + Vm.tick! ---------> effects to the host, then
                                                 Vm.Outcome (ending, counts)
          Machine: cells (Heap), stack, frames, handlers, events (Events),
          builtins, free list and collector (Collector), budgets, turtle
          Instructions: one handler an instruction; the value rules
          (ValueRules, StringRules, ArrayRules, CollectionRules,
          BuiltinRules) answer what the fast paths don't settle;
          Inspect formats console.log as node's util.inspect does
```

**The number slots: numbers on the value stack are unboxed.** A
`Heap.Number of float` costs 4 words (the constructor's block and the
float's box), so the machine (vm/machine.ml) keeps a `float array`,
`numbers`, beside the value stack, the same length and indexed the same.
A slot holding a number unboxed holds a private mark, `unboxed_number_mark`,
in the value stack, and its float sits in `numbers` at the same index.
`numbers`' slot under an unmarked slot holds nothing anyone reads. The
mark is made in machine.ml and no reader gives it out.

- **Writing unboxed.** `pushed_number` (Push_number), the slot copies
  (`slot_pushed`, `slot_stored`, `local_set`), the stack moves
  (`duplicated`, `duplicated_pair`, `swapped`, `rotated`, `nipped`) and a
  return's value (`frame_returned`) copy a slot's value and float together,
  so a marked slot stays marked.
- **The number operations.** `numbers_combined` (`+ - * /`, the four
  comparisons, `===` and `!==` on two numbers), `local_number_stepped`
  (`++` and `--` on a local) and `index_at` (an array read's key) read
  their operands' floats from `numbers` and write their answers there. They
  build no Heap.value; a comparison's answer is one of two shared Boolean
  values. Each answers false, with the machine untouched, when it does not
  apply, and Instructions takes the general path.
- **Box on first read.** Every other reader goes through `stack_value`
  (value_at, slot_value, top_values and the rest). It boxes a marked slot
  into a `Heap.Number` and writes the box back over the mark, so a slot is
  boxed at most once and no reader outside machine.ml sees the mark. The
  collector's roots skip marked slots without boxing them.

**Why the fast path lives in machine.ml.** The VM builds in dune's dev
profile, which compiles every module with `-opaque`, so ocamlopt inlines
nothing across modules. A float passed to or given by another module's
function is boxed, F64.plus included. So the float work stays in the
compilation unit that owns the arrays, and no float crosses a call:
operands are let-bound from `numbers` and answers are written straight
back to it, both of which ocamlopt keeps unboxed.

**The value rules stay the one home of every operator's meaning.** The
fast path computes only what IEEE arithmetic and comparison define the
same way (OCaml's float operators: NaN equals nothing, -0 equals 0).
Value_rules.binary and arithmetic, is_strictly_equal and index_of remain
the definition. `%`, `**`, the bitwise operators and anything that is not
two numbers take the general path unchanged. compare_numbers, the VM
oracles and test/test_number_slots.ml (a random walk held to a model stack
of plain values, floats compared to the bit) hold the two to the same
answers.

**The host sits outside the machine.** `Canvas.Host` (Canvas.roc:80) is a
record of four effectful functions, `emit!` (each effect, a log line among
them, as the program makes it), `pointer!`, `key!` and `collected!`. It is
an argument of `Vm.run!`, `start!` and `tick!` (Vm.roc:123-191), never a
field of the machine. Three hosts exist, each in an app:

| Host | App | What it does | Port |
|---|---|---|---|
| js-vm's | JsVm.roc (110 lines) | prints each log as it is made; a canvas builtin crashes (the core library has none) | a hand OCaml driver |
| the recording host, js-canvas | JsCanvas.roc (207) | every effect and every read a line, `frame <n> <t>` before each tick, keys and clicks from arguments | a hand OCaml driver |
| the page's | JsApp.roc (155), on js/wasm's platform | hands each line to the page's JavaScript | not ported (choice 6) |

**The VM's Roc modules** (js/roc, line counts at the pin):

| Module | Lines | What it is |
|---|---|---|
| Heap | 625 | values, cells, the Map and Set tables, the free list |
| Inspect | 685 | console.log's formatting (node's util.inspect) |
| ValueRules | 1,200 | JavaScript's value rules: operators, conversions, property reads, messages |
| Bytecode | 516 | the instruction set and the compiled program's shape |
| Compile | 1,789 | the bytecode compiler: frames, boxes, jumps, finally |
| Canvas | 468 | the canvas library: effects, their lines, the turtle, the host's type, the rails |
| Collector | 172 | mark from the roots, sweep onto the free list |
| Events | 343 | the event queue and its virtual clock |
| Machine | 415 | the machine record, the stack's moves, lending cells to the rules |
| ArrayRules | 345 | arrays' methods |
| CollectionRules | 293 | iteration, Maps' and Sets' methods |
| StringRules | 397 | strings' methods |
| BuiltinRules | 603 | the globals and builtins that call nothing back |
| Instructions | 995 | each instruction's handler |
| Vm | 1,426 | the loop, dispatch, calls, callbacks, the session |
| **all 15** | **10,272** | |

Beside them, apps: JsVm 110, JsCanvas 207, JsDump 221 (the bytecode
dumper), JsApp 155 (the page), JsMachineSize 36 (a check of the Roc
machine's inline size). Successors (206) and InstructionSamples (242) are
in the js package for x86 and wasm, not the VM. NumberText (116) is part of
the front end and already hand OCaml (front_end/number_text.ml).

The js package exposes Bytecode, Compile and ValueRules but not Vm, Heap or
Machine (js/roc/main.roc), and no kava module imports the VM, so
roc-types on kava/roc/Kava.roc types none of Vm's modules. The probe reads
js/roc/JsCanvas.roc instead (section 4).

## 2. The port units

Grouped by the import graph, lowest first; each depends only on the units
above it and the front end (Ast, NumberText).

| Unit | Modules | Lines | Depends on |
|---|---|---|---|
| V1 values | Heap 625, Inspect 685, ValueRules 1,200 | 2,510 | Ast, NumberText |
| V2 compiler | Bytecode 516, Compile 1,789 | 2,305 | Ast, V1's ValueRules (messages, `line_note`) |
| V3 value rules | ArrayRules 345, CollectionRules 293, StringRules 397, BuiltinRules 603 | 1,638 | V1 |
| V4 machine | Canvas 468, Collector 172, Events 343, Machine 415 | 1,398 | V1, V2's Bytecode |
| V5 execution | Instructions 995, Vm 1,426 | 2,421 | all above |
| V6 drivers | js-vm, js-canvas, js-dump as OCaml executables (from JsVm 110, JsCanvas 207, JsDump 221) | 538 of Roc | V5 |

V2 matters beyond the VM: js-x86 and js-to-wasm both run `Compile.program`
on kava's tree and lower its bytecode (docs/MIDDLE.md, section 6), so V2 is
on the path of both backends whatever becomes of the VM.

**The tree the VM reads.** Compile reads Ast. The middle reads the
Roc-shaped tree through the converter (docs/MIDDLE.md, "The Roc-shaped
tree": `Roc_shaped_ast`, `Roc_shaped_parser`, held 1365 of 1365 by gate 3),
so the transpiler learns no reshaping rule. The probe ran that way, and Ast
came through with no refusal. The other road is Compile over the hand Ast,
which needs the cut_over_shapes rules for Ast's reshaping (options, lists,
renamed fields) or a hand-written Compile. **Decided: the Roc-shaped
tree** until the VM's cutover (lane 7), when the VM's reads of it become
the hand Ast's, by hand (section 8, choice 1).

## 3. The oracles

**What exists in roc-js-interpreter, all of it today's gates there:**

| Oracle | Programs | What it holds |
|---|---|---|
| js/oracle.shale | js/tests: 72 programs, each against node 22 (timers on node_clock.cjs's virtual clock), plus the playground's 9 console programs; js/tests/refused: 103, each naming js-vm's last line | stdout and exit code, byte for byte; `collect=every` reruns them collecting at every allocation |
| js/canvas.shale | the playground's 9 canvas programs against playground_canvas_goldens/*.log (16 to 1,024 lines, frames, keys and clicks from goldens.txt); js/tests/canvas_rails: 6 programs that must stop with a named budget | every effect and read, in order, and the exit code |
| js/dump.shale | js/dump/loop.js against loop.txt (36 lines) | Compile.program's bytecode for one program |
| js/heaps.shale | js/tests and js/heaps (5) | js-vm's `--counts` line: steps, cells, live cells, collections (a report, not held) |
| js/controls.shale, js/probes.shale | js/controls (9), js/probes (6) | Roc's allocations a pass, and the slope of a write's cost: Roc's own copying, nothing a port inherits |

**The playground's programs** (js/playground_list.shale): 20 in all, 2
`kava` (stripped by kava, then run), **9 `console`** (held to node) and
**9 `canvas`** (held to their logs); garbage_collection_heard is a canvas
program, held to its log. That list is the requirement (section 8,
choice 9). The 2 kava programs' stripped JavaScript is already an oracle here
(oracles/middle/programs/playground_kava_programs/*.strip.js), so the
OCaml VM can run them before the middle's U9 (KavaOutput) lands.

**Proposed: one refresh, `scripts/refresh_vm_oracles.shale`, writing
`oracles/vm/` from the Roc commands, never from node** (js-vm agrees with
node by roc-js-interpreter's own gate; a gate here that runs no node is
cheaper and steadier). Built with roc-js-interpreter's tools/roc_build.shale
as refresh_oracles.shale builds kava, refusing a dirty checkout, with a
MANIFEST (commit, build keys, watched files: js/roc's VM modules and the
front end's, counts, a digest). Staggered, each unit held as soon as it
exists:

| Oracle (format) | Written by | Holds | For |
|---|---|---|---|
| `vm-numbers 1` | a new printer app in oracles/roc (below) | ValueRules' arithmetic, bit operations and conversions, Math's functions and NumberText.text_for over a fixed table of operands | V1, before anything runs |
| `.dump` (retired at the cutover's S8) | js-dump on every corpus program | Compile.program's bytecode, js-dump's format, or the compiler's refusal | V2, until the cutover |
| `.places`, `.canvas-places` | oracles/roc/BytecodePlaces.roc (run by the places printer app, oracles/roc/PlacesDump.roc) on every input that compiles | the bytecode's places: each code's form and declarations, every placed instruction's `<line>:<column>`, the program's frame | V2, the backends' joins |
| `.out` | js-vm on every corpus and refused program, console playground program and stripped kava program | stdout and the exit code | V5, end to end |
| `.counts` | js-vm `--counts`, both schedules (`Doubling`, `--collect-at-every-allocation`) | start-up's cells and live cells (the builtins, before the first step), then the program's own steps, cells, live cells, collections: the allocator, the collector's schedule and its roots, exactly | V4, V5 |
| `.log` | js-canvas, as js/canvas.shale runs it | the canvas samples' logs (a copy of the goldens, checked equal at refresh) and canvas_rails' stops | V4's Canvas, V5, the drivers |

**The one exception to start-up on a line of its own:** a canvas
program that hears collections (`onCollect`) is told the heap's cells and
live cells with start-up's in them (Canvas.sweep, vm/machine.ml), since
that is what the program sees; so a new builtin moves such a log
(`garbage_collection_heard.kava.log`).

Beside the corpus, **this repository's own inputs**, `test_programs/vm-extra/*.js`,
for limits the corpus never reaches, each run as a console input (all its
outputs): `core-library-forward.js` (`forward(10)` on the core library, a
ReferenceError) and `callback-depth.js` (the 400-callback limit, which stops
a recursion through `forEach` at n = 200, where js/tests/56-call-depth.js
stops at 10,000 calls: the two limits print the same RangeError, so only
the depth logged before it tells them apart), and `text-aliasing.js` (a text
appended to while another name, an array, a Map key, an object field, a
closure or a template still holds an older version: vm/text_value.ml's
version rule, against Roc's VM, which copies at every append) and
`method_edges.js` (the string methods at their edges: empty texts, negative,
past-the-end and NaN positions, empty phrases, a text built by appends, and
multibyte text, ending at Roc's refusal of `toUpperCase` on it). Each input's first line says
what it holds; its outputs are under `oracles/vm/programs/vm-extra/`.

**Canvas programs have no `.dump`.** js-dump parses on the core library only
(JsDump.roc:34, `Parser.program_of(src, Core)`), and pointing it at the
canvas library is a change to roc-js-interpreter, which this repository
never makes. So the 9 canvas samples' and the 6 rails' compiles are held end
to end only, by their `.log`s in V5. Lane 2's bytecode printer took the
library as an argument (below), and its app wrote a `.canvas-dump` for
every canvas input too, as an oracle from the Roc side, until both
retired at the cutover's S8; every canvas input's `.canvas-places`
stays, and each must compile.

**The `vm-numbers 1` printer** is the one new Roc. A small app importing
js/roc/main.roc by path, as oracles/roc/FoundLines.roc imports kava's, and
ValueRules is exposed there. It prints, a line each, the operator and
operands as hex bits and the answer's bits and its text: `ValueRules.arithmetic`
for every binary operator over a grid of F64s (±0, NaN, ±Infinity, 2^31,
2^32, 2^53 + 1, 0.1, 1e21, 1e-7, the subnormals, and some ordinary
values), the bit operations and shifts, and NumberText.text_for of each
answer. Math's sin, cos, tan, atan, pow and sqrt are BuiltinRules', not
exposed; the printer either calls Roc's F64 methods directly (the same
calls BuiltinRules makes) or the package exposes BuiltinRules (a one-line
Roc lift). Decided: the direct calls, no lift (choice 3). The grid also
names the float details beyond Math's functions: `F64.fround` and
`to_f32_wrap` (Math.fround), `floor_to_i64_try` (ValueRules:740),
`floor_to_u64_try` (Inspect:612), `div_floor_by` (Canvas:384, the turtle's
heading) and remainder's fmod. **The risk of the direct calls:** the
printer repeats BuiltinRules' dispatch (BuiltinRules:299-336), so a change
to the method BuiltinRules calls would leave the printer behind with no
signal. So the printer's header lists each method it calls beside the
BuiltinRules line that calls it, and lane 3 adds a gate check that each of
those lines is still in BuiltinRules at the oracles' commit.

**The bytecode printer** (retired with the `.dump` oracle at the cutover's
S8; its places mode is now its own app, oracles/roc/PlacesDump.roc; this
paragraph is its history). js-dump is an app, which the transpiler doesn't
read. Its printing functions go into a printer module beside FoundLines
(`oracles/roc/BytecodeLines.roc`, a module, plus the app that calls it),
transpiled with V2 as AstLines was with the parser; the format stays
js-dump's, so js/dump/loop.txt holds it too. js-dump leaves out the places
(`Ast.Where`) an instruction carries for its messages; the end-to-end
outputs hold only a message's line. So, before the cutover reshaped
Compile, a second oracle was added for them: **the places oracle**,
`.places` and `.canvas-places`, written for every input that compiles by
oracles/roc/BytecodePlaces.roc (the printer app's `places` mode then,
PlacesDump.roc now) and held
by checks/compare_places.ml through the hand printer
checks/bytecode_places.ml (docs/GATES.md, "The places oracle and its
compare"). It prints each code's form, its declarations' places, each
instruction's own place and the program's frame; places nested in a
payload (Construct's callee, IterStart's and AppendSpread's source, the
Written origins, CheckDestructurable's property patterns) are not held
yet. It retires only when the backends' own oracles hold their joins. Decided: js-dump's
format (choice 2). **Its own agreement check:** the printer reprints
js-dump's format, so lane 2 adds a gate line, as the middle's found-printer
check does, that the Roc BytecodeLines app's output on every console input
is that input's `.dump` byte for byte (loop.txt alone is one program); until
then the risk is that the two printers drift apart.

**Not proposed: per-instruction heap traces.** The `.counts` lines hold
the allocator and the collector exactly, at no new Roc; a trace printer
would be a debugging aid for a mismatch, written then, not an oracle.

**The end-to-end proof**: the playground's 20 programs (9 console and 2
stripped kava to `.out`, 9 canvas to `.log`), the corpus (72 programs
and 103 refusals to `.out`, 6 rails to their stops, and every program's
`.counts` on both schedules) and the 4 extras, all byte for byte. The gate
checks that every program of the playground list the refresh read has its
oracle.

## 4. The probe (history: deleted at f490236)

`shale scripts/probe_kava.shale unit=vm` (committed with this doc, but as
committed it stops at the `=>` blocker below; the 176 refusals need the
uncommitted one-rule change it describes): the 15
modules and the Roc-shaped Ast, entries `Compile.program`, `Vm.run!`,
`Vm.start!`, `Vm.tick!`, `Vm.with_click`, `Vm.waits`, `Vm.standing`,
`Vm.cell_count`, `Vm.in_use_count` and `Canvas.line_of` (what js-vm and
js-canvas call), roc-types on js/roc/JsCanvas.roc. Two probe arguments
went into scripts/transpile.shale: `app=` (the app roc-types reads), and,
under another app, a context of only the cut-over modules the run imports
(JsCanvas reaches no AstLines, whose types the kava app gave). The probe
leaves kava's lines out of its scratch copy of port/ (the middle's entries,
`KavaOwnershipTypes.Place`).

**One blocker stops the whole run, before any module is translated:
effectful function types.** `Canvas.Host, Bytecode.Program, Vm.Settings =>
Vm.Outcome` doesn't parse (transpiler/checked_type.ml: "a comma list with
no ->"). Roc's `=>` is a function with effects; in OCaml every function may
have them, so the fix is to read `=>` as `->`, one rule in one place. With
that one change made in the working copy and reverted (it is transpiler
work, not this lane's), the probe ran in 10 s:

| Unit | Module | Refusals |
|---|---|---|
| | Ast (Roc-shaped) | 0 |
| V1 | Heap | 3 |
| V1 | Inspect | 15 |
| V1 | ValueRules | 34 |
| V2 | Bytecode | 0 |
| V2 | Compile | 6 |
| V3 | ArrayRules | 1 |
| V3 | CollectionRules | 2 |
| V3 | StringRules | 12 |
| V3 | BuiltinRules | 17 |
| V4 | Canvas | 7 |
| V4 | Collector | 0 |
| V4 | Events | 1 |
| V4 | Machine | 2 |
| V5 | Instructions | 11 |
| V5 | Vm | 65 |
| | **all** | **176** (V1 52, V2 6, V3 32, V4 10, V5 76) |

**By kind, most first** (each a rule in one place, as the middle's were):

| Kind | Count | Where | The rule needed |
|---|---|---|---|
| The tag `Unsupported` in several unions, one of them an option | 50 | every module but Bytecode, Collector, Events, Machine, CollectionRules | the middle's shared-tag kind: Canvas.effect_of's, Inspect.line_of's, Compile.program's and others' error unions; choose per union, not per tag name |
| A record shape no alias declares | 45 | Vm 39 (37 of them one shape, the array walks' `ArrayCall` record), Instructions 4 (`{ list, prev }`), Machine 2 (`{ free, length }`) | the middle's kind: a declared record per shape |
| Unread: F64 `/` and U64 `//` | 24 | BuiltinRules 8, Inspect 4, ValueRules 3, StringRules 3, Vm 3, Heap, Canvas, Events | division, which the front end and the middle never met (`0.0 / 0.0`, `1.0 / 0.0` for NaN and the infinities; `($low + $high) // 2`) |
| `==` on unions, Bool, List(U8), Try | 20 | Vm 11 (`Walk`, `[After, Before, Same]`), ValueRules 5, StringRules 3, Inspect 1 | derived equality for these, as the middle got for its unions |
| Method calls on I32, F32, Dec, Try | 11 | ValueRules 6 (`to_i32_wrap`, `shr_wrap`; `to_u64_try().map_err`), CollectionRules 2 (`is_ok`), BuiltinRules 2 (`to_f32_wrap`; a Dec counter's `to_str`), Vm 1 | the library: I32 and F32 with Roc's wrapping, Try's `is_ok` and `map_err`; a Dec proved whole (the middle's dec-as-int) |
| Roc names generated code relies on (`Error`, `Some`) | 7 | Heap 2, BuiltinRules 1 (`ErrorName`'s `Error`); Vm 4 (`Walk`'s `Some`) | renames in port/names.txt |
| Unread patterns: integer literals, `as` | 6 | StringRules 3, Compile 1 (`hops: 0` in a record pattern); ValueRules 2 (`MapOf(_) as cell`) | the reader; the two `as` patterns also give the 2 scoping refusals below |
| A destructuring statement of a call's record | 5 | Instructions 3, BuiltinRules 1, Vm 1 (`{ machine: ruled, values } = CollectionRules.iterated(...)`) | a let of a record pattern |
| A list pattern inside another pattern | 4 | Compile 2, Canvas 1, ValueRules 1 | the middle-u12b rule, widened |
| A constrained number literal | 2 | StringRules (`byte == 11`) | typed from its comparison |
| The walk's scoping differs from Roc's Can | 2 | ValueRules (the `as` patterns' `cell`) | goes with the `as` rule |

**What this says.** The VM's Roc is closer to the front end's than the
middle's was: one blocker, and 176 refusals in 11 kinds, 115 of them in
three kinds the middle has already met (shared tags, undeclared records,
derived equality). The new kinds are small: division, I32 and F32,
integer and `as` patterns. The probe stops at translation, so the build
errors and the names check are still to come, as they were for U1+U2.

## 5. Transpile or hand-write

| Unit | Call | Why |
|---|---|---|
| V1 values | transpile | 52 refusals, all of the common kinds; Inspect is node's formatting to the byte, which a hand rewrite would have to rediscover |
| V2 compiler | transpile, first | Bytecode is clean and Compile has 6; it is shared with the backends, so it is worth having early and exact |
| V3 value rules | transpile | 32 refusals, the same kinds; rules and messages that must match node to the byte |
| V4 machine | transpile | 10 refusals; Collector is clean |
| V5 execution | transpile | 76 refusals, but 37 are one record (`ArrayCall`) and 11 one equality (`Walk`, `[After, Before, Same]`); a dispatcher and handlers, the shape the transpiler did well on Parser |
| V6 drivers | by hand | apps (argument parsing, `echo!`, exit codes), not modules; 538 lines of Roc, perhaps 200 of OCaml, under commands/ |
| JsApp, JsMachineSize | not ported | the page stays on the Roc wasm (choice 6); the machine-size check is about Roc's 256-byte copy |

## 6. Risks

**Numbers.**

- *Doubles.* JavaScript's numbers are Roc's F64 and OCaml's float, IEEE 754
  in all three, so `+`, `-`, `*`, `/` and `sqrt` agree. Math's `sin`,
  `cos`, `tan`, `atan` and `pow` are the platform's: Roc's builtins and
  OCaml's (glibc's libm) may differ in the last bit, and the turtle's
  positions show it in the canvas logs ("a turtle's trigonometry is exact
  only on the square headings", the js README). `vm-numbers 1` settles this
  before anything runs. If they differ, the port needs Roc's own
  implementations in the library.
- *32-bit operations.* ToInt32 and ToUint32 are vm/js_word.ml's, the one
  home of JavaScript's 32-bit word: an Int32, so the bits are the same
  under js_of_ocaml's 32-bit int and wasm_of_ocaml's 31-bit one. Tests
  from Roc's repl, as test/test_roc.ml's are, plus `vm-numbers 1`.
- *Text of floats.* `String(n)` and console.log's numbers are
  NumberText.text_for: the hand front_end/number_text.ml over the library's
  `F64.shortest`. The front end's oracles hold it only on literals; the VM
  prints computed values (`0.1 + 0.2`, `1e21`, `-0`, `5e-7`), a much wider
  domain. `vm-numbers 1` holds it there.
- *Float details beyond Math's.* `F64.fround` and `to_f32_wrap`,
  `floor_to_i64_try` (ValueRules:740), `floor_to_u64_try` (Inspect:612),
  `div_floor_by` (Canvas:384, the turtle's heading) and remainder's fmod each
  need the library's exact Roc meaning (rounding, the range of a `_try`, the
  sign of a floored division and of fmod). `vm-numbers 1`'s grid names them.
- *U64 below 2^62* (docs/GATES.md, "The number divergence report"). The
  VM's counters fit (steps 2e8, effects 1e12). An index of 2^62 to 2^64
  (`a[2 ** 63]`) gets `Ok` from Roc's `F64.to_u64_try` and is then out of
  bounds, where the port crashes (`Crash.past_63_bits`). No corpus program
  has one; an extra refused or accepted input should, once V1 runs.

**Performance, against QUADRATIC.md.** The ledger holds no entry in the
VM's modules (its js/roc entries are the front end's: 2, 13, 17). Its
class B, a value read after a call took it, can't happen in OCaml, which
never copies a value for want of uniqueness. The VM's own doctrine is the
js README's "Why the heap is one value": every write in place, by keeping
each list unique. Ported as is, the heap and the stack are the library's
persistent vectors (roc_builtins/rlist.ml), so a write costs O(log n) and an
allocation instead of Roc's in-place O(1): a constant factor, never a
quadratic. **One shape does turn quadratic:** `s += e` on a string
(`Instructions.local_appended`) grows Roc's string in place, but OCaml's
strings are immutable, so a string built a piece at a time copies every
piece (js/probes' string append, 160,000 characters, would copy about 13
GB). **Decided (choice 5, revised 2026-12-14): the port is as is, and
this one shape is fixed by hand at the cutover (lane 7).** The
transpiler's builder rule takes record fields only, and this string is
Heap.value's `Text` payload (lane 6's report), whose sites the cutover
rewrites by hand anyway. The rest
is measured in lane 6 (js/bench, js/probes and fib(22) against js-vm's
release build).

**Dict.** Two Dicts in the VM: Heap's `places` (Heap.roc:237, a Map or Set
table's key to its entry) and Compile's `$kinds` (Compile.roc:222, a name to
its kind). Neither is iterated in an order that reaches output: `$kinds` is
only read by `get`, and `places` by `get`, `insert`, `remove` and a `map`
over its values (Heap.compacted), while a Map's or Set's order is its
`entries` list's. So the library's Rdict serves, and Hashtbl would too; the
middle's Dict-order risk (docs/MIDDLE.md, section 7) does not reach the VM
as the code stands. A transpiled `walk` or `to_list` over either would.

**Running `kava checked`'s output (open question, not a goal of this
plan).** docs/MIDDLE.md, section 6, asks whether the VM can run checked
builds, whose helpers need `Math.trunc`, `Math.floor`, string `slice` and
`throw`; nothing runs checked output on the VM today. The port is held to
what js-vm does, so it inherits whatever js-vm does with them; the probe
MIDDLE.md describes (each kava/tests program's checked build on js-vm
against its `.checked.out`) belongs to roc-js-interpreter, and its answer
would add inputs here.

**The host boundary.** Effects are OCaml closures in a record, which reads
naturally once `=>` is `->`. The order of effects is the program's, and
both drivers write as they go, so a program that stops halfway has drawn
what it drew. js-canvas's reads (`read mouseX 200`) are host calls the log
holds. The canvas rails (3,000,000 steps before the first frame, 300,000 a
frame, 20,000 effects) are Canvas's constants and come with the transpile.

**What the Roc VM refuses, the OCaml must refuse the same way:**

- the parser's refusals (the hand front end, already held);
- Compile's `unsupported (vm): ...` (Compile.refusal) and the run's `js:
  unsupported: ...` (the value rules, Inspect: a class instance printed, a
  circular structure, a coercion), each with its line note;
- the limits, with their messages: 200,000,000 steps (js-vm), the canvas
  rails, 10,000 nested calls (`ValueRules.max_depth`, node's RangeError),
  **400 nested callbacks** (`Vm.max_callback_depth`, a limit that exists
  only because the Roc dev build's own stack overflows near 700; node goes
  on), and 100,000 interval callbacks;
- js-vm on the core library knows no canvas builtin (`forward(10)` is a
  ReferenceError).

**What the oracles hold of these:** the parser's and Compile's refusals and
the run's `unsupported` messages and the 100,000 timer callbacks
(js/tests/refused, 103; runaway-interval.js); the 10,000 calls
(js/tests/56-call-depth.js); the canvas rails' step and effect budgets
(canvas_rails, 6, whose `while (true) {}` stops at 3,000,000 steps with
Machine.stepped's "ran past its budget" text); the 400 callbacks
(vm-extra/callback-depth.js, told from the 10,000 by the depth it logs
first, since both print the same RangeError); and `forward(10)` on the core
library (vm-extra/core-library-forward.js). **Not held:** js-vm's own
200,000,000-step stop. It is the same Machine.stepped path and text as the
rails' 3,000,000, with js-vm's constant, but reaching it takes about 27
minutes on the dev build (a million loop passes take 8 s), three times a
refresh; the constant is checked by reading JsVm.roc:79 when V6's js-vm is
written. The 400 is the one limit an
OCaml VM wouldn't need; ported as is, it stays, marked for the improvement
pass (choice 7).

**Roc's crashes.** The VM's modules have about 180 `crash` sites (invariants: "a slot
of the frame", the collector's "a live value naming a freed cell"). In the
port each is a raised exception, and a program that reaches one is a bug
in both; the exit code differs (Roc's crash against OCaml's uncaught
exception), which no oracle shows unless a corpus program crashes.

**Gate time.** The end-to-end compare runs about 200 programs, twice for
the two schedules, plus 9 canvas logs. The front end's compare takes about
0.5 s and the VM's 10 to 18 s; gate 3 prints both times and judges
neither, since a time bound judges the box as well as the code (q214): a
VM gone quadratic fails the counted linear-time tripwires, a parse gone
quadratic compiler_growth's `resolved` probe (docs/GATES.md). canvas_rails' programs
run millions of steps on purpose (8.8 s each on Roc's dev build): if they
are slow natively, they run in the VM's own script, not in every gate.

**The moving source.** js/roc changes less than kava/roc, but the VM does
change; port against one pinned commit per unit, as the middle does.

## 7. The lanes, in order

1. **The oracles** (no transpiler work, no OCaml). `scripts/refresh_vm_oracles.shale`
   writes `oracles/vm/` (`.dump`, `.out`, `.counts` on both schedules,
   `.log`) for the corpus, the refused programs, the rails and the
   playground's 20, with a MANIFEST, and gates.shale's freshness line
   watches it. *Accepted when:* two refreshes give byte-identical files;
   each refused program's `.out` ends with its own first line's refusal;
   the `.log`s equal playground_canvas_goldens/ byte for byte; the 2 kava
   programs run from oracles/middle's strips; `shale gates.shale` green.
   *Done (the vm-port branch):* 203 inputs (the 2 extras among them), 970
   files; two refreshes gave the same bytes; the gate's checks are
   docs/GATES.md's "the VM's oracles".
2. **The transpiler learns the VM's shapes, and V1+V2 are written.** `=>`
   read as `->`; the kinds of section 4 that V1 and V2 meet (the shared
   `Unsupported`, division, I32 and F32, the patterns, the renames), each
   one rule with a test, a near miss and a plant; the bytecode printer
   module, transpiled with them, taking the library (core or canvas) as an
   argument. *Accepted when:* `probe_kava.shale unit=vm`
   shows 0 for V1 and V2; they build and pass the names check; the Roc
   BytecodeLines app's output is every console input's `.dump` (a gate
   line), and it writes a `.dump` for each canvas input; every
   program's bytecode matches its `.dump` (N of N, the first differing
   line named), js/dump/loop.txt included; the middle's gates and
   transpiled_trees stay as they were.
   *Done (the vm-v1v2 branch):* `probe_kava.shale unit=v12` (V1 and V2
   alone, with V1's 71 functions the rest of the VM calls as entries)
   transpiles with no refusal, builds and passes the names check;
   generated/ holds them with the printer (one run with kava's middle,
   oracles/roc/PortTypes.roc's types); gate 3's bytecode compare gives 188
   of 188 console inputs, no difference found; the refresh holds
   BytecodeDump.roc to js-dump on all 188 and the VM gate holds its hash;
   transpiled trees 1365 of 1365. The whole VM's probe: 176 refusals to 77
   (Canvas 1, StringRules 5, BuiltinRules 3, Instructions 11, Vm 57).
   js/dump/loop.txt is in the compare too, read from the
   roc-js-interpreter checkout when there is one, and each canvas input's
   `.canvas-dump`, which the refresh writes with the Roc printer app on the
   canvas library (15, none refused): 204 of 204.
   What the count holds: the 188 `.dump`s are js-dump's, so on console
   inputs they hold both the transpiled Compile and the transpiled printer.
   The 15 `.canvas-dump`s are written by this repository's own
   BytecodeLines.roc, run by Roc, and the port's printer is transpiled from
   that same file, so they hold Compile alone, not the printer: a field the
   printer leaves out would pass on canvas-only ops, which js-dump never
   prints. Nor is the count V1's proof: Compile reaches V1 only through
   `ValueRules.line_note`, `ValueRules.source_text` and the type
   `ValueRules.origin`, so Heap, Inspect and the rest of ValueRules are
   built, name-checked and unit-tested here, and first run end to end by
   lane 3's compare.
   The rules it took are docs/PLAN.md's "Handoff: the VM's V1 and V2".
3. **`vm-numbers 1`**, the printer app and its compare against V1.
   *Accepted when:* every line matches, or each differing function (likely
   the libm ones) is named and gets Roc's implementation in the library,
   with a test from Roc's repl; the gate checks the printer header's
   BuiltinRules lines are still BuiltinRules' (section 3). Can run beside
   lane 2.
   *The table (format `vm-numbers 1`).* Four files under
   `oracles/vm/numbers/`, one line a call, tab-separated: the function's
   name, its arguments, `=>`, the answer. A float is `f:` and its 16 hex
   digits of bits; a whole number `u:<decimal>`; an operator `op:<Tag>`; an
   answer is `n:<hex>` then a tab and NumberText.text_for of it, `b:true` or
   `b:false`, `u:<decimal>`, `err:<Tag>` or `t:<text>` (`\` and line breaks
   escaped). The inputs are the Roc printer's alone: the port's driver reads
   them back from the lines, so the table has one home.
   - `arithmetic.txt`: ValueRules.arithmetic for all 18 operators, and
     is_strictly_equal and is_same_value_zero on two Numbers, over GRID x
     GRID, GRID's 24: ±0, NaN, ±Infinity, ±1, 0.5, -1.5, 0.1, 0.2, 3,
     -7.25, 2^31 - 1, ±2^31, 2^32, 2^32 + 1, 2^53, 1e21, 1e-7, the largest
     double, the smallest subnormal and the smallest normal (11,520 lines).
   - `values.txt`: over VALUES (GRID, and the text ranges' edges: 0.1 + 0.2,
     1e16, 1e17, 1e20, 999999999999999900000, 1.2345678901234568e20, 1e-6,
     5e-7, 1.5e-7, 2^-24, 2^53 + 2, a large subnormal, -1e-7):
     ValueRules.text_of (`String(n)`, NumberText) and shown_value
     (console.log, Inspect.number_text's -0), bit_not, is_truthy,
     index_of, at_index (length 10), relative_index (10, 7); F64's
     floor_to_i64_try, floor_to_u64_try and to_u64_try; and
     shown_value of arrays of 7, 26 and 101 numbers, Inspect's grouping
     (its sqrt, js_round's floor_to_u64_try, the column division).
   - `math.txt`: BuiltinRules' twelve Math lambdas (floor, ceil, round,
     trunc, abs, sign, sqrt, sin, cos, tan, fround, atan), each written as
     BuiltinRules writes it, over VALUES, a radian sweep k/16 for k in
     -160..160, and reductions' edges (1e22, 2^60, 1e300, π's multiples);
     ValueRules.power over bases x exponents (fractional, negative, ±0,
     ±Infinity, NaN).
   - `turtle.txt`: Canvas.normal_heading and direction (its square
     headings, else `heading * 3.141592653589793 / 180.0`'s sin and cos)
     at every quarter degree of [0, 360), negative and past-360 headings,
     and turtle_spiral's 90 headings (`turn(89)` a step).
   The printer's header names each Roc call it repeats beside the line of
   BuiltinRules.roc or Canvas.roc it copies, and the VM gate checks each
   line is still there at the oracles' commit. Heap's numeric path
   (identity_of's NaN and -0 keys) is not reachable from the js package,
   which exposes no Heap; it is held end to end in lane 5. **Not tested:**
   the 64-bit extremes, [2^62, 2^64), where the port refuses past 63 bits
   by design (docs/builtins.md): the language is for useful arithmetic, so
   VALUES holds none there (1e20 and up are past every integer), and large numbers short of the
   extremes (2^32's and 2^53's neighbours, Fibonacci past 2^53) are held
   end to end by test_programs/vm-extra's fib-boundaries.js and big-neighbors.js.
   *Done (the vm-numbers branch):* oracles/roc/NumberDump.roc and
   scripts/refresh_vm_numbers.shale write oracles/vm/numbers/ (20,334
   lines; two refreshes gave the same bytes), and
   checks/compare_numbers.ml holds the port to them: 20334 of 20334 (gate
   3's `vm numbers` line), with the copied lines checked by the VM gate.
   **What it found.** (1) The C library's sin, cos, tan, atan and pow are
   not Roc's: Roc carries its own binary64 algorithms
   (src/builtins/float_math/ at the pin: fdlibm's pow and atan, musl's
   sin, cos, tan and argument reduction), and glibc's differ in the last
   bit on 166 of the table's lines (sin 2.5 is Roc's ...cab0, glibc's
   ...cab1; cos -8.6875, tan, atan likewise; 0.5 ** -1.5; 89 of the
   turtle's directions). roc_builtins/float_math.ml now ports Roc's exactly, and
   F64's five call it. (2) Roc's NaN bits: F64.to_bits gives every NaN as
   the canonical 7ff8...; x86's own is fff8..., which JavaScript can't see.
   (3) A semantic difference in Roc, held here as Roc gives it:
   `(-1) ** 1e21` and `(-1) ** 1.7976931348623157e308` are Infinity in
   Roc (fdlibm's |y| > 2^64 path takes |x| = 1 as above one), where node
   gives 1; ValueRules.power guards only an infinite exponent, so js-vm
   prints Infinity where node prints 1. That is roc-js-interpreter's (or
   Roc's) to fix.
4. **V3 and V4.** The rest of the kinds but V5's. *Accepted when:* the
   probe shows 0 through V4; built; names check; the library's new pieces
   tested.
   *Done (the vm-v3v4 branch, over roc-js-interpreter's vm-v3v4-lifts):*
   `probe_kava.shale unit=v34` (V1 to V4, entries what V5 and the apps
   call) transpiles with no refusal, builds and passes the names check;
   generated/ holds V3 and V4 (PortTypes.roc imports them, which the js
   package now exposes). The 9 refusals went by: in roc-js-interpreter
   (vm-v3v4-lifts: 8900b4ee, 50722b59, 6f8c457c), one fix, a whole-number
   counter typed U64 (Object.keys of an array gave "0.0" where node gives
   "0"; js/tests/76-object-keys-of-arrays.js holds it), and lifts that
   change no behaviour (a nested list pattern matched on its own, a
   destructured record read by field, StringRules' lambdas as annotated
   functions, a Try compared by a match, and Heap.IteratorPlace,
   Events.Repeat and Canvas.Sweep named where they were written inline); here, `==` on a List of a library type (Rlist.equal by the
   items' is_eq) and F32's methods; port/names.txt spells Canvas.Host's
   `emit!` and the rest without `!`; the library took count_if,
   with_capacity, ends_with, with_ascii_*case, Try.is_ok and F64.to_u8_try.
   **What holds V3 and V4 now:** checks/compare_numbers.ml calls the
   transpiled BuiltinRules.native_called for Math's twelve functions and
   Canvas.normal_heading and direction (20334 of 20334); the rest of V3
   and V4 first runs end to end in lane 5.
5. **V5 and the drivers, end to end.** Vm and Instructions transpiled
   (`ArrayCall` declared, `Walk`'s equality), js-vm and js-canvas by hand
   under commands/. The Buffer-backed builder for `local_appended`'s string
   was lane 6's by the 12-12 decision, and is lane 7's, by hand at the
   cutover, by choice 5 as revised (12-14); the transpile marks it meanwhile.
   *Accepted when:* every `.out`, `.counts` (both
   schedules) and `.log` matches: 189 console inputs (the corpus's 73 and
   103 refused, the 2 extras, the playground's 9 console and 2 stripped
   kava programs) and 15 canvas ones (the 9 samples and 6 rails); gate 3
   holds it (inside a minute's wall-time bound then; the bound was retired
   in q214, and the time is printed, not judged).
   *Done (the vm-v5 branch, over roc-js-interpreter's rji-v5, whose one
   change is the js package exposing Vm):* `probe_kava.shale unit=v5`
   transpiles with no refusal, builds and passes the names check;
   generated/ holds Instructions and Vm. The transpiler took: a matched
   call's error union from the run's annotations (error_hint), Try's
   `Ok`/`Err` payload records named as local records, a value's `!`
   spelled `_effect` (a type's dropped, and Canvas.Host's fields' by port/names.txt), any record
   the transpiler named whose fields and types are one new payload
   record's, in a module that sees it, made its alias (sound: the two
   types differ only in name), a closed lambda's open body typed
   from its own type, bare own type names qualified, and the library's
   List.replace, I64.to_f64 and U64.from_str (js-canvas's frames). The
   `quadratic-string-build` marker sits on each Str.concat growing a value
   List.replace took out, `local_appended`'s and `template_joined`'s
   (port/suspicion.txt). The drivers are hand
   OCaml: commands/vm_commands.ml holds JsVm.roc's and JsCanvas.roc's bodies
   (their hosts, options, frames, keys and clicks), commands/js_vm.ml and
   commands/js_canvas.ml are the commands, and checks/compare_vm.ml runs
   every oracle: gate 3's `vm end to end` line, vm out 189 of 189, vm counts
   189 of 189, vm every counts 189 of 189, vm logs 15 of 15, in 10 to 18 s
   against a 60 s bound. The compare runs each command's own argument
   handling (Vm_commands.js_vm_main, js_canvas_main) with the refresh's
   arguments: each console input plain, with `--counts`, and collecting at
   every allocation with `--counts`, the counts line held to the refresh's
   pattern and to its place (last, or last but one before a fault).
   **What it found.** Nothing differed on the first run: the transpiled V1
   to V5, run end to end for the first time here, agree with Roc on every
   output, every allocator and collector count on both schedules, and
   every canvas log. What holds them is the oracles' breadth (204 inputs),
   not a trace: a path no input takes is still unheld.
6. **Speed, measured.** The OCaml VM against js-vm's release build on
   js/bench, js/probes and fib(22). No change in this lane: a report and a
   list of improvements for after the cutover (the 400-callback limit
   among them). The string append's fix moved to lane 7 (choice 5,
   revised 2026-12-14); the `quadratic-string-build` markers went with
   the text value (vm/text_value.ml), which appends in place.
   *The baseline (the vm-speed branch, at d453bbb):* `scripts/speeds.shale`
   (docs/GATES.md, "Speeds") gives, median of 3 in CPU time: OCaml builds
   the compiler clean in 9.4 s of CPU (5.1 s wall on 2 cores); the front
   end parses and resolves the 1366 corpus inputs in 220 ms in one process;
   on js/bench the OCaml VM takes 172 ms on fib.js (fib(22)) and 469 ms on
   loops.js, against js-vm's dev build at 1004 ms and 3924 ms (5.8x and
   8.3x). No release build of js-vm exists for js/roc at fe3f57b8, and
   building one (about 31 minutes) waits on a yes; an older release build
   (12-08, before the V3 to V5 lifts) took 109 ms and 486 ms, so against
   the release build the OCaml VM is likely about 1.6x behind on calls and
   even on loops.
   *The report (CPU, median of 3).* The fair fight is js-vm's release
   build, and the cache's newest is stale: dbb25ca20d18c01d, built 12-08.
   js/roc's commits since then (8900b4ee, 50722b59, 6f8c457c, fe3f57b8 and
   the kava lanes' 028dafbd, e9f2616a, ac3c08ad, ad39db39) touch Compile's
   `indexOfFrom` and number literals' spelling, a Machine annotation, a
   Vm comment, Object.keys of arrays, StringRules, Canvas and the parse's
   printers: none is on the path fib.js or loops.js runs, so the stale
   build stands for this js/roc on them.

   | program | OCaml js_vm | Roc js-vm release (12-08, stale) | ours against it |
   |---|---|---|---|
   | js/bench/fib.js (fib(22)) | 172 ms | 109 ms | 1.6x slower |
   | js/bench/loops.js | 469 ms | 486 ms | even |

   Not a fair fight, the dev build (fe3f57b8): fib.js 1004 ms (5.8x ours),
   loops.js 3924 ms (8.3x ours).
   js/probes' string append (`s += "x"` N times, N stated; time alone,
   since Shale's `run` reports no memory): OCaml 91, 314 and 1370 ms at N =
   20,000, 40,000 and 80,000, four times the time for twice the N, the
   quadratic; the stale release build 31, 57 and 122 ms, linear.

   *Improvements after the cutover, ranked by the evidence:*
   1. **The string append** (the probe: 11x behind at N = 80,000 and
      growing with N). The builder rule as the transpiler has it takes Str
      record fields only; this Str is Heap.value's `Text` payload, held in
      the stack's Rlist, which 68 sites in 9 generated modules build or
      read (and Rbuilder refuses polymorphic `=`). Decided 2026-12-14:
      fixed by hand at the cutover, lane 7 (choice 5).
   2. **Calls** (fib.js, 1.6x behind). Per call, generated/instructions.ml
      `closure_entered` (779) copies the 19-field Machine.machine record
      three times (Machine.stepped, the frame's entry, frame_filled's
      pushes), writes the frame by `frames_with` (769, an Rlist.set or
      append, O(log n)), and `frame_filled` (717) pushes Undefined into
      each frame slot one Machine.pushed at a time (730, each a record copy
      and an Rlist.set or append), then walks the code's box entries;
      `returned` (809) reads the frame (Rlist.get), writes the result
      (Machine.with_result, an Rlist.set) and copies the record again.
      Roc writes each in place. Lean: the stack and frames as mutable
      arrays owned by the machine, and a frame's slots filled in one blit.
   3. **Every instruction's record copy.** loops.js is even with Roc, but
      each step still allocates a 19-field record (`{ machine with pc }`);
      a mutable machine would drop it.
   4. **The 400-callback limit** (`Vm.max_callback_depth`, choice 7): no
      measurement here reaches it; it exists for the Roc dev build's stack
      and an OCaml VM need not keep it.
7. **The cutover** of V1 to V6, as the front end's layers were cut over,
   and the bytecode oracle retires once the end-to-end compare holds
   everything it held. The string build (`Instructions.local_appended`
   and `template_joined`) is fixed here, by hand (choice 5). The VM now comes before the middle, so the cutover
   also replaces its reads of the Roc-shaped Ast (Compile's, and wherever
   else a VM module reads the tree) with the hand Ast's, by hand, as
   docs/MIDDLE.md says the middle will at its own cutover; the VM then
   needs no converter (`Roc_shaped_ast`, `Roc_shaped_parser`), which stays
   only as long as the middle reads it.
   *Done (the vm-cutover branch, 2026-12-14):* S1 moved the modules to
   `vm/`; S2 made Compile read `Ast.program`; S3 to S6 moved the
   operators and form, the function definitions, the expressions and
   property patterns, and the library and its global names to the hand
   Ast's; S7 dropped `port` from vm/dune, and gate 1 holds that no file
   under vm/ names `Roc_shaped`; S8 retired the bytecode oracle and its
   printer (docs/GATES.md says what only `.dump` held), the places oracle
   staying. On the way, a call site's callee text became lazy (made only
   where a message prints it) and Rlist.drop_last pops in O(log n), so
   Compile is linear on long call chains and deep nesting
   (test/test_compile_growth.ml). Every VM compare held byte for byte at
   each step. Left for the improvement pass: the finally's `Place` tag,
   the linearity audit's remaining items (the text value's byte length,
   Rlist's start offset, `add` through the text builder, property reads
   scanning once), and the name lint over vm/.

## 8. The choices, decided (2026-12-11)

Each choice this plan put to the director is settled by a standing
decision:

1. **The tree Compile reads: the Roc-shaped Ast**, through the middle's
   converter (the director chose the adapter for U3). The probe ran that
   way, with 0 refusals in Ast; the VM leaves it for the hand Ast at its
   own cutover (lane 7).
2. **The bytecode oracle: js-dump's format, without source places,**
   through a printer module in oracles/roc for the port's side. (The
   places got their own oracle later, `.places`, before the cutover; see
   "The bytecode printer" above.)
3. **`vm-numbers 1`: yes,** a printer app calling Roc's F64 methods
   directly, no change to the js package.
4. **`.counts` on both schedules: yes,** an oracle of the allocator and
   the collector.
5. **Speed: port as is; the string build is fixed by hand at the
   cutover** (revised 2026-12-14). The director's rule of 12-10, a
   quadratic string build gets a Buffer-backed builder rule in the
   transpiler and never a hand edit, holds for generated code. This one is
   the VM's text value (Heap.value's `Text`, 68 sites), which the
   transpiler's field-only rule can't reach and the cutover rewrites
   anyway. So `s += e` (`Instructions.local_appended`) and
   `template_joined` are fixed by hand in lane 7, with a marker on them
   meanwhile; the persistent heap and stack stay as they are until then.
6. **The page stays on the Roc wasm** (JsApp); the OCaml VM is the
   command-line VM and the oracle runner.
7. **The 400-callback limit stays as is,** marked for the improvement
   pass after the cutover.
8. **The oracles come from js-vm, js-canvas and js-dump** (js-dump's
   `.dump` until the cutover's S8; js-vm and js-canvas since, with the
   places from this repository's places printer), which
   roc-js-interpreter holds to node and to the goldens; no node runs here.
9. **The requirement is the playground list as js/playground_list.shale
   has it:** 2 kava, 9 console and 9 canvas programs, 20 in all.
