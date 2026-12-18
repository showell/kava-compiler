# The oracles

What the OCaml compiler is held to, byte for byte (the wasm backend's
behaviour), one folder for each part of the compiler. They describe the
compiler's intended behaviour; roc-js-interpreter's programs seeded them,
and they are this repository's own:

- `front_end/`: the front end's (the lexer, parser and resolver);
- `middle/`: the middle layers';
- `vm/`: the bytecode compiler's and the VM's;
- `wasm/`: the wasm backend's, behaviour rather than bytes.

A deliberate edit to an oracle is a normal commit (below).

## The corpus is ours

Every program the gates compare lives once, in `test_programs/<key>` (or
at the root for a benchmark the races run, checks/corpus.ml), and the
layers' folders here hold its outputs only, each at
`<layer folder>/<key><suffix>` (Steve 12-18: "The problem is that there
are two copies of something. The solution is to have one copy."). No gate
reads roc-js-interpreter. New tests are written in this repository: a new
program goes in its own folder of `test_programs/` (`front-end-extra`,
`found-extra`, `vm-extra`, `wasm/plants`), its outputs in each layer that
holds it. scripts/one_copy.shale holds that.

## Where they came from

roc-js-interpreter's programs and printers seeded these oracles once.
Seeding is retired (Steve, 12-18): no script writes them from the Roc
again, and they change only by a deliberate edit, which follows. They are
golden files: a compare holds the port to each byte for byte, so any
change shows as a diff, a regression or a change made on purpose. The
seeding's scaffolding (the Roc printers, the MANIFESTs' digests, counts
and printer hashes, scripts/oracle_edit.shale) went with it.

## Editing an oracle

An oracle that should say what the OCaml does on purpose (the owner's
call) is edited by hand: its files (a `.found`, a `.proved`, a refusal, a
program's copy and its stated first line), committed with the reason. The
layer's gate (`scripts/middle_oracles_gate.shale`, `vm_oracles_gate.shale`,
`wasm_oracles_gate.shale`) holds the facts an edit could break (a stated
refusal, a `.found` that disagrees with its `.strip.refusal`, an output
without its program), and the compares hold the port to the edited bytes.

A program's port-printed files are regenerated, not typed:
`shale scripts/oracle_regen.shale programs=<path>,<path> files=<n>` after
the program's source is edited (its header says what it writes and
refuses). Underneath, `dune exec
commands/oracle_print.exe -- <kind> <program>` prints the port's bytes of
`<program><kind>` (checks/oracle_texts.ml, the printers the compares hold
the oracles to), and `oracle_print files <program>` lists the program's
layer's kinds: `write`, a file the port writes; `none`, a kind it writes
no file of for this program (a strip refusal has no `.strip.js`); and
`unprinted`, a kind with no port printer, which it refuses (each with
its file's path; a middle program's `.ExpectsAsCode.js` and
`.ExpectsCut.js` are its front-end texts, under `front_end/inputs`): `.checked.js`
and `.checked.refusal` (no checked mode yet), the VM's runs (`.out`,
`.counts`, `.every.counts`, `.log`), the wasm layer's `.wasm-run` (node's)
and `.wasm-refusal` (the Roc's words), and `.wasm-counted`, our own
count, edited from the counted compare's DIFFER line. The
port's file is not always the oracle's: a strip or `.proved` refusal at
the cost check or the contracts (U6, U7), which the port doesn't have
yet, is held as a later layer, and the port prints its own outcome.

## The front end's oracles (`front_end/`)

What the front end prints for the parser's corpus, seeded from
roc-js-interpreter's `kava` binary by `scripts/refresh_oracles.shale`.

- `front_end/inputs/` mirrors roc-js-interpreter's folders. Each input is a
  program whose name ends in `.js` (its text test_programs/<key>), and its
  oracle is `front_end/inputs/<key>.tree`:
  kava's `tree` mode on the input's text, the resolved tree or the first
  fault (format `kava-tree 1`, in the header of roc-js-interpreter's
  `js/roc/AstLines.roc`). The token (`.tokens`) and unresolved-tree
  (`.tree-unresolved`) oracles retired once the layer after each matched
  its own (docs/GATES.md); kava's modes for them stay.
- A `.kava` program gives the texts its parser reads (kava's `blanked`
  mode, format `kava-blanked 1`): `<program>.kava.ExpectsAsCode.js`, and
  `<program>.kava.ExpectsCut.js` when that text differs, kept here (each
  is an output of the program, and an input of the front end). A program with
  one text (no `expect` in it) is listed in `front_end/MANIFEST` as `one-text`.
- `test_programs/front-end-extra/` holds this repository's own inputs, written by hand for paths
  the corpus never takes: one small `.js` per fault path of Lexer.roc
  (`lexer-*`; all the corpus's faults come from the parser), a few lexer
  rules no corpus input holds (a `\r\n` line break, a tab's column, an
  accepted `\0` escape beside the refused `\01`, a string the text's end
  cuts off beside one a newline does), and one per
  parser or class refusal the corpus never raises (`parser-*`, `class-*`),
  each beside its accepted near miss (`<name>-near-miss.js`, each its own
  program, never another's bytes); their oracles are under
  `front_end/inputs/front-end-extra/`, as for any input; each holds its
  fault, with its position. Two
  paths share the why "a string that never ends" (a newline or the end in
  a string, and the end straight after a backslash), so both have an input.
  The NUL-byte fault has none: kava takes the text as arguments, which
  cannot hold a NUL byte.
- `front_end/MANIFEST` lists the `.kava` programs with one text
  (`one-text`) and each `.kava` program the reader refuses with its
  refusal (`refusal`; not an input, since it never reaches the parser).
- `front_end/DECLARED` lists the node kinds and tags the tree printer can print, read from their source, for `scripts/oracle_coverage.shale`.

## The middle layers' oracles (`middle/`)

The end-to-end proof for the port of kava's middle layers (docs/MIDDLE.md,
section 3): what kava writes for each Kava program. Seeded by
`scripts/refresh_middle_oracles.shale`; checked by
`scripts/middle_oracles_gate.shale` (gate 3). Where the OCaml departs from
the Roc on purpose (the owner's call), the oracle says the OCaml's
outcome, edited by hand, its reason in the commit.

- `middle/programs/` mirrors roc-js-interpreter's folders: each `.kava`
  file git tracks under the corpus folders the MANIFEST's `source` lines
  name (kava/tests with its subfolders, the benchmark, playground and
  canvas programs, kava/lib, the squares race, x86/tests and wasm/tests),
  by its key; and `middle/programs/found-extra/` holds the outputs of
  this repository's `test_programs/found-extra/*.kava`, programs written to exercise the
  ownership rules on purpose (a refusal at each of U3's steps, named
  `<refusal>.kava`, beside its accepted `<refusal>-near-miss.kava`, as
  `front-end-extra` names them).
- Beside each, for each mode, `strip` and `checked`: `<path>.<mode>.js`,
  kava's JavaScript when it exits 0, or `<path>.<mode>.refusal`, its line
  `kava: <why> (line <n>, column <n>)` when it exits 1. kava is given the
  program's base name as its file, as kava/programs.shale gives it, so
  checked mode's messages name the file the same way.
- Beside each too, `<path>.found`: the `kava-found 1` oracle (docs/MIDDLE.md,
  section 3), the ownership rules' Found or the first refusal up to them,
  first printed by a Roc printer, now by the port's (checks/oracle_texts.ml).
- Beside each too, `<path>.reader`: the `kava-reader 1` oracle, the
  reader's state (KavaState.State) field by field, or the `tokens` or
  `reader` refusal before it (the `.found` oracle's own); its format's
  home is the port's printer, checks/reader_lines.ml. It holds the
  hand-written reader.
- Beside each too, `<path>.proved`: the `kava-proved 1` oracle, every step
  of KavaProgram.read with the claims left to be measured, printed as what
  the type rules proved (whether the program is judged, its traps, declared
  fields, bindings, expressions and signatures) or as its first refusal and
  its step (one at found_of's steps is the `.found` oracle's own); its
  format's home is the port's printer, checks/proved_lines.ml. It holds the
  hand-written typing (U5) and the rules after found_of (U4).

## The VM's oracles (`vm/`)

The proof for the port of the bytecode compiler and VM (docs/VM.md,
section 3): what roc-js-interpreter's js-vm and js-canvas print, and the
bytecode's places. Seeded by `scripts/refresh_vm_oracles.shale` (the VM
cutover's S8 took the `.dump` and `.canvas-dump` files and their MANIFEST
lines away, docs/GATES.md); checked by `scripts/vm_oracles_gate.shale`
(gate 3). Each output is what
the command printed, then a line `[exit <code>]`.

- `vm/programs/` mirrors roc-js-interpreter's folders. The console inputs
  are js/tests/*.js, js/tests/refused/*.js, the playground's console
  programs, and its kava programs as kava strips them
  (`<name>.kava.strip.js`, the middle's output, read there); for each, `.out` (js-vm),
  `.counts` and `.every.counts` (js-vm's `--counts` lines, on the doubling
  schedule and collecting at every allocation: `js-vm start-up: cells <n>
  live <n>`, what the builtins take before the first step, then the
  program's own `js-vm: steps <n> cells <n> live <n> collections <n>`, so a
  new builtin moves only the first; `none` for a program that never runs;
  our doubling schedule counts the program's cells alone and the Roc's
  every cell, so a newly seeded doubling-schedule counts line may differ
  from our VM, and checks/compare_vm.ml is what catches it)
  and, for a program that compiles, `.places` (the bytecode's
  places, in the format of the port's printer, checks/bytecode_places.ml;
  docs/GATES.md, "The places oracle and its compare").
- The canvas inputs are the playground's canvas programs, each with
  `.canvas-places` (its places on the canvas library; every canvas input
  must compile) and `.log`, js-canvas's log at `vm/goldens.txt`'s frames, keys and clicks
  (equal to roc-js-interpreter's golden, which the refresh checks), and
  js/tests/canvas_rails, each with its `.log` at 3 frames (and its
  `.canvas-places` likewise).
- `vm/programs/vm-extra/` holds the console outputs of
  `test_programs/vm-extra/*.js`, this repository's own console inputs for
  limits the corpus never reaches (docs/VM.md, section 3).
- `vm/MANIFEST` lists the playground's programs (`playground <kind>
  <file>`), in the page's order.

## The wasm backend's oracles (`wasm/`)

What the OCaml wasm backend is held to (the wasm design's tier P):
behaviour, not bytes, since the OCaml lowers the typed tree and a module's
bytes are only the Roc's choices. Seeded by
`scripts/refresh_wasm_oracles.shale` from roc-js-interpreter's js-to-wasm at
the MANIFEST's commit; checked by `scripts/wasm_oracles_gate.shale`.

- `wasm/programs/` mirrors roc-js-interpreter's folders: each typed port
  (kava/tests/wasm/*.kava, with its `.checked.out` where it has one) beside
  its untyped original (wasm/tests/*.kava, kept for its `// arguments:`
  line), the trap programs (wasm/tests/traps/) and the refused ones
  (wasm/tests/refused/); the races at small sizes (fib and nibble at their
  paths, the squares race put together from its manifest as
  `races/squares_race.kava`); and the canvas modules, each put together from
  its manifest as `canvas/<name>.kava`.
- Beside each input, by what js-to-wasm does with it:
  - `.wasm-refusal`: js-to-wasm's refusal, then `[exit 1]`;
  - `.wasm-run`: what the module printed under wasmtime, then `[exit <n>]`
    (node through wasm/host.mjs printed the same, which the refresh checks);
  - `.wasm-counted`, for a run that exits 0: `counted <n>`, the
    instructions our counted module's blocks ran (wasm/counter.ml), held
    exactly (Steve 12-18: our own counts replaced the Roc's);
  - `.wasm-exports`, for a canvas module: its export section, one export a
    line, each function with its type (`draw func (i64 i64) -> (f64)`), no
    index. The three digests (queens, campfire, corner), WASI commands that
    print the demo's digest, also have their `.wasm-run` and
    `.wasm-counted`; the pages and the raster, which a page calls, have
    their boundary alone.
- Each race's run is also what node prints running the race's strip with
  the same arguments, which the refresh checks.
- `wasm/MANIFEST` lists each race (`race-input <name> <input>
  <file> <arguments>`) and canvas module (`canvas-module <name> <input>
  <manifest> <file> <exports> run|boundary <keep>`, the keep set kava's alone:
  the exports its page calls in the frame whose memory it keeps, `-` for
  none).
- The gate holds one recorded golden (fib-recursive's) to node running its
  original's strip from `middle/`.
- `wasm/runtime/oracle/runtime.txt`, held byte for byte (the design's
  tier R): the `wasm-runtime 2` oracle of the runtime block every module
  links in, seeded from a Roc printer; held by
  `scripts/wasm_runtime_compare.shale`.
- `wasm/extra/`: this repository's own wasm programs, each `.kava` beside
  its `.wasm-run` (every plant has one: the one-copy check); held by
  `scripts/wasm_programs_compare.shale`. A run's printed lines are node's,
  running the program's strip, which `dune exec commands/kava_strip.exe --
  <plant>.kava` prints (never written by hand), run with the plant's
  arguments (a `// arguments: a b` line of words, or a
  `// arguments-json: ["a b", "é"]` line for one holding a space); a trap plant's message, which node can't
  print, follows the lines node printed before it, and
  checks/trap_texts_in_checked.ml holds it without Trap_texts: in kava's
  trap form, its file the plant's, its quoted operation (or conversion)
  the source's own text at its line and column (`plant traps: ...`).
  A plant with exports names them in a leading `// exports: a,b` line and
  its page's calls in a `// export-calls-json:` line (frames of calls,
  with an earlier answer written `{"ref": [frame, call]}`, and a number JSON
  can't write given as its text, such as `"NaN"`). checks/wasm_pages.mjs
  drives those calls against node over the strip.
  A plant may hold its pages after the run in a `.wasm-pages` beside it
  (one number), which checks/wasm_programs.mjs holds it at or below:
  map-memory-drop (Maps made and dropped, freed) and map-churn (a Map's
  tombstones, never reclaimed in the city-maps lane).
  One plant is held as a stop node doesn't make: out-of-memory-string-loop,
  the runtime's out-of-memory message, until W8's frees make it a run.
- `wasm/runtime/oracle/runtime.txt` departs from the seed in two places, on
  purpose: the allocator's bump stops with kava's out-of-memory message
  (and its text in the area) where the seed's wrapped its i32 or hit
  `unreachable`; and every block the runtime frees is a power of two, so
  its free files it under the class allocate takes it from (the seed's
  112-byte object was filed under 64's and never taken again): Arrays' new
  and Objects' new and grow ask one, a growth's old block is freed by its
  header's bytes (not its capacity times an item's, which fell short for an
  inline value record's stride), an ask past 2^31 stops out of memory, and
  the poisoned free traps on any other size, so the poisoned compare holds
  every program to it. Arguments' three blocks are the one exception: made
  once and kept for the run, never freed. Objects' new takes the bytes for
  every key's entry, and an object's record keeps no table
  (Memory_layout.object_record_bytes).
  checks/compare_wasm_runtime.exe writes the port's version of the file
  (runtime.ocaml.txt) for such a change.
- `wasm/census.txt`: the trap census, one line per compiled program (its
  traps, how many checked and how many kept), written by the lowering.
  It is not an output checked against node: it is held byte for byte, so
  a trap the lowering drops can't pass as a faster module, and each
  program's count is held to its `middle/programs` `.proved` trap count.
  A deliberate change takes the compare's new census by hand. Checked
  means a check that can fire, written at its operation; kept means a
  trap that can't fire on a value of its proved kind: a conversion that
  keeps its value, and wrapI32's, whose wrap is its whole operation.
- `wasm/lowering_refused.txt`: one line per program with a `.wasm-run`
  oracle that the lowering refuses "not compiled yet" (its path and the
  reason), written by the compare and held byte for byte, so a program
  that stops compiling, or a plant refused, is a difference until its line
  is taken by hand. gates_derived.shale counts the WASM RUNS line from it.
- `wasm/x86_compiled.txt`: the programs with a `.wasm-run` oracle that the
  x86 lowering compiles, one path a line, held byte for byte the same way
  by checks/compare_x86_programs.exe (the compiled list, the smaller one,
  so a plant x86 refuses changes nothing). gates_derived.shale counts the
  X86 RUNS and X86 CENSUS lines from it.
- `wasm/refusals.txt`: one line per program with a `.wasm-refusal`
  oracle, its outcome under this lowering (its "not compiled yet" text,
  kava's refusal, or `compiled`), written by the compare and held byte for
  byte, so a crash on a refused program fails it. A deliberate change takes
  the compare's new file by hand, as the census.
