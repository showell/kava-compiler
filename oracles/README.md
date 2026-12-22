# The oracles

What the compiler is held to, byte for byte, one folder for each part:

- `front_end/`: the front end's (the lexer, parser and resolver);
- `middle/`: the middle layers';
- `vm/`: the bytecode compiler's and the VM's;
- `wasm/`: the backends' runs, behaviour rather than bytes;
- `tree/`: the band's tree of chosen programs, scaffolding while the
  backends move onto it.

They are golden files: a compare holds each to the compiler's output, so
any change shows as a diff, a regression or a change made on purpose.

## The corpus is ours

Every program the gates compare lives once, in `test_programs/<key>` (or at
the root for a benchmark the races run, checks/corpus.ml); the folders here
hold its outputs only, each at `<layer folder>/<key><suffix>` (Steve: "The
problem is that there are two copies of something. The solution is to have
one copy."). scripts/one_copy.shale holds that. A new program goes in its
own folder of `test_programs/` (`front-end-extra`, `found-extra`,
`vm-extra`, `wasm/tests`), its outputs in each layer that holds it.

**A program states nothing about its own outcome** (Steve 12-22): its
verdict, a refusal, a stop, a trap or a run, is its frozen outputs at the
same key under each layer's `programs/` folder. Two listings hold the
verdicts no layer prints: `middle/held_refusals.txt`, each refusal of a
rule the port hasn't written yet (cost, contracts), typed by hand and
dropped when the port refuses the program itself; and `wasm/refused.txt`,
what wasm makes of each program of `wasm/tests/refused/`.

## Editing an oracle

An oracle changes only by a deliberate edit, committed with its reason. The
layer's gate (`scripts/middle_oracles_gate.shale`, `vm_oracles_gate.shale`,
`wasm_oracles_gate.shale`) holds the facts an edit could break, and the
compares hold the compiler to the edited bytes.

A program's printed files are regenerated, never typed: `shale
scripts/oracle_regen.shale` prints every one again in one process
(commands/oracle_reprint.ml, over checks/oracle_texts.ml, the printers the
compares use), writes the moved ones, deletes the ones the port no longer
writes, and runs the oracle gates. What moved is git's diff. The VM's runs
(`.out`, `.counts`, `.every.counts`, `.log`) are the port's VM's
(checks/vm_runs.ml). Two kinds are the wasm build's, written by the wasm
compare with `take=1` (scripts/wasm_programs_compare.shale, which
oracle_regen runs): a `.wasm-run`, kava's own run, frozen, and a
`.wasm-counted`, from its DIFFER line. Node is in no gate (Steve 12-21):
it looks at a new program's run once, by hand
(scripts/node_sanity.shale). A refused test whose stated refusal is the cost check's or
the contracts' (U6, U7, steps the compiler hasn't written; the refusal's
first word, `cost` or `contracts`) is held by that statement: the
compiler reads past it, and its files print what it does
(scripts/middle_oracles_gate.shale).

## The front end's (`front_end/`)

- `front_end/inputs/<key>.tree`: each `.js` input's resolved tree, or its
  first fault (`kava-tree 1`, front_end/ast_lines.ml).
- A `.kava` program's texts the parser reads: `<program>.kava.ExpectsAsCode.js`,
  and `<program>.kava.ExpectsCut.js` when that differs (no `expect`, no cut
  text). A program the reader refuses has none: its refusal is its middle
  oracles'.
- `test_programs/front-end-extra/`: inputs for paths the corpus never takes,
  one a lexer fault, a lexer rule or a parser or class refusal, each beside
  its accepted near miss (`<name>-near-miss.js`). The NUL-byte fault has
  none: kava takes the text as arguments, which can't hold a NUL.
- `front_end/DECLARED`: the node kinds and tags the tree printer can
  print, for scripts/oracle_coverage.shale.

## The middle's (`middle/`)

Checked by `scripts/middle_oracles_gate.shale`. For each `.kava` program
(and `test_programs/found-extra/`'s, a refusal at each of the ownership
rules' steps beside its near miss):

- `<path>.strip.js`, or `.strip.refusal` (`kava: <why> (line <n>,
  column <n>)`); kava is given
  the program's base name as its file;
- `<path>.found` (`kava-found 1`): the ownership rules' Found, or the first
  refusal up to them;
- `<path>.reader` (`kava-reader 1`, checks/reader_lines.ml): the reader's
  state, or the refusal before it;
- `<path>.proved` (`kava-proved 1`, checks/proved_lines.ml): what the type
  rules proved (judged or not, traps, fields, bindings, expressions,
  signatures), or the first refusal and its step.

## The VM's (`vm/`)

Checked by `scripts/vm_oracles_gate.shale`. Each output is what the command
printed, then `[exit <code>]`.

- Console inputs (tests, refused tests, the playground's console programs,
  its kava programs' strips): `.out`, `.counts` and `.every.counts` (the
  `--counts` lines on the doubling schedule and collecting at every
  allocation; `none` for a program that never runs), and `.places` for one
  that compiles (checks/bytecode_places.ml).
- Canvas inputs: `.canvas-places` and `.log`, the canvas log at
  `vm/goldens.txt`'s frames, keys and clicks.
- `vm/programs/vm-extra/`: `test_programs/vm-extra/`'s outputs, for limits
  the corpus never reaches.
- `vm/MANIFEST`: the playground's programs, in the page's order.

## The backends' (`wasm/`)

Behaviour, not bytes; checked by `scripts/wasm_oracles_gate.shale`, and run
by both backends' compares.

- `wasm/programs/`: the programs (each typed one beside its untyped
  original, kept for its `// arguments:` line), the trap programs, the
  races at small sizes, and the canvas modules. Beside each: `.wasm-run`,
  what it printed, then `[exit <n>]` (a
  run of `wasm/tests/` is node's lines running its strip, `commands/kava_strip`,
  with its arguments: `// arguments: a b`, or `// arguments-json: [...]`; a
  trap's message follows them, checks/trap_runs.ml holds it);
  `.wasm-counted` for a run that exits 0, the instructions our counted
  module ran; `.wasm-exports` for a canvas module, its export section. A
  program with exports names them (`// exports: a,b`) and its page's calls
  (`// export-calls-json:`), which checks/wasm_pages.mjs drives against node.
  A `.wasm-pages` beside a program holds its memory's pages after the run at
  or below it.
- A program wasm refuses lives in `test_programs/wasm/tests/refused/` and
  has no wasm output: its outcome is its line of `wasm/refused.txt`.
- `wasm/MANIFEST`: each race and canvas module, with its keep set.
- `wasm/runtime/oracle/runtime.txt` (`wasm-runtime 2`): the runtime block
  every module links in (scripts/wasm_runtime_compare.shale). Every block
  it frees is a power of two, filed under the class allocate takes it
  from; an ask past 2^31 stops out of memory; the poisoned free traps on
  any other size. Arguments' three blocks are made once and never freed.
  checks/compare_wasm_runtime.exe writes the compiler's version
  (runtime.ocaml.txt) for a change.
- `wasm/census.txt`: each compiled program's trap census (its traps, how
  many checked, how many kept), held byte for byte and to its `.proved`
  trap count, so a trap the lowering drops can't pass as a faster module.
  Checked: a check that can fire, written at its operation; kept: a trap
  that can't fire on its proved kind.
- `wasm/lowering_refused.txt`: each program wasm's lowering refuses, with
  why. `wasm/x86_verdicts.txt`: x86's verdict on every program, one line of
  tab-separated columns: the program's key, then `compiled`, or `refused`,
  the layer that refused it (`band`: the tree's builder and the lowering
  facts; `x86`: its walk), `line:column` (`-` for none) and why. Both are held byte for byte;
  gates_derived.shale counts the RUNS and CENSUS lines from them. A deliberate change takes the
  compare's new file.
- `wasm/method_inventory.txt`: what the same programs ask of the builtins,
  by receiver kind, and each Builtin_table row none calls; its columns and
  its take are in scripts/method_inventory.shale's header.

## The band's tree (`tree/`)

Scaffolding of the move of both backends onto the counted tree: it is
deleted when both fold over the tree. `tree/<key>.tree` is the counted tree
of `test_programs/<key>`, printed long by checks/tree_dump.ml and held byte
for byte by `scripts/tree_dumps_compare.shale`. The set of files is the list
of programs dumped, chosen rather than the whole corpus: fibonacci_bignum,
one or two programs for each family the tree compiles, and one for each
shared decision (inlining, if-conversion, a loop's span). A deliberate move
is `shale scripts/tree_dumps_compare.shale take=1`, each moved dump named
after `Expected:` in the commit message (scripts/commit_check.shale). A new
dump starts as an empty file.
