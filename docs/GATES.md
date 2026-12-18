# The gates

Three gates and two reports, run by one script, `gates.shale` at the
repository's root (beside `dune-project`, as the one entry a merge runs;
`scripts/` holds what runs on demand), in about a minute (61 s on the
2-core box, 2026-12-14). Every gate names
the risk it covers, what it costs and when it runs. A check that can't
name its risk doesn't run.

## The rules the design follows

- **A gate covers a risk we have,** not one roc-js-interpreter had, or one
  we might have someday.
- **Plants are one-time proofs.** When a test is written, the thing it
  guards is broken once, by hand, to see the test fail, and the commit
  message records that proof. The plant is never kept as a standing gate.
- **Cheaper ways to know a test can fail come first.** A byte-for-byte
  compare that names the first differing line is visibly able to fail, so
  it needs no plant. Whether the oracles reach a piece of code is told by
  the corpus itself: the coverage report below.
- **No held counts** of lint findings.
- **A check asserts facts and passes or fails; it never holds a tally**
  (Steve, 2026-12-18: "Each test should just pass or fail. It should
  assert a fact or facts about the world and fail if those facts are
  wrong."). A compare whose cases all pass asserts that its summary says
  so, every "A of B" equal and every "N differ" 0, and prints the counts
  for people without holding them (gates.shale's all_pass). A compare that
  sorts programs into kinds (read, refused at typing, a later layer's, ...)
  holds each program's kind in its own list,
  `oracles/middle/{strip,reader_strip,proved}_outcomes.txt`, and a program
  that moves is a difference naming it (Oracle_compare.outcomes_moved);
  `shale gates.shale take_outcomes=1` writes this run's lists, the
  deliberate move, whose diff names every program moved. A fact about one
  named thing is held exactly (fib's hot loop, 25 instructions a limb): an
  improvement fails until its commit moves the number, which is the
  signal. Still held as tallies, to go: PAGES, WALK OWNER CLASS's pairs
  and the wasm REFUSALS line (gates_held.shale).
- **Wall time is the budget.** The whole set targets under a minute.
  Anything slower runs only when what it guards has changed, by its own
  script, on purpose.

## The gates

| Gate | The risk it covers | Cost | When |
|---|---|---|---|
| 1. Build | type errors, and warnings left in (warnings are errors, but for the ones the dune flags turn off, which the gate's line lists) | seconds | always |
| 2. Tests | a builtin drifting from Roc's meaning; a compiler rule no oracle holds | under a second | always |
| 3. Oracle compare | the port disagreeing with its oracles on any corpus input; an oracle edited and not recounted; a token that disagrees with its source; an exception on a cut text; a fault text no oracle holds; the hand reader's facts disagreeing with `kava-reader 1`, or its strip text or refusal with kava's; the hand ownership rules' Found or refusal disagreeing with `kava-found 1`; the bytecode's places disagreeing with BytecodePlaces.roc's; the VM's output, counts or canvas log disagreeing with js-vm's or js-canvas's | about 25 s | always, from the lexer lane on |

**1. Build.** `dune build`, with warnings as errors in the dune flags. The
flags turn some warnings off (4, 9, 40, 41, 42, 44, 45 and 70 everywhere,
and 30 in front_end/); the gate's line lists each folder's, read from its
dune file, so the claim can't drift. With 70 off, a module without an
.mli exports everything, so warning 32 (an unused value) can't fire there.
No formatter gate. Three dependency rules run with it, each an allow-list
read from the dune files: wasm/ and x86/ each name only the front end, the
middle, lowering_facts/ and their own encoder (so neither backend reads the
other's), and lowering_facts/ (the lowering's facts, which every backend
reads) names only the front end and the middle, so no target's library or
code comes into it. Gate 3 holds the x86 backend's two lines (the x86
design's X1): scripts/x86_encodings.shale, the encoder against GNU as and
objdump both ways (binutils the oracle, never in the product), and
scripts/x86_programs_compare.shale, every program with a `.wasm-run`
oracle compiled to an executable, run, and held to it byte for byte.

**2. Tests.** `dune test`: the support library's (test/test_roc.ml), the
hand-owned compiler's (test/test_compiler.ml), the hand middle's
(test/test_middle.ml), the front end's on big flat inputs
(test/test_long_inputs.ml: lines, an array, chains of `+`s, `.map(...)`
links and the middle's walks, each 40,000 long, with the stack's
high-water mark held to its start (no growth), which catches a recursion
once per 4 items or more often past the 128 kB Linux maps at exec; the stack audit's sizes, 100,000 to 400,000, run
on demand in scripts/long_inputs_full.shale) and the VM's (test/test_vm_printing.ml, and
test/test_compile_growth.ml, a tripwire on Compile's work growing faster
than the program: the words one run allocates at N against 4N, bound 5,
the same on every run, so a busy box moves nothing). Then the name lint (scripts/name_lint.shale),
over every .ml under front_end/, commands/, checks/ and middle/, comments blanked first (the
stripper scripts/ocaml_comments.shale, which the fault-text inventory
shares, so a comment line starting with `and` is no binding): a binding at a line's start
(`let`, `let rec`, `and`) named is_/has_/can_ declares `: bool` as its
head's own result type (the compiler then checks it), and a record field
so named is `bool`; no such binding ends in _of/_for/_to/_from/_in/_by or
starts with not_/no_/non_, and no constructor starts with No_/Not_/Non_.
Its allowed() holds the owner's names, each by file and name with its
reason, and fails on an entry that names nothing. It fails when it reads
no file. Its header lists what it does not read (a second binding on a
line, `fun` parameters, labelled arguments); its commits record the
plants. test/test_roc.ml's expected
values come from Roc's repl or Roc's source, never from the library's own
output. test/test_compiler.ml's fault texts and positions are written by
hand, read from the Roc's source but never run by Roc. Every fault text
the compiler declares that kava can be given has an oracle too
(`oracles/front_end/extra` holds an input for each the corpus never raises), and
gate 3's fault-text inventory holds that: all but three of 113. Two are
"test only", the NUL byte and a source that is not UTF-8, since kava
takes its text as arguments, which can hold neither; their hand-written
expectations are the only check. The third is never raised (below).

**3. Oracle compare.** First the digest: `checks/oracle_digest.exe` hashes
every file under `oracles/front_end/inputs` and `oracles/front_end/extra` (its path relative to its folder, and bytes;
so an extra input edited and not refreshed fails too, and a moved folder changes no digest; the scripts name each
folder only through `.shale/prelude.shale`), and the gate fails
unless that is the `digest` line `scripts/refresh_oracles.shale` wrote into
`oracles/front_end/MANIFEST`, so an input or oracle edited, added or taken away and
not recounted (scripts/oracle_edit.shale) is caught before anything is compared; the files counted must be the
manifest's `files` too. Then, for each input under `oracles/front_end/inputs`, the
OCaml port prints its resolved tree (or the first fault, the lexer's or the
parser's, with its position), and it is compared byte for byte with the
`.tree` oracle beside the input (`checks/compare_resolved_trees.exe`,
through `checks/oracle_compare.ml`, which also names an input with no
oracle). On a mismatch it names the oracle file, the line number where
they first differ, and that line from each side. It stops at
the first file that fails and says how many passed before it. It refuses
a folder holding any file that is neither an input nor an input's oracle
(an orphan). The gate fails unless the inputs compared are as many as
`oracles/front_end/MANIFEST`'s `inputs` line says, that is above 0, and every one
matched.

Then **the token invariants**, which need no oracle
(`checks/check_token_invariants.exe`, its header states each rule): every
input under `oracles/front_end/inputs` (which holds the refreshed copies of
`oracles/front_end/extra`, so each input is read once) is lexed, and each token
must agree with its source. Its line and column name one byte of the text;
the source there is the token (a name's spelling; a punctuator's, which
must be on the check's own list of punctuators and the longest of them the
source starts with there, so `==` never splits into `=` `=`; a
number's longest text and its value bit for bit, a string's or a template
piece's text with the escapes decoded, a template piece ending at the
first unescaped backquote or `${`, and a head's or a middle's substitution
place at that `${`); the gap before it holds only blanks and
comments; it is New_line exactly when it is the first or a newline lies in
that gap; and End is the one last token, at the text's end. That holds for
every input what the token oracle held, the inputs whose parse faults
included, whose tokens no tree shows. Planted by hand when it was written:
a template piece's column one past its `}`, and New_line on every `)`;
each failed it, naming the token and the rule. Later, the punctuator rule:
`==` taken out of the lexer's list (so `x == y` lexed `=` `=`) failed it
at js/tests/refused/loose-equality.js. And for every input, its faults
included: each token's `offset` is its first byte (until F5 dropped it in
the middle-5-6 lane, `Lexer.spanned_tokens` was held to `Lexer.tokens`
here, its spans planted a byte late once); and each token's `end_offset` is the byte past
its spelling as the source shows it, found from the text, not the lexer
(docs/MIDDLE_TYPES.md, F6; planted: a `(`'s
`end_offset` one byte too far, failed naming the token and both bytes).
Then **the tree invariants**, which need no oracle either
(`checks/check_tree_invariants.exe`; checks/tree_invariants.ml's header states each rule): every
input under `oracles/front_end/inputs` the parser accepts must hold the facts the
front end adds for the middle (docs/MIDDLE_TYPES.md, "The front-end changes").
F2: its functions' numbers are distinct and run 0 to n-1 (planted: a
class's maker given the default constructor's number failed it at
extra/class-method-name-missing-near-miss.js), and a function inside
another has a lower number (planted: function bodies numbered as they
begin, not as they end, failed it at
benchmark_kava_programs/city.kava.ExpectsAsCode.js). F3: the token at each Assign's
and Update's operator position is its operator, spelled by the check's own
table (planted: a postfix Update's operator position set to its target's
failed it at benchmark_kava_programs/city.kava.ExpectsAsCode.js). F6: each
Written spanned node's span is the extent its operands, its own positions
and the tokens give, literals and object literals found from the token
beside their parent's operator (planted: a Binary's span ending at its
operator failed it at benchmark_kava_programs/city.kava.ExpectsAsCode.js,
19:41). F7: on
each resolved tree, the check's own scope stack names each declaration's
and each Local slot's place (its scope's serial, its index); places and
binding ids must pair one to one, each id below the program's
`binding_count`, each slot's index naming its own name, each scope opened
with a minted base (a node that opens none has no base, by its type)
(planted: scopes' ranges made to overlap by one failed it, a binding
shared by two places; a captured name given the innermost scope's base
failed it, a use's binding not its place's; both at
benchmark_kava_programs/city.kava.ExpectsAsCode.js). F8: the class table
the parser hands on beside the tree has exactly one entry per class in the
tree (a declaration holding a maker), keyed at its keyword; its name,
maker, declarator positions (Desugared, at the keyword), constructor,
own methods (instance ones in a methods table, static ones as
declarators) and parent (its instances' lineage) all agree with the tree
(planted: every entry's constructor number set to its maker's failed it at
extra/class-method-name-missing-near-miss.js; test/test_middle.ml plants
a wrong name, a dropped entry, an extra entry, a flipped static and a lost
parent).

Then **the cut fuzz** (`checks/fuzz_cuts.exe`): each input is cut short
at the start of every 101st token (gates.shale's `CUT_EVERY`), or of its
middle token when it has fewer, so every input the lexer reads is cut at
least once (about 2000 cuts, about 2 s), and each cut text must give a
tree or a fault, printed, never an exception. A cut leaves a construct
open where the parser can be, so it reaches fault paths and invariant
crashes whole programs don't.
When it was written, a cut at every token (154,201 cuts, 183 s) raised
nothing. Planted by hand: `Not_found` in place of statements_until's
refusal failed it on the first open block. Later, `Not_found` for the
decorator refusal, which only a small extra input reaches, failed it once
small inputs got their cut (before, an input under 101 tokens was never
cut).

The compare prints its time but is not judged by it (a time bound judges
the box as well as the code): a change that makes the parse or the printer
quadratic fails `scripts/compiler_growth.shale`'s `resolved` probe,
which counts the instructions instead.

Last, **the fault-text inventory** (`scripts/fault_texts.shale`, about
0.4 s): each fault text `front_end/` declares (a literal a fault-making
call takes, a fault record's `why`, one of the refusal-text functions'
arms, or any literal starting `unsupported: ` or `SyntaxError: `, with
the literals `^` joins to it; read as OCaml's lexer reads comments,
strings and character literals) must own some oracle's fault line. The
fault-making functions are found by what they do, not by name: a binding
that puts a parameter of its own into a fault record's `why`, or passes
one as the text of a maker already found, to a fixed point. The script's
FAULT_MAKERS must be that set exactly, and FAULT_TEXTS' functions (whose
arms are texts) must each be defined in its file, so a rename or a new
maker fails the gate instead of shrinking the inventory (planted: every
`refuse_here` renamed `halt_here`, and a new `stop_here parser text`
calling it; each failed, naming the function). A literal on the line
after its maker's call, and a literal a `^` joins on from the next line,
are read (planted: "a planted text" moved to the line after its
`refuse_here state` failed as held by no oracle; "unsupported: tagged"
`^` " templates" split over lines stayed one text). The limit, stated
in the script: a fragment a function joins into its text (name_here's
and after_part's `what`, after_part's `close`, expression_list's ~what)
is `.*`, so each call's fragment literal is no text of its own and the
oracles need hold only one of the function's whole texts. Each
oracle line is given to exactly one declared text: the most specific one
(the most literal characters) whose pattern matches the line whole, from
its start to its end (refuse_operator's text, which gets the operator
added where it is raised, by its start); a tie fails. So a text with
`^`-joined parts (`expected .*, found .*`) can't count another site's line
as its own; until cleanup-3's review it could, and name_here's "expected
a name to declare" counted as held while no oracle held it (it has
`oracles/front_end/extra/parser-name-to-declare-missing.js` now). The tests'
literals are given out the same way. The script's allowed() excuses
three, exactly, each with its reason: two
"test only", which test/test_compiler.ml must hold, and "a program that
never ends", never raised, since the end closes the program. It fails on
a text with no oracle and no excuse, on an excuse that matches nothing or
that an oracle now holds, on finding no text, and on stopping. The counts
it prints move with the code and are not held. It was the coverage
report's section until cleanup-3; there a stop only warned, and from the
lexer's rewrite (b0e1244, where `'"'` first appeared as a character
literal the scan read as a string) to cleanup-3 it stopped unseen. Planted
by hand when it became a gate: the character-literal rule turned off
(the script stopped; the gate failed); `refuse_here parser "unsupported:
a planted text"` in Parser.primary (the gate failed, naming it with "no
oracle and no test holds it"). With the attribution: a steal,
`refuse_here parser ("unsupported: " ^ token_text current.kind)`, whose
`unsupported: .*` matches every unsupported line (the old prefix match
counted it as held; now it owns none and fails); and a tie,
`("unsupported: deco" ^ ... ^ "rators")` beside "unsupported:
decorators" (the gate failed: "matches ... equally: make one more
specific").

Then **the middle layers' oracles** (`scripts/middle_oracles_gate.shale`,
about 0.5 s, most of it two walks of `oracles/middle/programs`)
(docs/MIDDLE.md): kava's `strip` and `checked` output, or its refusal, and
the `kava-found 1` oracle, for each `.kava` program of the corpus, written
by `scripts/refresh_middle_oracles.shale` into `oracles/middle/`
(oracles/README.md). Six checks, each planted by hand when written:
- *The digest*: `checks/oracle_digest.exe` over `oracles/middle/programs`
  must give the MANIFEST's `files` and `digest` (planted: a line appended
  to one `.checked.js`; failed, naming the refresh).
- *The stated refusals*: each `kava/tests/refused` program's oracle, in
  both modes, must be exactly `kava: ` and the refusal its first line
  states (`// refused: <why> (line <n>, column <n>)`), so the oracles agree
  with what kava/programs.shale holds kava to (planted: one `.strip.refusal`
  rewritten, the digest made to agree; failed, naming both texts).
- *The counts*: every program has exactly one output a mode, every output
  its program, and the programs and each mode's JavaScript outputs and
  refusals are the MANIFEST's counts (planted: one `.checked.js` removed,
  the digest made to agree, failed naming the program; `strip-js` misstated
  in the MANIFEST, failed naming both counts). They count each program's
  `.found` too (one a program; Found, and refused per step, as the
  MANIFEST's `found-found` and `found-refused` lines say), and read each
  back by the format (scripts/found_format.shale: a refusal's one line of
  five fields; a Found's four sections in order, each count its items,
  numbered 0 to n-1, of the format's fields), which the refresh also
  checks before it writes one (planted: a stripped program's `.found` made
  a refusal, digest check off, failed naming both counts; the format's own
  first run caught its author's miscount of an append's fields).
- *The found printer*: `oracles/roc/FoundLines.roc`'s git hash is the
  MANIFEST's `printer` line, so the `.found` oracles are the committed
  printer's output; the refresh refuses a printer with uncommitted changes
  (planted: a line added to the printer; failed, naming the refresh). Its
  steps are `KavaProgram.found_of`, the prefix `KavaProgram.read` goes on
  from, so they have one home in kava; the refresh holds
  `KavaProgram.Step`'s tags, the order of `found_of`'s `at_step` calls,
  and the printer's `step_word` to `FOUND_STEPS`, in order, before it
  seeds (scripts/found_format.shale's `step_words_drift`;
  checks/compare_found.ml ranks steps by that order; planted when this
  gate held it: two tags swapped, two `at_step` calls swapped with the
  union unmoved, a word misspelled, and KavaProgram.roc before
  `found_of`, with no `Step`; each failed, naming both lists).
- *Found agrees with kava strip*: each `.found` refusal, rebuilt as kava's
  line, must be its program's `.strip.refusal` byte for byte, and every
  program kava strips must have a Found (planted: a `kava/tests/refused`
  program's `.found` why rewritten, digest check off; failed, naming both
  texts). A Found's contents are `read`'s own by construction
  (docs/MIDDLE.md, "What holds the printer to kava").
- *The found extras*: each program of `oracles/found-extra/` (written to
  exercise the ownership rules, docs/MIDDLE.md, section 3) must be its copy
  under `programs/found-extra/` byte for byte, as many as the MANIFEST's
  `found-extras`; each Found there must hold an item; each refused one must
  be refused at exactly the U3 step (`tree`, `expects`, `found`) its first
  line states (`// Refused at `found`: ...`), and a Found's first line
  states none; each refused one must have its `<name>-near-miss` beside
  it, a Found, and each near miss its refused program; and the folder and
  its copies hold no subfolder, which the gate and the refresh refuse
  rather than skip (the refresh refuses uncommitted or untracked files
  there too). The `.found` oracles already pin every position, so this
  holds only the invariants (planted on a scratch copy: a Found emptied, a
  copy edited, a near miss refused, the count misstated, a refusal at
  another step than its first line states, a subfolder in each place;
  each failed, naming the file).
It never reads roc-js-interpreter. Its read budget (50,000) holds about
2,500 programs; past that it needs raising.

Each count the middle, VM and wasm gates hold against a MANIFEST, they
compare all at once: every count that differs is printed as a
`MANIFEST-COUNT <manifest> <key> <counted> (MANIFEST says <n>)` line, and
then the check fails. `scripts/oracle_edit.shale` reads those lines after
a deliberate edit (oracles/README.md, "Editing an oracle"): it recomputes
each digest, runs each gate, takes its counts and runs it again until it
passes, so the counts have one home, the gate.

Then **the VM's oracles** (`scripts/vm_oracles_gate.shale`, about 1 s)
(docs/VM.md, section 3): js-vm's output and its `--counts` line on both
collection schedules for each console input (the corpus, the refused
programs, the playground's console programs and its two kava programs as
kava strips them), and js-canvas's log for each canvas sample and rails
program, and for this repository's own inputs (`oracles/vm-extra/`,
limits the corpus never reaches), with the bytecode's places for each
input that compiles, written by `scripts/refresh_vm_oracles.shale`
into `oracles/vm/` (oracles/README.md). Three checks read them:
checks/compare_places.ml, checks/compare_numbers.ml and
checks/compare_vm.ml (below). The refresh itself checks that each run
collecting at every allocation prints what the doubling run prints, that
each sample's log is its golden, that the places printer refuses exactly
the console inputs js-vm refuses (no counts line) and no canvas input,
that no output holds Roc's
crash banner, that each line of the playground list is `<kind> <file>`,
and that oracles/middle's programs are its MANIFEST's digest before it
copies two strips from them. Six checks, each planted by hand when
written:
- *The digest*: as the middle's, over `oracles/vm/programs` (planted: a
  line appended to one `.out`; failed, naming the refresh).
- *The counts*: every console input has its `.out`, `.counts` and
  `.every.counts`, every canvas input its `.log`, every console input that
  compiles (its counts line is not `none`) its `.places` and a refused one
  none, and every canvas input its `.canvas-places` (a canvas log's `js: `
  line is a refusal or a rails stop alike, so every canvas input must
  compile: the refresh stops on one that doesn't, for the owner to
  decide); nothing else is there,
  each output ends `[exit 0]` or `[exit 1]`, a counts file is a start-up
  line then a counts line, or `none`, on both schedules alike, the
  start-up line the same in every counts file (planted: one file's
  start-up made 43; failed, naming both files), and the counts are the MANIFEST's
  (planted: `logs` misstated in the MANIFEST; failed, naming both counts).
- *The stated refusals and stops*: each js/tests/refused program's `.out`
  ends `js: ` and what its first line states, exit 1, and each
  canvas_rails program's `.log` ends `js: ` and its `// stops:` text, exit 1
  (planted: one refusal's line rewritten, the digest made to agree; failed,
  naming both texts).
- *The playground*: each program the MANIFEST's `playground <kind> <file>`
  lines name (js/playground_list.shale's, at the refresh) has its oracle,
  and the names by kind are the MANIFEST's `playground-kava`, `-console`
  and `-canvas` (planted: a canvas line's file renamed in the MANIFEST;
  failed, naming the missing `.log`).
- *The extras*: oracles/vm-extra/*.js are the inputs under
  `programs/vm-extra/`, byte for byte, as many as the MANIFEST's `extras`
  (planted: a line appended to one extra; failed, naming the refresh).
- *The strips*: the 2 kava strips here are oracles/middle's byte for byte
  while oracles/middle is at the MANIFEST's `middle-commit` and
  `middle-digest`; once the middle is refreshed alone, a strip that differs
  is a WARN naming the stale copy (planted: a line appended to one of
  oracles/middle's strips; failed, naming the copy here).
It never reads roc-js-interpreter.

Its seventh check, **the places printer**: oracles/roc/PlacesDump.roc
(the app) and BytecodePlaces.roc (the module) are the files the
MANIFEST's two `places-printer <file> <git hash>` lines name; the refresh
refuses uncommitted printer files.

**The bytecode oracle retired at the VM cutover's S8.** Until then every
console input had a `.dump`, js-dump's bytecode (and every canvas input a
`.canvas-dump`, this repository's Roc printer's), and gate 3 held the
port's Compile, printed by vm/bytecode_lines.ml, to it byte for byte, with
js/dump/loop.txt too. It was the cutover's guard: S2 to S7 reshaped
Compile's input and the bytecode's types, exactly what a byte-level
instruction compare protects. Once the VM read the hand Ast alone (S7),
the owner retired it, and bytecode_lines.ml, BytecodeDump.roc and
BytecodeLines.roc went with it. What only `.dump` held, and nothing holds
now:
- every operand: the places print each placed instruction's tag and
  place, never its operands (Binary's operator, GetProperty's key,
  MethodLookup's name, Call's count, TemplatePart's text), and the
  instructions that carry no place (pushes, local loads and stores, boxes,
  jumps) not at all. On a path a program takes, a wrong instruction or
  operand shows in its output or its counts, unless it changes neither on
  either collection schedule (two equivalent instructions, another slot or
  box layout, a jump to an equivalent target, a capture list in another
  order). The places' `<pc>`s still pin where each placed instruction
  stands, so a reordering that moves one fails the places compare;
- any wrong instruction or operand on a path no program takes;
- the callee text a call carries (`Call(1, "a.b")`, `CallSpread("f")`),
  which the `is not a function` message prints, for a plain call and a
  spread call alike, and only on that error's path (Construct's callee,
  which `is not a constructor` prints, vm/builtin_rules.ml, `.dump` never
  held);
- a canvas program's bytecode beyond what its log shows at the recorded
  frames, keys and clicks.
What holds the compiler now: the end-to-end compare (each console
input's output and its steps and cells on both schedules, each canvas
log), the places compare (every place an instruction or declaration
carries), and the refusals' stated texts. The bytecode's form is free to
change (the speed work's P5 owns it) as long as those hold.

**The places oracle and its compare** (`checks/compare_places.exe`, about
0.2 s; gate 3's `vm places N of N` line). The bytecode carries source
places the backends join their facts by (a declaration's `at`,
MakeArray's, GetIndex's), which no output prints; so the refresh writes,
for every console input that compiles, `<input>.places`, and for every
canvas input (each must compile), `<input>.canvas-places`:
oracles/roc/BytecodePlaces.roc's text, run by the places printer app,
oracles/roc/PlacesDump.roc. Its format, per code:
`code <n>[ (main)]: form <Form>`, then `declaration <slot> <line>:<column>`
for each declaration, then `<pc>  <Tag> <line>:<column>` for every
instruction that carries a place (MakeClosure's is its function's), and
last the program's `frame Slot <n>`, `frame Boxed <n>` or `frame none`.
The trees some instructions carry (Construct's callee, IterStart's and
AppendSpread's source, a destructure's origin) are not printed. The port's
places are printed by a hand printer, `checks/bytecode_places.ml`, and
held byte for byte; their count must be the VM MANIFEST's `places` plus
`canvas-places`. The VM gate checks that every compiled console input has
its places oracle and a refused one none, each ending `[exit 0]`, and that
the printer is the one the MANIFEST's `places-printer` lines name.
Planted when written: a column + 1 in one `.places` file failed the
compare, naming the file and line. This oracle outlived the bytecode
compare (S8): it retires only when the backends' own oracles hold their
joins.

The VM gate's last two checks, **the numbers oracle** and **its copies**:
oracles/vm/numbers/ (`vm-numbers 1`, scripts/refresh_vm_numbers.shale's)
holds each group its MANIFEST names with its line count, and nothing else;
oracles/roc/NumberDump.roc is the printer the MANIFEST's `printer` line's
hash names, and its MANIFEST names the VM MANIFEST's seed commit. Its
copies are held when it is seeded: scripts/refresh_vm_numbers.shale
checks, before it writes, that each piece of the printer's code marked as
copied (`# copy: <File>.roc after: <anchor>` to `# end copy`:
BuiltinRules' Math lambdas, Canvas's heading and direction) is
js/roc/<File>.roc's in its place, the anchor on one line and the piece's
lines one after the other within 8 lines of it (trimmed, comments left
out, `BuiltinRules.` and `Canvas.` taken off), so a change to the Roc the
printer repeats stops the seed (planted when the gate held it:
`floored + 1.0` made `floored + 2.0` in the round piece failed it, naming
the piece). Then **the numbers compare**
(`checks/compare_numbers.exe`, about 0.4 s), the VM's V1 (docs/VM.md,
lane 3): each line's call made again from the line's own inputs, by the
transpiled ValueRules and the library's F64, and the line written again,
byte for byte; every one must match, as many as the MANIFEST's lines.

Then **the VM end to end** (`checks/compare_vm.exe`, about 10 to 18 s,
bound 60 s, lane 5's minute), the VM's V5 and everything under it
(docs/VM.md, lane 5): the transpiled VM run by the hand drivers' bodies
(commands/vm_commands.ml: JsVm.roc's and JsCanvas.roc's hosts, options,
frames, keys and clicks; commands/js_vm.ml and commands/js_canvas.ml are the
commands; the compare calls their argument handling, js_vm_main and
js_canvas_main, with the arguments the refresh passed). Each console input
(an `.out` beside it) runs as js-vm three times, as the refresh ran it:
plain, what it printed with `[exit <code>]` against `.out`; with
`--counts`, its counts line (`none` for a program refused before it ran)
against `.counts`; and with `--collect-at-every-allocation --counts`
against `.every.counts`. The counts must have the refresh's shapes
(START_UP, then COUNTS, the program's own counts) and stand where js-vm
prints them, together, last on exit 0 and just before the last line on
exit 1, and each counted run without them must be the plain run, with
its exit code. Each canvas input (a `.log` beside it) is recorded as
js-canvas, a sample at goldens.txt's frames, keys and clicks, a rail at 3
frames, against `.log`. One exception to a new builtin moving only the
start-up line: a canvas program that hears collections is told cells and
live with start-up's in them (Canvas.sweep), so a new builtin moves its
log too (`garbage_collection_heard.kava.log`). It prints a line a kind (`vm out`, `vm counts`, `vm
every counts`, `vm logs`: N of M match), each differing input's first
differing line after them; gates.shale requires each kind N of N, as many
as the VM MANIFEST's `out-exit-0` and `out-exit-1` (the console kinds) and
`logs` and `rails`. A run that raises differs. Planted when written, all
at once in a scratch copy of the oracles: `[exit 0]` made `[exit 1]` in an
`.out`, a digit added to a `.counts`' steps and to an `.every.counts`' live,
a frame's number changed in a sample's `.log`; each kind failed, naming the
file and line.

Then **the linear-time tripwires** (`scripts/linear_time_tripwires.shale`,
about 12 s of CPU), which hold that a loop shape the VM runs in linear
time stays linear, and **the compiler's growth**
(`scripts/compiler_growth.shale`, about 56 s of CPU), the growth checks
whose hazard is a scan that allocates nothing, moved out of dune test's
CPU timings (q214). Each probe (a program under `checks/linear_time/`, run
as js_vm.exe runs it, or a compiler workload: the resolved-tree compare's,
claims_measured, typed, the escape analyses and Lower_refusals on
`test/growth_shapes.ml`'s programs, the inliner's planner alone, and
each backend whole, wasm and x86, from kava's read to the bytes) runs
at N, 2N and 4N, every run
counted alone in a single run of `test/growth_counted.exe` under
valgrind's callgrind (`scripts/counted_growth.shale`; inputs are built
uncounted, through `test/counted_stubs.c`'s client requests). A count is
the same on every run whatever the box is doing, and it sees a scan that
allocates nothing (which words miss). The collector's own work is not
counted (`test/counted_stubs.c` turns counting off through OCaml's GC
timing hooks), and each count starts from a compacted heap: collections
run when the heap's thresholds are crossed, not in step with a
workload's size, and counted they swung x86:integer_body's k between
339, 439.7 and −241.9 by the probes before it (q246). Allocation itself
stays counted, and words see it.

The verdict is the quadratic term: for counts c(n) = a + b n + k n²,
c(4N) − 3 c(2N) + 2 c(N) = 6 k N², so k, the instructions a pair of items
costs, is read with the start-up and the linear work cancelled. A
quadratic term adds to k whatever the linear work (the typed plant below
added 32 at N = 100, 250 and 500 alike), so each probe's bar is its
pristine k plus the cheapest quadratic it must catch, named in its table
line. Lumpy linear work (a table resized, a step in a cost) moves the
pristine k; N sits where that is small, and past a probe's step in cost
(the call chain's and the ring's, which read as a negative k across
them). Counts in one order of probes are the same on every run, but a
probe's k can move by tens with the probes before it (a collection's
timing); with the collector out and the heap compacted (q246) that is
about 3 (x86:integer_body read −22.0 to −19.5), and the escapes bars
keep their room. `read` was dropped as
typed's duplicate: typed runs Kava_program.read, about 85% of its count.
A known cliff is quadratic by decision, and fails when its k drops under
2. No clock judges a probe: a run past its CPU budget fails as a
runaway, and a wall timeout of 600 s stops one that would not end.

Planted (q214), each uncommitted and reverted:

| plant | probe, N | pristine k | planted k | bar |
|---|---|---|---|---|
| an indexOf over the whole text on one pass in 64 | index_of_scan.js, 376 | 0.0 | 1.3 | 1.0 |
| Heap.Properties never builds its key index | object_dictionary.js, 80 | 3.9 | 91.8 | 20 |
| a List.length of the parameters at each root | claims, 1000 | 0.0 | 7.0 | 2 |
| expect_span_at scanning the spans one by one (C3) | typed, 150 | 4.5 | 36.5 | 15 |
| a List.length of the tokens so far at each token | resolved, 5 | 213 | 22,011 | 1000 |
| a hash of every function's name at each function in module_of_read (q241) | wasm:call_chain, 40 | 236.5 | 405.6 | 330 |
| a List.length of the functions at each function in module_of_read, the flakes re-review's (q241) | wasm:call_chain, 40 | 236.5 | 243.5 | 330: not caught |
| a scan of the body at each instruction in Encode.write_body (q241) | wasm:appends, 100 | 65.4 | 565.4 | 150 |
| a hash of every function's name at each function in Program_executable (q241) | x86:integer_chain, 40 | 419.6 | 596.6 | 520 |
| a List.length of the assembly's items at each item in Program_executable (q241) | x86:integer_body, 50 (and integer_chain, 40) | 339.0 (419.6) | 6639 (7588) | 450 (520) |
| the same, the collector out (q246) | x86:integer_body, 100 | −22.0 to −19.5 | 6280 | 60 |
| a scan of the call graph's units at each unit in Inlining.decided (q246) | planner:integer_chain, 200; planner:wide_calls, 200 | −0.2; −0.5 | 14.7; 13.9 | 5; 5 |
| a List.mem of the hot calls listed so far at each, Inlining.decided as it was (q246, fixed) | planner:wide_calls, 200 | −0.5 | 95 | 5 |
| each function's edge guard spelling its type's whole check, Check_texts.edge_guards as it was (q174, fixed) | reader:wide, 40 | −0.8 alone (6.1 in the gate's order) | 1264.4 | 15 |
| a visit of the record's fields at each use, in Check_texts.edge_guards (q174) | reader:wide, 40 | −0.8 alone | 23.6 alone | 15 |
| a hash of every function's name at each function | escapes: loop_chain 60, call_chain 280, ring 160, linked_chain 80, linked_ring 60, wide 20 | 67, 5, −52, 28, 16, 36 | 239, 174, 120, 199, 188, 205 | 140, 60, 90, 100, 90, 110 |

**The stages and their probes** (q241): every stage from source to bytes
runs under some counted probe, so a quadratic in any of them moves a k.

| stage | counted by |
|---|---|
| the front end: lexer, parser, resolver, the tree's printing | `resolved` (and `typed`, through read) |
| the middle, Kava_program.read: reader, tree, expects, ownership, claims, the type rules | `typed` (expects), `claims`, `reader:wide` (a record of N fields that N functions take) |
| Comparators, Program_facts | `escapes:`, `refusals:`, `wasm:`, `x86:` |
| Lower_refusals, Lower_exports' check | `refusals:<shape>`; `wasm:` (no exports) |
| Value_records, Escapes, Liveness, Scalar_sites, Pass_reset | `escapes:<shape>`, `wasm:` |
| Owned_frees, String_counts, Wasm_inlining, Proved_checks, Unrolled_loops, Wrapped_remainders | `wasm:` (Proved_checks `x86:` too) |
| Lower, the sort routines, the runtime block and groups, Outlining, the module's assembly, Encode | `wasm:call_chain` (many functions), `wasm:appends` (a long body) |
| x86: Call_graph, Walk, Select, Allocate, Assembly, Elf | `x86-uninlined:integer_chain` (many functions), `x86:integer_body` (a long body) |
| the inliner's planner, Inlining.decided (its call graph, sites, sizes and plans) | `planner:integer_chain` (a call chain), `planner:wide_calls` (a body calling many functions) |

The backends' probes use the shapes their programs reach: no comparator,
Map, export or string method, so the routines only those reach are
counted at their stubs. The bars on whole backends are wide (pristine k
of hundreds, lumpy linear work: a collection's timing, a table resized),
so they catch a quadratic of about 100 instructions a pair; the flakes
re-review's List.length of the functions at each function (about 7 a
pair) passes them, as the table above shows. That class is held instead
by gate 2's scan-in-walk lint (`scripts/scan_in_walk_lint.shale`, whose
header says what it reads and what it can't see): no List.length, nth,
mem, assoc, exists or find of a list inside a walk over that same list,
nor of a list reference guarding its own push (a set kept as a list,
`if not (List.mem c !calls) then calls := c :: !calls`, the planner's
quadratic of q246), each short list allowed by name with its reason.

**Every words check has a counted twin, or is owed one.** A words check
(test/) sees allocation; its twin, counted, sees a scan that allocates
nothing.

| words check | counted twin |
|---|---|
| test_wasm_escapes.ml `grows`, nine shapes | `escapes:<shape>`, the same nine |
| test_wasm_escapes.ml `lowering_grows`: wide, many_params | `refusals:wide`, `refusals:many_params` (Lower_refusals); module_of_read on these shapes owed (`wasm:wide`, `wasm:many_params`: pristine k 1,500 and 12,500 at N = 10 and 8, liveness's bit sets, so bars there would catch little) |
| test_middle.ml read and typed at 8,000 and 32,000 expects | `typed` |
| test_middle.ml `found_words`: item-giving chain, owned joins at ifs, inout chain | owed |
| test_middle.ml the bindings walk and receiver kinds; a class chain's parse | owed |
| test_typing.ml parameters filled; the class checks over a chain | owed |
| test_typing_walk.ml settle (sums, ternaries), a wide record typed | owed (`typed` runs the walk on expects only) |
| test_compile_growth.ml, the VM's Compile on nesting | owed (the `js:` tripwires count VM runs, not Compile) |

Each owed twin is a growth_counted.ml probe over the words check's own
program, about 1 to 3 s of CPU each under callgrind.

Then **the trap texts** (`checks/trap_texts_in_checked.exe
oracles/middle/programs oracles/wasm/programs`, about 1 s), U8-b's check:
the words `Middle.Trap_texts` gives each trap, against oracles already
owned, both ways. Each program with a `.checked.js`, read by
`Middle.Kava_program.read`: every trap outside its expects has its quoted
operation and place there as the two JavaScript strings checked mode
passes its helper (`"`+`", "f.kava, line 6, column 10"`; a conversion's
place alone; a wrapping or keeping conversion's nothing), and every such
string in the file is some trap's. A program with no `.checked.js` is
judged by `checks/strip_refusals.ml`'s rule: a later layer (U6's cost
check, U7's contracts), the middle's same refusal, or a difference. Then
each `.wasm-run` under `oracles/wasm/programs` that prints a `kava:` line
prints one of its program's traps' `Trap_texts.messages`. gates.shale
holds its lines exactly: `trap texts: 2814 of 2814 traps' strings in 820
programs' checked builds (105 traps print nothing); 575 programs the port
refuses alike; 208 programs a later layer; 0 differ` and `trap runs: 37 of
37 runs that trap print one of their traps' messages`. The corpus's runs
reach few message kinds, so test/test_middle.ml holds one trap of each
kind, its messages whole, `(Math).abs` beside `Math.abs`. Planted when written: a wrong
quoted word (`[ ]`), a wrong message word and a column one past, each
failed it. Its first run found U5's anchors wrong (every operator at the
trap's position), fixed at the cause: 1605 differences, and 9 of 37 runs.

Then **the reader strips** (`checks/compare_reader_strips.exe`, about 1 s),
the middle's end-to-end compare for its one written unit, U1+U2
(docs/MIDDLE.md): every program under `oracles/middle/programs`, read by
the hand reader (`middle/`), its strip edits applied as kava's strip mode applies them (each
`expect` erased), against kava's `strip` output or refusal, byte for byte.
A reader that breaks (a Crash, an Invalid_argument, two of its edits
overlapping) differs before any kind is chosen. The reader is the middle's
first layer, so the driver puts each other program in one kind, every one
counted: a match; a match once the conversions the type
rules prove are erased (U5 writes those); a match end to end, a refusal the reader
passes that the program's `.proved` oracle places at a step the middle
has, held byte for byte to the middle's own refusal
(`Middle.Kava_program.typed`, every step it has; sound since kava passed
every step before the one that refused); refused by a later layer, not
compared: kava's cost step's refusals (U6: a `cost:` refusal `.proved`,
which runs no cost check, doesn't make; the claims step's `cost:`
refusals are `.proved`'s own, so compared) and the contracts' (U7, as
`.proved` places them). A refusal the rule places nowhere differs.
`checks/strip_refusals.ml` states the rule, and test/test_middle.ml holds
it. The last two kinds: differs only
on lines calling a later layer's other strip edits (a division, a wrap,
kava's search or `.take(`, which only U3 and U5 write, plus the
`$kava_take` helper strip mode appends: the driver checks the two texts
have the same lines and that each line where they differ holds such a
call, so every other line is compared); and differs, which fails the
driver, naming each with its first differing line. gates.shale's
`READER_STRIPS` holds the summary line exactly, so a program moving
between kinds fails too; a new unit or a middle refresh moves it on
purpose. Planted once each: the `expect` deletions left out of the erasure
failed it, three programs named; a crash in `Kava_reader.program`
(`ignore (U64.minus 0 1)`) for two programs, one a later layer's refusal
and one with later edits, failed it, both named as broken; and one line
without a call changed in city.kava's oracle (a later-edits program)
failed it, that line named.

Then **the found compare** (`checks/compare_found.exe`, about 1.5 s), U3's
(docs/MIDDLE.md): every program under `oracles/middle/programs` read by
the steps of KavaProgram.read up to `found_in` that the port has (tokens,
the reader, the tree, the expects' check, the ownership rules), printed as `kava-found 1`, against
its `.found` oracle byte for byte. A run that raises differs first. Then
three kinds, each counted: a match (a Found, or a refusal by a step the
port has); refused by a later layer (the oracle names one of U4's steps,
KavaRules' claims, ghosts, defaults, math, searches or builtins, which
the port doesn't run), not compared line by line, but only when the
port's answer agrees with kava having reached that step (a Found, or a
refusal at a later step); and differs, which fails the driver, naming
each program's first differing line, or, for a later-layer program the
port refuses at an earlier step, both steps. It runs the hand middle:
Middle.Kava_reader, then Middle.Ownership.parse_blanked,
Middle.Expects_read_only and Middle.Ownership.found (the hand U3).
The steps' order is
scripts/found_format.shale's `FOUND_STEPS`, their one home: gates.shale
passes it to the driver, and the middle refresh holds FoundLines.roc's
`Step` to it before it seeds. Where the port departs from the Roc on
purpose (the owner's call), the oracle says the port's outcome, edited by
hand (oracles/README.md, "Editing an oracle"), so the compare holds every
program to its oracle alike. gates.shale's `FOUND` holds the summary line exactly.
The same run takes the handover census (W8, the wasm design's Q3): U3's
proved holds and owned handovers (Ownership_facts' `held` and
`handovers`), which no oracle prints, held by `checks/handover_census.ml`
to sources the code recording them doesn't use. In each found program:
the holds are exactly the resolver's variables of each `own` declaration
and each parameter written `own`, `lent` or `inout`, with their modes;
each spend the walk made of an owned variable (its own record, through
`Ownership.found_with_spends`) is a handover's, by variable and line, and
each handover a spend's; and each handover's destination is the one the
tree gives a value written at its place (a walk of the tree's own), or
Captured at a function's place. A program breaking one fails the driver,
named. Planted once each (dropping the hand-over's record, dropping
Captured, labelling a return Stored, a method's hold off by one): each
made it differ. Its line counts the handovers by where they go, so a drop
in one kind shows: `handovers: H in P programs (r returned, t thrown, b
bound, u unpacked, s stored, o own arguments, p printed, c captured);
holds K (o owned, c owned const, i inout, l lent); S owned spends, each a
handover's; D differ`.
Planted once each, on the generated U3, before the hand U3 (middle/ownership*.ml) replaced it: the bridge turning every local
slot Undeclared (failed, programs named with their moves and appends
lost); the printer
writing take-calls for takes (failed, the take programs named); every
program whose oracle refuses at `defaults` refused by the port at `tree`
(failed, 39 named with both steps).

Then **the wasm programs compare** (`scripts/wasm_programs_compare.shale`,
its WASM RUNS line derived by gates_derived.shale): every program with a `.wasm-run` oracle,
under `oracles/wasm/programs/` (its count held to `oracles/wasm/MANIFEST`'s
`runs`) and `oracles/wasm/extra/` (held to that folder's MANIFEST, one
program a line, each expected output node's), compiled to wasm by
`wasm/lowering/` (`checks/compare_wasm_programs.exe`) and run under node by
`checks/wasm_programs.mjs`, a WASI host of fd_write, proc_exit, args_sizes_get
and args_get (each program's arguments from its `// arguments:` or
`// arguments-json:` line, its untyped twin's under wasm/tests, or the
MANIFEST's `race-input`): what it
wrote to files 1 and 2, then `[exit <code>]`, byte for byte the oracle. A
program the lowering doesn't compile yet is counted by its "not compiled
yet" reason and held by name, one line each, in `oracles/wasm/lowering_refused.txt`
(byte for byte; a new plant adds its own line, and no held count moves); kava refusing a program with a run oracle, or the lowering
stopping on kava's bug, is a difference. A missing oracle fails it.
Argument 0 of every run has the length of the Roc's own runs'
(`checks/wasi_host.mjs`'s `ROC_PLAIN_ARGV0`, 48 bytes; the runtime keeps
argv[0] on the heap). Its line: `WASM RUNS: r of T run and match; k refused
not compiled yet; d differ`. The same run holds the pages (W8, the wasm
design's 2.2): each program with the Roc's `.wasm-counted` has the Roc
module's memory pages after its run, and ours must be at or below them; a
program above is named with both figures and counted in the line, not
failed, so the line rises as W8's frees land. Its line: `PAGES: p of P at
or below Roc; m above (named)`. Each program is also built with the
poisoned free (the design's F7; `wasm/strings_runtime.ml`'s `Poisoning`,
chosen by `Program_module.compiled`'s `free_body`): a freed block is filled
with 0xFF and never handed out again, so a value read after its free reads
poison. The poisoned module must print the oracle too. Its line:
`POISONED: q of Q run and match under the poisoned free`. The runtime
compare holds the poison itself: a plant there uses a string after its
free, which the listing free answers stale and the poisoned free answers
as 2^64 - 1 units.
The trap census (lowering_facts/trap_census.ml: one outcome per trap,
checked, kept, or elided where Small_products or Range_facts proves it can't fire) is held too: `oracles/wasm/census.txt` byte for byte, and
each program's count against its `.proved` trap count; a difference in
either counts in `d`. Its line: `TRAPS: n of n recorded; c checked, k
kept; 0 moved, e elided`. Each compiled module's size and md5 are held the same way,
by `oracles/wasm/modules.txt`, so a change to what the lowering writes names
every program it moves (taken deliberately, in the commit that moves them). Every program with a `.wasm-refusal` oracle (the
Roc's refusal, in words that are not ours) is compiled too, so a crash
there is a difference: its outcome (our "not compiled yet" text, kava's
refusal, or `compiled`) is held byte for byte by `oracles/wasm/refusals.txt`.
Its line: `REFUSALS: n programs the Roc refuses, each held: r refused not
compiled yet, k refused by kava, c compiled`.
The export boundary (W6b) is held in the same run. Each canvas module is
compiled with the exports its MANIFEST `canvas-module` row names, and its
export section, one export a line, is held byte for byte to its
`.wasm-exports`. Its line: `EXPORTS: e of E canvas modules' boundaries
equal`. Then `checks/wasm_pages.mjs` drives each module with exports (the
pages, the raster, and the extra plants with a `// exports:` line) the way
its page does: it supplies only fd_write and proc_exit, calls `_start` with
no catch, and sets `heap` back before each frame. The call sequence is
ported from the Roc's canvas/campfire/wasm_convention.js and
canvas/queens/queens_wasm.js. The same calls go to the module's strip under
node. Each answer, and each array passed, must be equal item for item, and
`_start` must print what the strip's top level printed. A scene, which may
keep state across frames, is also swept through its stinger window (31 to
34 s, every 0.25) and resized and back. A plant's call may expect a trap,
which must be exactly its text. Its line:
`FRAMES: f of F page calls equal to node over the strip`. Each page module's
poisoned build is driven the same; a module with exports frees nothing, so
no call may differ: `POISONED FRAMES: f of F page calls under the poisoned
free equal to node over the strip`.
Then `checks/wasm_counted.mjs` holds the counts (W7). Each program with the
Roc's count (a `.wasm-counted` under `oracles/wasm/programs/`) is also
compiled counted by `wasm/counter.ml`, which ports Counter.roc's rule
exactly: at each block's start, an exported i64 global `counted` gains the
block's static instruction count. Counter.roc's expects are its unit tests
(`test/test_wasm_counter.ml`). The counted module must print its
`.wasm-run` byte for byte, and its count must be at or below the Roc
module's, unless `oracles/wasm/count_exceptions.txt` names the program, an
optimization and its measured time gain (the wasm design's Q6). A stale
exception is a difference. A program above is named and counted in the
line rather than failing it, so the held line falls as W8 on land. The
races' counts are reported, not held, since their sizes are small. The
hand count is wasm/counted.shale's, ported: a loop of n trips counts
exactly the constants worked out by hand in `compare_wasm_programs.ml`, plus
the printing's cost, measured, the same on a second run, with the
uncounted module printing the same. Every count, ours against the Roc's,
goes to the folder's `counted-table.txt`. Its lines: `COUNTED: c of n at or
below Roc; x excepted (named); m above (named); k of K Roc-counted programs
compiled, r races reported` and `COUNTED HAND: ...`. gates.shale prints the
`COUNTED:` line as a report and holds only `COUNTED HAND` (Steve 12-16:
racing ourselves is the measure now, so a count against Roc's is watched,
not held; the focused races count instructions kava against kava).

Then **the no-crashes sweep** (`scripts/wasm_no_crashes.shale`, which runs
`checks/wasm_no_crashes.exe`): every `.kava` under `oracles/` (middle and
wasm, typed and untyped, with an oracle or not) compiled as
`commands/kava_to_wasm` compiles it, with no exports. Each program kava
accepts must compile or be refused by name ("not compiled yet: ..."); the
lowering stopping on kava's bug (kava_to_wasm's exit 3) or any other
exception is a crash, listed with its program and grouped by cause, and
fails it. Planted once: the untyped string-search copies, before the
lowering took an operator typing keeps no shape for as JavaScript's own
(Node_kinds.operator_kind), crashed it (9 crashes, 4 causes, at the sweep's first
run). Its line: `NO CRASHES: n of n programs kava accepts compile or are
refused by name`.

Then **the browser targets** (`scripts/browser_targets.shale`, 14 to 18 s
in a gates run, three measured 12-17; about 30 s alone beside a build):
the three oracle compares and two unit tests (test/test_js_word.ml,
test/test_big_indices.ml) built afresh, dune's cache off, for
js_of_ocaml (a 32-bit int) and wasm_of_ocaml (31 bits). It fails on any
warning that an integer constant passes either int, on either unit test
failing on either target, and on the numbers compare differing from its
expected lists (browser/numbers_differ.js.txt and .wasm.txt). Joined the
gates on 12-17, after it had failed unseen for two days: Text_value's
guard `byte_index > 0x7FFF_FFFF` was `> -1` under wasm_of_ocaml, so every
non-ASCII text's UTF-16 index was refused there (now
Text_value.int32_holds, a round trip through Int32).

Then **the programs compare** (`scripts/programs_compare.shale`, which
runs `checks/compare_programs.exe` and then node): the old repository's
real programs, whole, end to end, so nothing that works today regresses
quietly. `oracles/programs-extra/PROGRAMS` lists them in a fixed order
(its header says the fields): the benchmark races' contestants, the
playground, the x86 kernels, `kava/lib/scene.kava`, the campfire's raster,
and the 15 `.program` compositions (the squares race and examples, the
campfire's, the corner's, the font's and the queens' digests, pages and
reports, and fractal_tree and ticking_clock on kava/lib/math.kava), put together from their pieces, which
`oracles/programs-extra/inputs/` holds under the old repository's paths, as
its program_pieces did. For each: the middle accepts it, or refuses it at
the listed step with the middle oracles' own refusal line; an accepted
program's strip text (`Middle.Kava_output.strip`) runs on the VM, as js-vm
or, for a canvas program, as js-canvas at `oracles/vm/goldens.txt`'s
frames, keys and clicks, and what it printed, then `[exit <code>]`, must be
the expected file: for a console program
`oracles/programs-extra/expected/<path>.out`, for a canvas one its js-canvas
log in `oracles/vm` (the path its source names, checked), or for a canvas
`.program` `oracles/programs-extra/expected/<path>.program.log`, named as
its source is. An expected file
that is `[exit 0]` alone is refused unless the list marks the program
`accepted:load-only` (a page's module or a library, which prints nothing),
so an output lost can't pass as an empty one. Then node runs each console program's strip text and
must print that same expected file, so node and the VM agree and the
expected outputs can't drift from node's; and each canvas `.program`'s strip
text runs under node in `checks/canvas_node_host.mjs`, a recording canvas
host, whose drawn lines must be the expected log's, its `frame` lines (the
VM's clock) excepted. With no expected log, the VM's log and the strip are
left in the scratch folder instead. A race's size comes as its
arguments (the list's last field, smaller than the race's own so the
compare stays fast): node gets them as its own; the VM has no `process`,
so the check puts the array in place of `process.argv` in the VM's text,
in one place (`with_arguments`). The script prints one line,
`programs: N of M match (A console, B canvas); R refused as expected (by
step); F fail`, then each failing program and why; it fails nothing
itself, and gates.shale holds the line exactly. A new program is a line in
PROGRAMS; with no expected file it fails, and node's output is left in the
scratch folder it names, to be read by hand and copied in.

The list's second field puts each program in a tier. The fast tier, 35
programs, is `scripts/programs_compare.shale`'s, about 11 s, held by
gates.shale. The slow tier is `scripts/programs_compare_slow.shale`'s, run
on demand after a change to the VM or to strip mode, with its own line
(`programs, slow tier: ...`). It holds the six programs whose VM run alone
takes seconds and that take no arguments to shrink them. Their times on
2026-12-15 (the check is the middle and the VM, CPU; under 0.3 s of it is
the middle; node is wall time, its start included):

| program | the check (VM) | node |
|---|---|---|
| canvas/corner/digest.program | 34.1 s | 0.45 s |
| canvas/corner/digest_wasm.program | 34.7 s | 0.64 s |
| canvas/campfire/digest.program | 15.0 s | 0.34 s |
| canvas/corner/page.program | 11.5 s | 0.64 s |
| canvas/campfire/raster_report.program | 9.2 s | 0.27 s |
| x86/kernels/sum_i32.kava | 4.6 s | 0.10 s |

The gap, 50 to 80 times node on the scenes, is a target for later VM
speed work.

**The policy: a layer's oracle retires once the next layer matches its
own; the final layer's oracle stays as the end-to-end proof.** An
intermediate oracle is scaffolding: it lets a layer be held while the
layer above it doesn't exist yet. Once the layer above matches its own
oracle, the intermediate one holds the lower layer's output shape fixed
for no reason, so it goes, and that shape is free to change. Under it, the
token oracle (`.tokens`, the lexer's every token) and the unresolved-tree
oracle (`.tree-unresolved`, the parser's tree before Resolve) retired; the
resolved trees are the end-to-end proof for now. What each held that the
resolved trees don't is held by the token invariants above, for every
input, and by test/test_compiler.ml's token checks, which spell out each
field (a token's kind and spelling, the line break before it, a template
piece's opening place, columns in bytes) beside its near miss. The
unresolved trees held nothing more than which of Parser and Resolve a
wrong slot came from. Faults lost nothing: a resolved tree
prints the lexer's or the parser's fault with its position, and the
lexer-fault inputs in `oracles/front_end/extra` keep their `.tree` oracles.
The resolved oracles are written with the `Core` library only
(`Parser.program_of(text, Core)` in the Roc; in the port too, through
`Ast_lines.resolved_lines` and `Front_end.resolved_program`), so
`Ast.global_names`'s `Canvas` branch has no oracle; test/test_compiler.ml
checks its slots instead. Covering it takes an oracle input written here
with the `Canvas` library, and a front-end compare that reads it.

## The seed status, not a gate

The gates never read roc-js-interpreter: every oracle is this
repository's own (oracles/README.md), and the Roc only seeds a layer or a
program not yet here. Whether roc-js-interpreter has moved since a layer
was seeded is `scripts/seed_status.shale`'s, run on demand. It holds each
program to its own seed, the commit its layer's `SEEDS` file names: a
program moved when its MANIFEST's `watched` files (the Roc that writes
it) or its own source differ between that commit and the local
roc-js-interpreter checkout's local `master` branch, as it stands (it
never fetches or merges). It prints one line a layer, `ok` or `MOVED`
with a few named; without a checkout it says so. It fails nothing.
A move matters only for a layer not yet ported; a ported layer's oracles
say the OCaml's intended behaviour, and follow the Roc only by a
deliberate reseed (oracles/README.md, "Seeding").

## The number divergence report, not a gate

The port holds Roc's numbers pragmatically (docs/PLAN.md, docs/builtins.md):
U64 and I64 in OCaml's 63-bit int, Dec as an int where it is only ever a
whole number, and F64's texts by the library's own rules. Those are the
places its numbers can differ from Roc's, and `gates.shale` names them on
every run in one line, which never fails:

    --   numbers: <N> call sites where the port's numbers can diverge from Roc's (past 63 bits <n>, unsupported <n>, silent wrap <n>, dec-as-int <n>, checked-u64-sub <n>, F64 text <n>, other raise <n>) in <m> modules; gate 3 passing means none raises in the runs it makes (the front end on every oracle input, U1 to U3 on every middle program); hand-owned token indices, counters and depths are native int, not counted (docs/GATES.md); the list: shale scripts/number_divergence.shale

`scripts/number_divergence.shale` (no arguments) prints the full list: the
library functions of each kind, then for each kind what the oracles can
say about it, each module's count and its sites by line. It reads the code
as it is, so nothing in it is held. Every call counts, several on a line
included. Comments and strings name no call: both are taken out as OCaml's
lexer reads them (a string inside a comment is a string; a character
literal such as '"' starts none), each newline kept so line numbers hold.

- **past 63 bits**: a call, in `front_end/`, `middle/` or `vm/`, of a library
  function that raises `Crash.past_63_bits`, directly or through another
  library function that does (found by reading `roc_builtins/`, its comments left
  out, every `let`, `let rec` and `and`, to a fixed point; so a new one is
  counted without editing the script). Roc goes on there; the port stops.
- **unsupported**: the same for `Crash.unsupported` (`I64.from_str`'s
  exponent and radix forms, `F64.from_str`'s fallback).
- **silent wrap**: a call of a library `*_wrap` function that does not
  raise (`U64.to_i64_wrap`, `U32.to_u8_wrap`). Roc reinterprets the bits;
  the port's values stay below 2^62, so the two agree on every value the
  port can hold, and the line counts them so that stays visible.
- **dec-as-int** and **checked-u64-sub**: the transpiler's markers. A
  Dec's `minus_saturated` and `plus_saturated` are I64's checked `minus`
  and `plus` (translate.ml's `dec_methods`): Roc saturates at Dec's bounds
  (about 1.7e20), where the port crashes past 63 bits instead. Each such
  call carries the dec-as-int marker and calls a function that raises
  `Crash.past_63_bits`, so the report counts it under both.
- **F64 text**: `F64.to_str` and `F64.from_str`, whose rules the library
  writes itself.
- **other raise**: the same as past 63 bits for OCaml's own raises rather
  than Crash's: `invalid_arg`, `failwith`, `int_of_string`,
  `float_of_string` and `Char.chr`. `I64.from_str`'s `int_of_string`
  raises Failure on a magnitude past 63 bits, where Roc gives a value; the
  rest are Rlist's and Rstr's invariants.

**What the report leaves out**, said plainly: a raise by indexing (`a.(i)`
and `s.[i]` out of bounds; Rlist indexes its own arrays); a wrap whose name
doesn't end in `_wrap`, since silent wraps are found by name; and a
function defined inside a submodule (`module M = struct ... end`), which it
doesn't read. It names any such submodule, in the full list and as a
warning on the gates' line, so none goes unseen; roc_builtins/ has none now (Rdict's
and Rset's modules are functor applications, with no code of their own).

**Native int in hand-owned code, not counted.** Where `front_end/` has been
improved by hand, token indices, node and function counts, bracket depths
and ids are plain OCaml `int` with `+` and `-`, not the library's checked
U64 and I64 (a decision of 2026-12-10). They count the tokens and nodes of
one text held in memory, so they cannot come near 2^62, where OCaml's int
would wrap and Roc's U64 would not; the report does not count them, and
this paragraph is their call-out. Values that come from the program's own
numbers (NumberText's exponents and digit counts) keep the checked I64.

What the oracles show, and no more: a raising site that an input drove
past the edge would stop the port where Roc gives a value, and gate 3
would fail. Gate 3 runs the front end on every oracle input (the resolved
trees) and every fuzz cut, and the hand reader (`middle/`) on every
middle program (the reader and its strips, where a crash differs before
any kind is chosen), and U3 with it (the found compare, likewise); so
while gate 3 passes, none of those runs makes one raise.
Whether an input reaches a site at all is not measured (the oracles carry
no per-site coverage); covering it would take a counting build of the
library, so ask before adding one. `F64.from_str` reads every number
token, so the oracle inputs, taken together, exercise it (not each one:
many extra inputs hold no number); `F64.to_str` is taken only for
NumberText's texts (trees print numbers as bits).

## Accepted divergences

Where the code the transpiler wrote (vm/, and front_end/ as it was cut
over) may behave differently from the Roc, by choice:

- **A program that hangs or overflows the stack may fail differently.**
  The transpiler counts a function that never raises as safe to evaluate
  out of order (transpiler/totality.ml, in git history since the
  scaffolding's deletion), and a function that loops forever
  or recurses past the stack still counts. In `Pair(M.spin(x),
  M.fail(x))`, Roc hangs and the translation fails first. Counting every
  recursive function as raising would undo most of totality's gain.
Settled for a literal, and no divergence: **Roc evaluates a record
literal's fields in source order**, as every record site in translate.ml
assumes (sublist's `{ start, len }`, bound in the literal's order, and the
hoist's walk of what Roc evaluates before a `?`, totality.ml's
`evaluated_before`). The pinned compiler's monotype lowering walks the
record type's fields (src/postcheck/monotype/lower.zig, lowerRecordExpr),
which made it an open question, but the fields' values are lowered first.

- **A record update's fields follow the build mode.** Roc evaluates the
  base first, then, in a dev build (`--opt=dev`, the build the oracles
  come from: scripts/refresh_oracles.shale), the fields in source order,
  as the translation does (translate.ml and Syntax.parts: the base, then
  the fields). A release build (`--opt=speed`) evaluates them in the
  type's field order. So against a release build, `{ ..r, b: M.f(x),
  a: M.g(y) }` with f and g both failing fails at g in Roc and at f here:
  an accepted divergence, since the oracles are the dev build's. Dev and
  speed disagreeing is itself a Roc inconsistency, worth raising upstream.
  Its exposure, counted by hand on 2026-12-10 in the nine modules' Roc
  (js/roc): 54 record updates; those with two or more fields that may
  raise, written in another order than the type's (alphabetical) one, are
  5, all in Resolve (`statement`'s While, For, ForOf and Switch, and a
  catch clause), where each field is a Resolve call that may raise (a
  broken invariant's crash, a checked count). Lexer's three-field updates
  of checked sums already run in the type's order. No oracle input makes
  any of them raise (gate 3), so the divergence shows only on a program
  that fails in two fields of one update.

The probes, 2026-12-10, under the pinned Roc 0.1.0_RC1, each an untracked
app at roc-js-interpreter's root, built by its
`shale tools/roc_build.shale app=<file> name=<name> mode=dev` (and
`mode=speed`), run with no arguments, then deleted with its build. The
literal probe:

```roc
main! = |arguments| {
	n = arguments.len()
	r = { b: fail_with(n, "b"), a: fail_with(n, "a") }
	echo!("${r.a.to_str()} ${r.b.to_str()}\n")
	Ok({})
}

fail_with : U64, Str -> U64
fail_with = |n, which| if n < 100 { crash "field ${which} first" } else { n }
```

It crashed with "field b first" in dev and speed; with `b: n - 1000` in
place of b's call, built in dev only, with "Integer subtraction overflowed". The update probe
is the same `fail_with` and `main!` with
`r = { ..base_of(n), b: fail_with(n, "b"), a: fail_with(n, "a") }`
(and `${r.c.to_str()}` printed too), and
`base_of : U64 -> { a : U64, b : U64, c : U64 }`. With
`base_of = |n| if n < 100 { crash "base first" } else { { a: n, b: n, c: n } }`
it crashed with "base first" in dev and speed. With
`base_of = |n| { a: n, b: n, c: n }` it crashed with "field b first" in
dev and "field a first" in speed; written `a` then `b`, "field a first"
in speed too.

## The coverage report, not a gate

`scripts/oracle_coverage.shale` reads the oracle files alone and prints:

- each tree node kind (from the resolved `.tree` oracles), with its count,
  and the attribute values that are tags (operators, slots, spellings and
  the like), each under its node kind and field;
- the kinds `oracles/front_end/DECLARED` lists that never appear. `DECLARED` is read
  from the tree printer's source when the oracles are written.

(The fault texts declared against those seen were its section until
cleanup-3; they are gate 3's fault-text inventory now.)

It takes about 6 s (15 to 23 s before the token oracles retired), so
`gates.shale` runs it only when asked: `shale gates.shale coverage=1`.
Run it after refreshing the oracles or adding an input. Its findings fail
nothing, but the script stopping fails the run, so a broken report can't
pass for a quiet one. Planted by hand: a `fail` before its main; `shale
gates.shale coverage=1` failed with "the coverage report stopped".

Nothing here is held, and no finding fails the run. A kind that never appears
means the oracles are blind there, and the fix is a program that uses it.
That replaces the plants roc-js-interpreter keeps.

## Speeds, and a tripwire

`scripts/speeds.shale` reports the compiler's three speeds, one line a
measure, each the median of 3 runs in CPU time (a process and the children
it waited for). It fails if a program fails (a build, the front end,
a VM run exiting other than 0, or the two VMs printing differently), and
on the tripwire below. It takes about 4 minutes against Roc's dev build.

- **build:** OCaml building the compiler, `dune build @install @check`
  into a fresh build folder under build:scratch (never `_build`), wall
  and CPU, since dune builds on both cores.
- **front end:** commands/resolve_corpus.exe parsing and resolving every
  input under oracles/front_end/inputs in one process, with no compare.
- **vm:** each program of roc-js-interpreter's js/bench (fib.js is
  fib(22)), commands/js_vm.exe against Roc's js-vm, and Roc's CPU over
  ours. Roc's side is js-vm's release build when roc-js-interpreter's build
  cache holds one for js/roc as it stands; the script never builds one
  (about 31 minutes), and falls back to the dev build, which its line
  names. The folder is joined by vm_benchmarks/ in this repository:
  callbacks.js (map, forEach, reduce and sort with closures over 10,000
  items, 3 rounds, since Roc's dev build takes 38 s at the design's 20),
  methods.js (a class, 100,000 calls reading and writing `this.x`),
  collect.js (short-lived objects), mapset.js (50,000 Map sets and gets on
  number and text keys) and template.js (a template literal of 10 expressions and 11 text
  chunks, built 50,000 times). Each prints a checksum, which the two VMs must agree on.
- **tripwire:** each probe of roc-js-interpreter's js/probes under js_vm
  alone at N and at 2N (W = N too: a fixed W would hide a copy of the
  heap, which is linear in N either way). Linear work doubles, quadratic
  work quadruples; a ratio past 3 is QUADRATIC, and the script fails on a
  QUADRATIC probe not named in `KNOWN_QUADRATIC` (the constant at the top
  of scripts/speeds.shale: probe name to the VM speed plan step that
  removes it), and on a named probe that is no longer QUADRATIC, so the
  entry is deleted the day its step lands. The list is empty at 2e2ba760:
  probes 4 (string building) and 6 (push/pop) are already linear in js_vm.

At d453bbb (2026-12-14, the box's 2 cores, js-vm's dev build, since the
cache held no release build for js/roc at fe3f57b8):

| measure | CPU | wall |
|---|---|---|
| build, clean | 9425 ms | 5128 ms |
| front end, 1366 inputs (130 refused) | 220 ms | 223 ms |
| vm fib.js: OCaml / Roc dev | 172 ms / 1004 ms (5.8x) | |
| vm loops.js: OCaml / Roc dev | 469 ms / 3924 ms (8.3x) | |

The dev build is not the opponent: an older js-vm release build in the
cache (2026-12-08, js/roc before the V3 to V5 lifts, so not this js/roc)
took 109 ms on fib.js and 486 ms on loops.js, Roc ahead by 1.6x on calls
and even on loops. Lane 6's report (docs/VM.md) holds the comparison.

## What we leave behind

- **Lint recipes and their held counts.** Their checks were written for
  Roc; the OCaml side gets its own when a real problem shows one is needed.
- **Standing plants.**
- **Root and tested-file lists,** which kept dune-less builds honest. dune
  builds and tests everything it knows about.
- **Tiers.** One fast set needs none. A slow check, a timing for instance,
  is its own script, run on purpose.

## Shared with Roc: known divergences from JavaScript

The port matches Roc's lexer here, so the oracles agree with it, but both
differ from JavaScript:

- **A backslash before a newline, in a string or a template, never
  counts the line.** add_escape (front_end/lexer.ml) steps past `\` and the
  newline without moving the line or its start; Roc's Lexer.roc does the
  same (its escape reader and scan_template). Every place after it is
  then wrong: lines too few, columns counted from the old line's start,
  a template head's or middle's substitution place included. No oracle
  input has the shape; the token check fails it loudly (`` `x\<newline>
  y${b}` `` gives `Head "xy" at 1:9: column 14, past line 1's 11 bytes`).
  It is the Roc's to fix first; the port follows when the oracles do.
