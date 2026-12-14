# The gates

Four gates and two reports, run by one script, `gates.shale` at the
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
- **Wall time is the budget.** The whole set targets under a minute.
  Anything slower runs only when what it guards has changed, by its own
  script, on purpose.

## The gates

| Gate | The risk it covers | Cost | When |
|---|---|---|---|
| 1. Build | type errors, and warnings left in (warnings are errors, but for the ones the dune flags turn off, which the gate's line lists); the VM reading the Roc-shaped tree again | seconds | always |
| 2. Tests | a builtin drifting from Roc's meaning; a compiler rule no oracle holds; a transpiler rule | under a second | always |
| 3. Oracle compare | the port disagreeing with Roc on any corpus input; a hand-edited oracle; a token that disagrees with its source; an exception on a cut text; a fault text no oracle holds; the transpiled reader's strip text or refusal disagreeing with kava's; the transpiled ownership rules' Found or refusal disagreeing with `kava-found 1`; the bytecode's places disagreeing with BytecodePlaces.roc's; the transpiled VM's output, counts or canvas log disagreeing with js-vm's or js-canvas's | about 25 s | always, from the lexer lane on |
| 4. Generated code is fresh | a hand edit to generated OCaml, or OCaml left stale after a transpiler change | about 25 s | while a module is generated: kava's middle, U1 to U3, now (the VM was cut over to vm/) |

**1. Build.** `dune build`, with warnings as errors in the dune flags. The
flags turn some warnings off (4, 9, 40, 41, 42, 44, 45 and 70 everywhere,
and 30 in front_end/); the gate's line lists each folder's, read from its
dune file, so the claim can't drift. With 70 off, a module without an
.mli exports everything, so warning 32 (an unused value) can't fire there.
No formatter gate: generated code gets its layout from the transpiler.
Then **the VM reads the hand Ast alone** (`vm_reads_hand_ast_alone` in
gates.shale): no file under vm/ names `Roc_shaped`. Since the VM cutover's
S7, vm/dune's library depends on `roc` and `compiler` only, so a VM module
that reached for the Roc-shaped tree again would fail the build too; the
line names the file and line, and catches a comment or a dune edit that
the build would not (planted when written: a comment naming
`Roc_shaped_ast.Core` appended to vm/heap.ml stopped the run, printing
that line).

**2. Tests.** `dune test`: the support library's (test/test_roc.ml), the
hand-owned compiler's (test/test_compiler.ml), the transpiler's
(test/test_transpiler.ml), the Roc-shaped bridge's
(test/test_roc_shaped.ml), the front end's on big flat inputs
(test/test_long_inputs.ml: 400,000 lines, a 300,000-item array, a chain
of 200,000 `+`s, one of 100,000 `.map(...)` links, never a stack
overflow; about 8 s, the slowest test) and the VM's (test/test_vm_printing.ml, and
test/test_compile_growth.ml, a tripwire on Compile's time growing faster
than the program: N against 4N, the median of five interleaved ratios,
bound 8). Then the name lint (scripts/name_lint.shale),
over every .ml under front_end/, commands/, checks/ and transpiler/checks/, comments blanked first (the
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
every file under `oracles/front_end/inputs` and `oracles/front_end/extra` (its path and bytes;
so an extra input edited and not refreshed fails too), and the gate fails
unless that is the `digest` line `scripts/refresh_oracles.shale` wrote into
`oracles/front_end/MANIFEST`, so an input or oracle edited, added or taken away by
hand is caught before anything is compared; the files counted must be the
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

Then **the Roc-shaped trees** (`checks/compare_roc_shaped_trees.exe`, the
same compare, about 6 s, its own bound 30 s), the gate of the converter
to the Roc-shaped tree kava's middle reads (roc_shaped/, docs/MIDDLE.md,
"The Roc-shaped tree"): Roc's AstLines, transpiled over that tree
(`generated/roc_shaped_ast_lines.ml`), prints `Parser.program_of`'s tree,
the hand front end's converted, against the same `.tree` oracles, which
print the Roc's own tree. AstLines prints every field and tag, so every
reshaping is held on the corpus but for the Canvas library, which no input
reads (test/test_roc_shaped.ml holds it). Planted once each: a while's
Test_first and Test_after swapped, and a block's capture inverted (U3
reads neither, and the found compare passed both); each failed it,
naming the first differing line.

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
included: `Lexer.spanned_tokens`, the tokens the middle reads, gives what
`Lexer.tokens` gives, field for field, each span starting at its token's
byte (planted: one span started a byte late, failed naming the token) and
ending at its `end_offset`; and each token's `end_offset` is the byte past
its spelling as the source shows it, found from the text, not the lexer
(docs/MIDDLE_TYPES.md, F6; planted: a `(`'s
`end_offset` one byte too far, failed naming the token and both bytes).
Then **the tree invariants**, which need no oracle either
(`checks/check_tree_invariants.exe`, its header states each rule): every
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
failed it at benchmark_kava_programs/city.kava.ExpectsAsCode.js).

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

And **a time bound**: the resolved-tree compare must finish within 6 s
(`COMPARE_BOUND_MS`, about 10 times its 0.55 s when set), so a change that
makes the parse or the printer quadratic again fails the gate.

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
  from, so they have one home in kava; this check holds
  `KavaProgram.Step`'s tags at the MANIFEST's commit, the order of
  `found_of`'s `at_step` calls, and the printer's `step_word` to
  `FOUND_STEPS`, in order (scripts/found_format.shale's
  `step_words_drift`; checks/compare_found.ml ranks steps by that order;
  planted: two tags swapped, two `at_step` calls swapped with the union
  unmoved, a word misspelled, and KavaProgram.roc before `found_of`, with
  no `Step`; each failed, naming both lists). With no roc-js-interpreter checkout, that part is skipped
  with a line.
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
Its freshness line warns, never fails, when a watched folder (kava/roc,
js/roc, native/platform, roc-version) or a corpus folder differs between
the MANIFEST's commit and roc-js-interpreter's local master. Its read
budget (50,000) holds about 2,500 programs; past that it needs raising.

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
  each output ends `[exit 0]` or `[exit 1]`, a counts file is a counts line
  or `none` on both schedules alike, and the counts are the MANIFEST's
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
Its freshness lines warn, never fail, when js/roc, roc-version or a source
differs between the MANIFEST's commit and roc-js-interpreter's local
master, and when kava/roc (`strips-watched`, the strips' writer) does.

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
hash names, and its MANIFEST names the VM MANIFEST's roc-js-interpreter
commit (so the VM freshness lines cover it); and each piece of its code
marked as copied (`# copy: <File>.roc after: <anchor>` to `# end copy`:
BuiltinRules' Math lambdas, Canvas's heading and direction) is
js/roc/<File>.roc's at that commit in its place, the anchor on one line and
the piece's lines one after the other within 8 lines of it (trimmed,
comments left out, `BuiltinRules.` and `Canvas.` taken off), so a change to
the Roc the printer repeats fails the gate (skipped, saying so, with no
roc-js-interpreter checkout). Planted when written: `floored + 1.0` made
`floored + 2.0` in the round piece failed it, naming the piece. Then **the numbers compare**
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
against `.every.counts`. A counts line must have the refresh's shape
(COUNTS) and stand where js-vm prints it, last on exit 0 and last but one
on exit 1, and each counted run without it must be the plain run, with
its exit code. Each canvas input (a `.log` beside it) is recorded as
js-canvas, a sample at goldens.txt's frames, keys and clicks, a rail at 3
frames, against `.log`. It prints a line a kind (`vm out`, `vm counts`, `vm
every counts`, `vm logs`: N of M match), each differing input's first
differing line after them; gates.shale requires each kind N of N, as many
as the VM MANIFEST's `out-exit-0` and `out-exit-1` (the console kinds) and
`logs` and `rails`. A run that raises differs. Planted when written, all
at once in a scratch copy of the oracles: `[exit 0]` made `[exit 1]` in an
`.out`, a digit added to a `.counts`' steps and to an `.every.counts`' live,
a frame's number changed in a sample's `.log`; each kind failed, naming the
file and line.

Then **the linear-time tripwires** (`scripts/linear_time_tripwires.shale`,
about 5 s), which hold that a loop shape the VM runs in linear time stays
linear. Each probe under `checks/linear_time/` runs once at N and once at
4N. The main measure is the words the OCaml runtime allocated
(`OCAMLRUNPARAM=v=0x400`), less the empty program's: they are the same on
every run, so one pair decides, and a linear probe's grow 4.0 times (it
fails past 5; quadratic is 16). Words miss a quadratic that only reads, a
scan inside a builtin that allocates nothing a step, so the five probes
whose hazard is such a scan (`timed`) are held by CPU time too, failing
past 8 on the median of three rounds once one round is past it. A known
cliff is quadratic by decision, and fails when every measure it is held
by drops to linear; object_dictionary's key scan allocates nothing, so it
is timed too.
Planted when written: a text's length counted byte by byte (no
allocation, words still 4.0) stopped `length_walk.js` at its 4N bound,
naming it.

Then **the reader strips** (`checks/compare_reader_strips.exe`, about 1 s),
the middle's end-to-end compare for its one written unit, U1+U2
(docs/MIDDLE.md): every program under `oracles/middle/programs`, read by
the transpiled reader (`generated/`, on `front_end/kava_tokens.ml`'s
tokens), its strip edits applied as kava's strip mode applies them (each
`expect` erased), against kava's `strip` output or refusal, byte for byte.
A reader that breaks (a Crash, an Invalid_argument, two of its edits
overlapping) differs before any kind is chosen. The reader is the middle's
first layer, so the driver puts each other program in one kind, every one
counted: a match; a match once the conversions the type
rules prove are erased (U5 writes those); refused by a later layer (the
oracle refuses what the reader reads: U3 to U6), not compared, and by its
nature unable to catch a reader that wrongly accepts what kava's reader
refuses (the driver can't tell from a refusal which layer made it; the later
layers' compares will); differs only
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
the transpiled steps of KavaProgram.read up to `found_in` that the port
has (tokens, the reader, the tree through the Roc-shaped bridge, the
expects' check, the ownership rules), printed as `kava-found 1`, against
its `.found` oracle byte for byte. A run that raises differs first. Then
three kinds, each counted: a match (a Found, or a refusal by a step the
port has); refused by a later layer (the oracle names one of U4's steps,
KavaRules' claims, ghosts, defaults, math, searches or builtins, which
the port doesn't run), not compared line by line, but only when the
port's answer agrees with kava having reached that step (a Found, or a
refusal at a later step); and differs, which fails the driver, naming
each program's first differing line, or, for a later-layer program the
port refuses at an earlier step, both steps. The steps' order is
scripts/found_format.shale's `FOUND_STEPS`, their one home: gates.shale
passes it to the driver, and the middle oracles gate holds FoundLines.roc's
`Step` to it. gates.shale's `FOUND` holds the summary line exactly.
Planted once each: the bridge turning every local slot Undeclared
(failed, programs named with their moves and appends lost); the printer
writing take-calls for takes (failed, the take programs named); every
program whose oracle refuses at `defaults` refused by the port at `tree`
(failed, 39 named with both steps).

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
checks its slots instead. Covering it would need a new oracle mode in
roc-js-interpreter, which this repository doesn't change.

**4. Generated code is fresh.** The generated `.ml` files are committed, so
every translation is reviewed as a diff. The gate runs the transpiler again
on the modules `generated/` holds, into
`build:scratch/kava-transpile/<checkout>/fresh` (a folder of the
checkout's own, named for its path, so two lanes' gates never share one),
and requires each file byte for byte: that catches a hand edit, which is
forbidden in `generated/`, and generated code a transpiler change left
stale. It needs the Roc tools and a
roc-js-interpreter checkout beside this one; without one it says so and
skips. The cutover is per layer (docs/PLAN.md): a layer whose oracles pass
moves to `front_end/`, where it is owned and improved by hand, and gate 4
stops regenerating it. The lexer layer (`lexer.ml`; `token_lines.ml`
retired with the token oracle) and the parser layer (Ast, NumberText,
ParserBasics, Parser, ClassDesugaring, ScopeLayout and the printer
AstLines; Shared_refusal, split out of ParserBasics by hand since) are
cut over, and so is Resolve. Since the middle-u12c lane, `generated/`
holds kava's middle (U1 to U3 now, docs/MIDDLE.md), its entries in
port/entry_points.txt, all one run: roc-types reads
oracles/roc/PortTypes.roc, an app that imports them all, from the run's
scratch copy of oracles/roc/ whose package paths reach the
roc-js-interpreter checkout (Roc takes only relative ones). The gate
regenerates it on every run (about 15 s). The VM (V1 to V5 and the
bytecode printer, 16 modules; the printer retired at the cutover's S8) was transpiled here too, and is cut over to
`vm/` (its own dune library, `vm`, hand-owned; docs/VM.md): it left the
run's entry points and PortTypes.roc, and the middle's generated
Roc_shaped_ast changed with it (the owner accepted it): its type order,
ParameterBinding's Patterned an inline record, and `node_global_names`
and `is_node_global` no longer emitted (vm/node_globals.ml holds them by
hand now). A full run takes its modules from generated/'s first lines and
transpile.shale orders them canonically (each after the run's modules it
imports, ties alphabetical), the order a named run (the probe) uses too.
`shale gates.shale source=<checkout>` regenerates from another
roc-js-interpreter checkout, for a Roc lift waiting for its merge.

## The transpiler's names check, in every transpile

Every run of `scripts/transpile.shale` (the cutover path, and the one
`scripts/transpiled_trees.shale` makes) builds what it wrote, with the
support library and its context, in its scratch folder's `check/`, and runs
transpiler/checks/check_names.exe on the build's .cmt files: every identifier must
reach the binder its provenance names (docs/PLAN.md, "Checking the emitted
OCaml"). It prints `names checked: N reads, M mismatches` and fails on any
mismatch, on output that doesn't build, and on a generated .ml with no
.names table. It costs about 3 s a run (the build; the check itself takes
0.1 s). **This check is the only guard against a name capture**: main.exe
no longer refuses captures at translate time (the walk's OCaml model was
deleted on the delete-model branch, its last rule, a name spelled as a
derived equality, on pass-options); it refuses only a var shadowing a var,
a Roc-side rule the order rules need. A qualified read of a module of the run carries
its Module_value and must reach that module's export; an unlabelled
qualified path must start at `Roc` or `Stdlib`; a later top-level binder
hiding an earlier module value (a hidden export) fails.

**Gate 2's names fixtures.** `scripts/name_fixtures.shale` (gates.shale runs
it; so does transpiled_trees.shale) writes transpiler/checks/name_fixtures.ml's
fixtures, builds them with the support library, runs check_names on them,
and holds them to the pinned list in its header: each capture caught by a
read reaching the wrong binder (or a binder hiding an export), each near
miss clean (29 caught, 33 clean; the seven var-over-binding captures pin
the var onto the binding's spelling by names.txt, since the transpiler
primes such a var on its own). It needs no Roc tool and costs about 3 s. With no generated
module, it is the only gate that exercises the checker and the emitter's
labels; the ~30 unit checks of the deleted refusals live on as these
fixtures.

**Another roc-types.** The transpile runs the installed roc-types for the
pin (`tools:roc-types-<pin>/bin/roc-types`). To try a release before it is
installed, extract it to scratch and name its binary with `roc_types=` (a
Shale path), which `gates.shale`, `scripts/transpiled_trees.shale` and
`scripts/probe_kava.shale` pass on to `scripts/transpile.shale`:

    shale scripts/probe_kava.shale roc_types=build:scratch/kava-scopes-rt2/bin/roc-types

The run says which binary it used, and its header must still name the pin.
Format 1 and format 2 are both read; with format 2 (Roc's Can bindings)
main.exe prints `can check: on ...` and holds the walk to Can, and
check_names prints `can check: N reads held to Roc's Can ...` and holds
the emitted names to it; with format 1 each prints `can check: skipped`.

## The freshness line, not a gate

The oracles are written by roc-js-interpreter's `kava` binary, which needs
a Roc build, so writing them costs minutes: `scripts/refresh_oracles.shale`
runs only when asked. `gates.shale` checks cheaply whether it should be:
it compares the files the oracles depend on (the parser's eight, the two
printers, KavaPortOracles, KavaOwnership and Edits for the blanking,
kava's app Kava.roc, and roc-version, the pinned Roc) and the corpus's
folders, at the commit `oracles/front_end/MANIFEST` names, with the local
roc-js-interpreter checkout's local `master` branch, as it stands. The
gates never fetch or merge, and a fetch alone moves `origin/master`, not
`master`, so the line names the commit it compared. If
any differ it prints one warning line, "the Roc parser or corpus moved ...
run scripts/refresh_oracles.shale", and goes on. Without a roc-js-interpreter
checkout beside this one it says so and goes on. It stays after every
layer's cutover: the oracles still hold the hand-owned port, and a moved
Roc parser means the port must follow it by hand.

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

- **past 63 bits**: a call, in `generated/`, `front_end/` or `vm/`, of a library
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
trees) and every fuzz cut, and the reader unit (`generated/`) on every
middle program (the reader strips, where a crash differs before any kind
is chosen), and U3 with it (the found compare, likewise); so while gate 3
passes, none of those runs makes one raise. Edits.text_with and U1's
functions U3 reaches are run there too; no other generated code is.
Whether an input reaches a site at all is not measured (the oracles carry
no per-site coverage); covering it would take a counting build of the
library, so ask before adding one. `F64.from_str` reads every number
token, so the oracle inputs, taken together, exercise it (not each one:
many extra inputs hold no number); `F64.to_str` is taken only for
NumberText's texts (trees print numbers as bits).

## Accepted divergences

Where generated code may behave differently from the Roc, by choice:

- **A program that hangs or overflows the stack may fail differently.**
  The transpiler counts a function that never raises as safe to evaluate
  out of order (transpiler/totality.ml), and a function that loops forever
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
That replaces the plants roc-js-interpreter keeps. When the transpiler
exists, the report adds its refusals and its suspicion markers by kind.

## Speeds, not a gate

`scripts/speeds.shale` reports the compiler's three speeds, one line a
measure, each the median of 3 runs in CPU time (a process and the children
it waited for). It fails only if a program fails (a build, the front end,
a VM run exiting other than 0, or the two VMs printing differently). It
takes about 40 s.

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
  names.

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
