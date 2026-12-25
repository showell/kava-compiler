# The gates

`gates.shale`, at the repository's root, runs every gate: `shale
gates.shale`. It is the one entry a merge runs; `scripts/` holds what runs
on demand. It runs in two tiers (below): every commit about 2 minutes,
every push about 4. Each check's comment
beside its call in gates.shale, and its script's header, say what it
holds; an OCaml check says it in its types and names. This page holds the
rules and the shape.

## The rules

- **A gate covers a risk we have,** not one we might have someday.
- **A check asserts facts and passes or fails; it never holds a tally.**
  A compare whose cases all pass asserts that its summary says so (every
  "A of B" equal, every "N differ" 0) and prints the counts for people. A
  compare that sorts programs into kinds holds each program's kind in its
  own list (`oracles/middle/*_outcomes.txt`); a program that moves is a
  difference naming it, and `shale gates.shale take_outcomes=1` writes the
  deliberate move. A fact about one named thing is held exactly (fib's hot
  loop): an improvement fails until its commit moves the number.
- **Plants are one-time proofs.** A test's guarded code is broken once, by
  hand, to see the test fail, and the commit message records it. No plant
  is kept as a standing gate. A test of both sides of a boundary, or a
  byte-for-byte compare that names the first differing line, needs none.
  A standing test's own program or fault (a unit test's input, a lint's
  self-check) is a pin, never a plant.
- **No held counts** of lint findings.
- **A leak is shown by a heap it can't outgrow.** Every x86 run in gate 3
  is a check build whose free poisons each freed block, so a string read or
  dropped after its free stops the run. That build never reuses a block
  (X86.md), so it can't show a leak. A program that states
  `// x86 check heap: <n> MB` runs a second time, unpoisoned, with that
  heap, sized so one leaked count a loop trip runs it out; a malformed line
  is a difference (`test_programs/x86/tests/dynamic-string-drops.kava`).
- **A commit explains what it moved.** `shale scripts/commit_check.shale
  commit=<sha>` lists the artifacts under oracles/ a commit changed, and
  fails on a new x86 refusal with no `Refused for now:` line naming the
  program and the queue item that restores it, or a changed tree dump not
  named after `Expected:`. Every commit goes through `shale scripts/commit.shale
  message=<file> files=<paths>` (or `all=1`), which runs it on the staged
  change (`staged=1`) and commits only when it passes and the staged set is
  the one named; it also runs on demand and in review.
- **A push carries a full gate run.** `shale scripts/push.shale` pushes
  only when `shale gates.shale full=1` last passed on HEAD's tree (its
  stamp, written by a full run when nothing was unstaged or untracked).
- **Wall time is the budget.** Anything slower than the set runs by its own
  script, on purpose, when what it guards has changed.

## The two tiers

Steve 12-21: "your gate strategy seems like the right balance." Every
commit runs `shale gates.shale`: gates 1 and 2 and gate 3 without its slow
tier. A push runs `shale gates.shale full=1`, which adds the slow tier: the
memory classes (string drops, walk owners, global loans), the browser
targets (and the wasm numbers compare they carry), the playground, the
linear-time tripwires and the compiler's growth. Push once per clump of
commits, so the slow tier runs once a clump.

## The three gates

1. **Build** (scripts/build.shale, also run after each edit): `dune build`
   and the name lint, warnings as errors but for those the dune
   flags turn off, which the gate's line lists. With it, the libraries'
   allow-lists: wasm/ and x86/ each name only the front end, the middle,
   lowering_facts/ and their own encoder; lowering_facts/ names only the
   front end and the middle (docs/ARCHITECTURE.md).
2. **Tests**: `dune test` (the support library, the compiler, the middle,
   the VM, the backends' pins), then the lints: stack safety,
   scans in walks, product purity, no comments in OCaml but debt
   markers naming open queue items (scripts/no_comments_lint.shale), and
   no JavaScript written by the compiler's layers
   (scripts/no_javascript_lint.shale).
3. **Oracle compares**: every layer held to its oracles (oracles/README.md),
   byte for byte: the front end's trees, tokens and tree invariants, the cut
   fuzz and the fault texts; the middle's reader, Found, proved facts and
   trap texts; the VM's places, numbers and runs; wasm's encoder,
   programs, refusals and class checks; x86's encodings, runs, census, hot
   loop and number texts; and, in the slow tier, the browser targets, the
   playground, the linear-time tripwires and the compiler's growth.

A line gate 3 holds (gates_held.shale; gates_derived.shale builds those
that follow from the oracles) that moves is printed as MOVED, gate 3 runs
on, and the run fails at its end, every moved line listed. Gates 1 and 2
stop at once.

## The reports, not gates

- **Numbers** (`scripts/number_divergence.shale`): the call sites where the
  port's numbers can differ from Roc's (an int past 63 bits, a silent wrap,
  OCaml's own raises, F64's texts). gates.shale prints its one line; it
  fails the run only when the report stops. Token indices, counts and
  depths in the front end are native ints and not counted: one text in
  memory can't reach 2^62.
- **Coverage** (`shale gates.shale coverage=1`, scripts/oracle_coverage.shale):
  each tree node kind and tag the oracles reach, and the declared kinds they
  never do. A kind never reached is a blind spot; the fix is a program.
- **Speeds** (`scripts/speeds.shale`, about 4 minutes): the build, the
  front end over every input, and the VM against Roc's js-vm, each the
  median of 3 runs; and a tripwire that fails on a probe whose work grows
  quadratically, unless `KNOWN_QUADRATIC` names it.

## Known divergence from JavaScript, shared with Roc

A backslash before a newline, in a string or a template, never counts the
line (front_end/lexer.ml's add_escape, as Roc's lexer does), so every place
after it is off. No oracle input has the shape; the token check fails on
one.
