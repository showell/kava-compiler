# The plan: porting kava's middle layers to OCaml

The front end (lexer, parser, Resolve) is ported, hand-owned and gated
(docs/PLAN.md). The order, by the director's call of 2026-12-11: the VM
first (docs/VM.md, "transpiling UP from the bottom layers before
continuing down"), then the rest of the middle, then wasm, then x86. The
middle is paused after U3 and resumes after the VM. This doc plans the middle: roc-js-interpreter's
`kava/roc`, 69 modules and 35,309 lines of Roc (35,602 with the four apps),
from the resolved tree to what a backend reads. It writes no port code.

**The method: the middle is written by hand, types first** (the
director's call of 2026-12-11/12, which supersedes the transpile method
for the middle). The types of what the middle gives a backend, and the
front-end changes they need, are designed first: docs/MIDDLE_TYPES.md holds that
design, each core decision marked frozen or provisional. Each layer is
then written by hand in OCaml against those types. The Roc stays the
oracle: each layer's output is checked against its Roc oracle (section 3)
byte for byte, as translation validation, and a layer's oracle retires
once the layer after it matches its own; kava's end-to-end output stays as
the final proof. U1 to U3 were transpiled before this call and sit in
`generated/` (sections 4 and 5 tell that route); each is replaced by its
hand-written layer once that layer matches the same oracles. The VM is
still transpiled (docs/VM.md).

Everything below was read at roc-js-interpreter 45396c2 (the oracles'
MANIFEST commit) and kava-compiler ed8357c.

## 1. The pipeline

`KavaProgram.read` (KavaProgram.roc:64-157) is the whole middle. Kava's own
command (Kava.roc), js-x86 (x86/roc/JsToX86.roc:170) and js-to-wasm
(wasm/roc/JsToWasm.roc:243) all call it; the playground calls it through
`KavaOutput.output_of` (js/roc/JsApp.roc:60).

```
text -> KavaTokens.spanned_tokens_of --------> tokens with byte spans
     -> KavaReader.program -------------------> KavaState.State (the facts,
                                                 the strip and checked edits)
     -> KavaOwnership.tree_of (blank, parse) -> Ast.Program (front end)
     -> KavaBindings.of ----------------------> each name's variable
     -> rules, ownership, cost, typing -------> refusals; Found; Proved
     -> KavaContracts, KavaFacts -------------> required ranges; trap texts
     => KavaProgram.Read
```

The layers give two kinds of output:

- **Facts a backend reads** (the `Read` record, KavaProgram.roc:32-46): the
  reader's state, the tree with each `expect` cut, the ownership rules'
  `Found` (moves, appends, takes), the type rules' `Proved` (each binding's
  and operation's `KavaTypes.Shape`, the signatures, the traps), the trap
  messages (KavaFacts), each parameter's required range (KavaContracts) and
  the `indexOfFrom` call sites. KavaProved turns `Proved` into the kinds
  both backends lower by (x86/roc/LoweringBasics.roc:16-18).
- **Refusals only**: the static rules (KavaRules: claims, ghosts,
  defaults, math, searches, builtins, arity, hand-overs, block functions,
  early calls, enforced-only), KavaOwnershipExpects, and the static cost
  check (KavaCostCheck and its 14 parts). A program they accept goes on
  unchanged; one they refuse ends with `kava: <why> (line, column)`.

Kava's own modes write JavaScript from the same `Read`: KavaOutput applies
the reader's edits (Edits) plus the typing edits (KavaTypingEdits) and the
cost counter (KavaCost) for strip, checked, counted and test mode.

```
            +--> facts: State, tree, Found, Proved, ranges --> backends
Read -------+
            +--> KavaOutput (edits) --> strip / checked JS --> node, the VM
```

## 2. The port units

Grouped by the import graph (each `import` line of each module), lowest
first. Each unit depends only on the units above it and the front end.

| Unit | Modules | Lines | Depends on |
|---|---|---|---|
| U1 base | Edits 263, KavaTokens 74, KavaTypes 377, KavaChecks 426, KavaCostSize 158, KavaCoercions 603, KavaTypingSyntax 458 | 2,359 | Lexer, Ast |
| U2 reader | KavaState 638, KavaReaderSyntax 286, KavaTypingAliases 291, KavaReaderAnnotations 243, KavaReaderClaims 131, KavaReaderExpects 106, KavaReaderFunctions 369, KavaReaderHolds 290, KavaReaderUses 175, KavaReaderGrammar 1,686, KavaReader 119 | 4,334 | U1, Lexer |
| U3 ownership | KavaOwnershipTypes 187, Paths 254, Names 268, Holds 332, Handlings 194, Scopes 301, Walk 1,194, KavaOwnership 259, KavaOwnershipExpects 67 | 3,056 | U1, U2, Parser |
| U4 bindings and rules | KavaBindings 2,625, KavaLengths 335, KavaCost 912, KavaRules 897 | 4,769 | U1, U2, Parser |
| U5 typing | KavaClasses 320, KavaTypingProved 82, Types 303, Shapes 259, Reasons 461, Sweep 304, Locals 422, Reads 294, Arguments 203, Expressions 3,430, Declarations 341, Statements 283, Functions 206, Classes 409, KavaTyping 391 | 7,708 | U1, U2 |
| U6 cost check | KavaCostTypes 287, Syntax 891, Flow 254, LoopTrips 450, Floors 316, Points 649, Texts 335, ReachedArrays 877, Family 251, Escape 247, Growth 398, Summaries 281, ParameterWalks 573, UnnamedSizes 920, KavaCostCheck 648 | 7,377 | U1, U2, U4 |
| U7 contracts | KavaContracts 2,891 | 2,891 | U1, U2, U4, U5's Shapes, Parser |
| U8 program | KavaTypingOperands 349, KavaTypingPatches 359, KavaFacts 162, KavaProgram 679, KavaProved 499 | 2,048 | all above |
| U9 output | KavaTypingEdits 360, KavaOutput 407 | 767 | U8 |

Not ported: the apps Kava.roc (145), KavaDrafts.roc (44), KavaPortOracles.roc
(82) and main.roc (22, the package header). Their jobs become drivers.

Two front-end ties need care. KavaTokens reads `Lexer.scan_one`, a step the
hand lexer may no longer expose in the same shape (it was reshaped as plain
OCaml on the cleanup branch). KavaBindings, KavaContracts and KavaOwnership
call `Parser.program_of` on fragments and on the blanked text, so they meet
the hand-shaped Ast (options, lists, renamed fields).

## 3. The oracles

**The end-to-end oracle needs no new Roc.** `kava strip|checked|counted|test
<file> <text>` already prints the written JavaScript, or the refusal line
`kava: <why> (line <n>, column <n>)`, exit 1 (Kava.roc:108-126). Its outputs
for the corpus are the middle's final proof, and stay after every per-layer
oracle has retired. The OCaml driver prints the same bytes.

**Per-layer oracles** come from small Roc apps under `oracles/roc/` that
import `kava/roc/main.roc` by path (docs/PLAN.md, "Oracles for later
layers"). No new mode goes into kava. The package exposes KavaProgram,
KavaOwnership, KavaTyping, KavaTypingProved, KavaTypes, KavaProved,
KavaFacts and KavaOutput, and for the printers KavaTokens, KavaReader and
KavaOwnershipExpects, but not KavaState, KavaRules or KavaBindings (at
roc-js-interpreter's found-of). Each printer imports what it names:
FoundLines.roc, KavaOwnership and KavaProgram (it calls
`KavaProgram.found_of`); ProvedLines.roc, KavaProgram, KavaTyping,
KavaTypingProved and KavaTypes (it calls `KavaProgram.read_steps`, read's
steps named: the `ReadStep` union after found_of's `Step`, whose format
and drift check are scripts/proved_format.shale's); PortTypes.roc, KavaOutput, KavaOwnership,
KavaOwnershipExpects, KavaReader and KavaTokens. The reader's
state is reached as `KavaProgram.read(...).reader`, a structural record, so
its printer needs no change to roc-js-interpreter. Each printer is written
once in Roc and transpiled with its layer, as AstLines was.

| Oracle (format) | What it prints | For |
|---|---|---|
| `kava-reader 1` | the State's facts and both edit lists, every field but `src` and `tokens`, or the reader's refusal | U1, U2 |
| `kava-found 1` | the ownership rules' `Found`, or the first refusal up to `found_in` | U3, U4 |
| `kava-proved 1` | `Proved`: traps in order; bindings, expressions and signatures as Dicts sorted by key | U5 |
| none (no `kava-read 1`) | `Kava_program.read` is held by compare_proved: `kava-proved 1` for what it shares with `typed`, and its `compilers' trees` line, a count: each program with expects has C3 start its statements where the reparse with the expects cut does; plus its plants in test/test_middle.ml and the backends' runs. The trap texts (U8-b, `Trap_texts`) by checks/trap_texts_in_checked.ml: each trap's quoted operation and place against its program's `.checked.js`, both ways, and its messages against the wasm oracles' trap runs (docs/GATES.md) | U8 |
| kava's own `strip`, `checked`, `counted`, `test` | the JavaScript, or the refusal | U9, end to end |

Dicts are printed sorted by key, so neither side's hash order shows.

An operation of literals alone (`2 * 3`, a `-1` with no typed place) has no
row in the expressions table, since literals alone agree on no type
(LANGUAGE.md), so a backend gives it its context's kind; a literal argument
of a number-valued Math call is settled to number, so it has one.

**The `kava-found 1` format.** The printer (`oracles/roc/`) runs
`KavaProgram.found_of`, the prefix of `KavaProgram.read` that ends at
`found_in` and that `read` itself goes on from, as kava's modes call it
(`additions: EnforcedOnly`; `claims` is read only after it), and prints
its first refusal, or `Found`. The first line is `kava-found 1`.
Then a refused program has one line, and an accepted one four sections,
each a count and then its items numbered from 0, in `Found`'s own order
(lists, never sorted: a backend may read the order):

```
refused <TAB> <step> <TAB> <line> <TAB> <column> <TAB> <why>
moves <TAB> <n>             then n lines   move <TAB> <i> <TAB> <line> <TAB> <column>
appends <TAB> <n>           then n lines   append <TAB> <i> <TAB> <name line> <TAB> <name column> <TAB> <operator line> <TAB> <operator column> <TAB> Plus|PlusAssign
takes <TAB> <n>             then n lines   take <TAB> <i> <TAB> <line> <TAB> <column>
take-calls <TAB> <n>        then n lines   take-call <TAB> <i> <TAB> <line> <TAB> <column>
```

An append's operator place is the `+` for `s = s + x` (its name the
right side's `s`), but for `s += x` it is the assignment's start, the
target's place, so both places are the target's; it is never the `+=`
token (test_programs/found-extra/append-places.kava pins both).

`<step>` names the call that refused, `KavaProgram.Step`'s tag, in
`KavaProgram.read`'s order:
`tokens` (KavaTokens.spanned_tokens_of), `reader` (KavaReader.program),
`claims` (KavaRules.claims_measured), `ghosts`, `tree`
(KavaOwnership.tree_of, `ExpectsAsCode`), `expects`
(KavaOwnershipExpects.expects_read_only), `defaults`, `math`,
`searches`, `builtins` (KavaRules' `*_held` and `builtins_kept`), `found`
(KavaOwnership.found_in). U3's steps are `tree`, `expects` and `found`.
`<why>` is the fault's text as kava prints it, so `kava: <why> (line
<line>, column <column>)` is kava's own refusal line; a why holding a tab
or a line break stops the printer (none in the corpus does). Every line
ends with `\n`.

**What holds the printer to kava.** Its steps are kava's own:
`KavaProgram.found_of` is their one home, `read` goes on from its answer,
and the printer prints that answer, so every Found is `read`'s, a program
`read` refuses after `found_in` included. The printer holds only the
format. Two checks remain:

- *The step words*: the refresh and the gate hold `KavaProgram.Step`'s
  tags (at the MANIFEST's commit, for the gate), the order of `found_of`'s
  `at_step` calls, and the printer's `step_word` to `FOUND_STEPS`, in order (scripts/found_format.shale's
  `step_words_drift`), the list gates.shale gives the found compare.
- *Against kava strip*: the gate holds each `.found` refusal to the
  program's `.strip.refusal`, byte for byte, and gives every stripped
  program a Found.

**How much of the rules the Found oracles exercise.** Only 19 of the 1335
corpus Founds hold any item (at roc-js-interpreter fe3f57b8), 7 of them
in programs kava refuses later:

| Items | Programs |
|---|---|
| moves | kava/lib/raster, kava/tests/{appends, bank/bank, bank/ids, owned}, playground shopping_cart_ownership; refused later: canvas campfire/raster_wasm, queens/queens_wasm |
| appends | kava/tests/{appends, compile/ownership, owned}, playground shopping_cart_ownership, x86/tests/kava/boxed-owned; refused later: kava/tests/cost/owned |
| takes and take-calls (always paired) | kava/tests/{containers, loop-take, map-entries, trap-take-missing}; refused later: four of kava/tests/refused |

No benchmark, wasm/tests or squares program has an item, and only one
x86/tests program does. On the corpus alone, a U3 compare that says "N of
N match" rests mostly on four zero counts.

**So `oracles/found-extra/` adds programs that exercise the rules on
purpose** (44, each saying what it holds on its first line): moves of
every form, appends of both forms, takes and their calls, through
branches, loops, closures, nested scopes and `expect`s, each Found with
items in a known order (walk order; a function's body where it is
declared; a chained take's receiver first; arguments left to right; a
loop's items once). Each refusal at one of U3's steps, `<name>.kava`, is
beside its accepted near miss, `<name>-near-miss.kava`, as `extra/` names
them. The refresh writes their oracles under
`oracles/middle/programs/found-extra/`, and the gate holds the copies to
the programs, every Found there to at least one item, and the pairs.

**The corpus**: every `.kava` of the folders `oracles/front_end/MANIFEST` already
names (kava/tests, benchmark_kava_programs, canvas, kava/lib,
benchmark_races/squares), plus `playground_kava_programs` (20),
`x86/tests` (244 `.kava`, 91 of them refused) and `wasm/tests` (158 `.kava`,
37 refused). In all, about 1,530 programs. kava/tests holds 723 refused
programs, each naming its exact refusal on its first line (`// refused:
<why> (line, column)`), so every refusal text already has its oracle.
kava/tests/drafts are read with `Drafts`, a mode kava's command never uses,
so they wait until the drafts harness is ported. `js/tests` `.js` files go
through strip and checked as the identity (kava/programs.shale's first
check), which is a cheap oracle of its own.

## 4. Transpile or hand-write: the probe

The transpiler (`scripts/transpile.shale`) read modules of `js/roc` only
(it now reads `kava/roc` too). The probe was a copy of it,
`scripts/probe_transpile_kava.shale`, left in the lane clone and not
committed; `scripts/probe_kava.shale` is the committed one. It differs in one line: a module found in
`kava/roc` is read from there. Its port tables were a scratch copy with
entry points written per unit. Each run took 7 to 15 s (roc-types on
Kava.roc 4 to 5 s). The output check (the names check) never ran, since no
run got through translation.

**Two blockers stop a whole run, before any module is translated:**

1. **Modules with file-level definitions.** `Reader.roc_module`
   (transpiler/reader.ml:235-248) takes a module whose one statement is
   `Name :: [].{ ... }`. 17 modules also define private functions after the
   block: all of U6 but KavaCost and KavaCostSize, plus KavaOutput and
   KavaProved. Each is read as no module (`the run holds no module
   KavaCostCheck`, main.ml:85). The fix is small: read file-level
   `s-decl` and `s-type-anno` as the module's private definitions.
2. **Tuples in types.** `KavaTypes.Shape`'s `Record(List((Str,
   KavaTypes.Shape)))` (KavaTypes.roc:34) is `unread: a type`. `Shape` then
   has no derived equality, and the run stops: `equality: no derived
   equality for KavaTypes.Shape, KavaTypingTypes.Unknowing`. Every entry
   into U5 hits this, so typing gave no per-module numbers.

**Refusals by unit**, counting the modules each unit's entry points reach.
Probes of U6, U8 and U9 can't start until blocker 1 is fixed.

| Unit (entry points) | Modules reached | Refusals | Most of them |
|---|---|---|---|
| U1+U2 (`KavaReader.program`) | 13 | 86 | KavaReaderGrammar 20, KavaTypes 16, KavaReaderAnnotations 12, KavaReaderFunctions 12; KavaReaderClaims and KavaReaderHolds 0 |
| U3 (`tree_of`, `found_in`, `expects_read_only`) | 13 | 147 | Walk 37, KavaOwnership 32, Holds 26, Scopes 26, Paths 12 |
| U4 (`KavaBindings.of`, the rules) | 5 | 56 | KavaBindings 30, KavaRules 21 |
| U5 (`KavaTyping.found_in`) | blocked | (blocker 2) | type-level refusals alone: Expressions 26, Sweep 9 |
| U6 cost, U8, U9 | blocked | (blocker 1) | |
| U7 (`KavaContracts.proved_in`) | 7 | 76 | KavaContracts 46, KavaLengths 17, KavaBindings 10 |

**What this Roc uses that the front end didn't**, the refusal kinds across
the probes, most frequent first:

- *Records no alias declares* (about 60): small anonymous records
  (`{ line, column }`, `{ index, hold }`, `{ holds, site }`) and **open
  records**, `{ column, line, .. }` and `{ index, .. }`. Roc's row
  polymorphism has no direct OCaml form. The fix is a declared record per
  shape, with a function over the shared fields where a row is open.
- *Tags shared by several unions* (about 75): `Typed`, `Untyped`, `Named`,
  `Ends` and `Falls` each belong to several structural unions, one of
  which became an option. The transpiler refuses to choose. The rule
  needed is per union, not per tag name.
- *Unread types* (45): tuples in types, mostly; and some patterns (list
  patterns `[a, b]` with guards, KavaCostSize.roc:26-41).
- *Dict and Set* (24 and 2): the support library has them now
  (roc_builtins/rdict.ml and rset.ml, docs/builtins.md). Roc's Dict
  iterates in insertion order (until a remove swaps the last entry into
  the removed one's place), and `Rdict`, a sorted AVL tree, iterates in
  key order. The oracles print Dicts
  sorted anyway, but a fold over a Dict that writes text would show the
  order.
- *`==` on structural unions and on Try* (about 25), which needs derived
  equality for anonymous unions and for results.
- *`return` or `?` inside a lambda* (12, mostly ownership), and *a lambda
  that reads a `var`* (4).
- *Dec method calls* (12, the reader's cost sizes and annotations), so the
  support library needs Dec, or a pass proves those values whole.
- *The hand-shaped front end*: `a record with the fields of the cut-over
  Lexer.TokenPlace`, and calls into Parser, whose hand OCaml no longer has
  the Roc's shapes. docs/PLAN.md ("The cutover, layer by layer") already
  names this: the next layer's transpile starts by teaching the transpiler
  the hand-shaped layers below it.

**The U1+U2 probe, before and after the first transpiler lane**
(`shale scripts/probe_kava.shale`, committed: U1+U2's 18 modules, entry
`KavaReader.program`; the numbers above came from an uncommitted copy
with another module list, hence 86 there and 72 here). Both blockers are
fixed: a module's file-level definitions are read as its own (U6's
modules, KavaOutput and KavaProved now read), and tuples in types are
OCaml's tuples. Neither fix moved the U1+U2 count: no U1+U2 module has
file-level definitions (all 17 that do are U3 and later), so the probe
never exercises that rewrite; the names fixtures
`reader_file_level_reads_*` hold it end to end instead.

| Module | Before | After |
|---|---|---|
| Edits | 2 | 0 |
| KavaTypes | 16 | 15 |
| KavaCostSize | 4 | 4 |
| KavaState | 4 | 0 |
| KavaReaderSyntax | 1 | 0 |
| KavaTypingAliases | 5 | 1 |
| KavaReaderAnnotations | 5 | 3 |
| KavaReaderExpects | 2 | 0 |
| KavaReaderFunctions | 10 | 10 |
| KavaReaderUses | 3 | 0 |
| KavaReaderGrammar | 20 | 15 |
| the other seven | 0 | 0 |
| **all** | **72** | **48** |

What fixed the most: kava imports the front end as `js.Lexer`, which the
reader took for a module named `js.Lexer`, so no kava module saw Lexer's or
Ast's types (a twin of TokenKind was named in KavaState, and every `==` on
a token kind was refused); and Dec's `minus_saturated` (12).

What the 48 left need, most first:

- *Generalized local lambdas* (about 27): a lambda bound to a name
  (`is_before = |one, other| ...`, `is_inside = |met| ...`) is generalized
  by Roc, so its body's types are open records, open unions and number
  variables with `where` constraints. KavaTypes.sorted_texts alone is 15. The
  rule needed: type such a lambda's body at its uses (one pass, one entry).
- *One union, two declared owners* (the rest of the `==` refusals and both
  shared-tag refusals): KavaChecks.Parameter's `hold` union is named
  `parameter_hold` (KavaChecks doesn't import KavaState), and KavaState
  declares `Hold` with the same tags, so `Equality.resolve` finds two and
  gives none. The rule needed: a declared alias of a shape an earlier
  module already named is that type, not a second one.
- *List patterns* (`[word, "length"]`, 4, KavaCostSize) and record patterns
  with `..` (2).
- *Records no alias declares* (5), `return`/`?` in a lambda (1), a
  recursive call from a function with `?` (1), a lambda reading a `var` (4,
  refused by design).

**The U1+U2 probe after the middle-u12 lane** (duplicate unions merged,
generalized lambdas typed from their reads, annotated definitions' open
unions closed; docs/PLAN.md, "Generalized local lambdas"):

| Module | Before | After |
|---|---|---|
| KavaTypes | 15 | 13 |
| KavaCostSize | 4 | 4 |
| KavaTypingAliases | 1 | 1 |
| KavaReaderAnnotations | 3 | 2 |
| KavaReaderFunctions | 10 | 2 |
| KavaReaderGrammar | 15 | 5 |
| the other twelve | 0 | 0 |
| **all** | **48** | **27** |

The run prints two merged unions: KavaState.Hold is
KavaChecks.parameter_hold, and KavaReaderAnnotations.ResultType is
KavaChecks.contract_result (whose derived equality needs Shape's, whose
field holds a pair: `Rtuple.equal2`).

What the 27 left need:

- *KavaTypes.sorted_texts' `is_before`* (13): refused as a lambda reading
  a `var`, but the vars it reads are its own (`var $at`, `var $order`),
  not captured. The other 12 are its body's constrained numbers and method
  calls (`to_utf8`, `len`, `get`), which the lambda pass leaves: typing
  them needs the builtins' method signatures.
- *A lambda reading a `var`* (3 more): only KavaReaderGrammar:1291 (`|each|
  ... $reader.file`) captures one. KavaReaderAnnotations' `is_function_in`
  and `is_arrow_from` read only vars they declare, like `is_before`.
- *List patterns* (4, KavaCostSize) and `{ class, .. }` record patterns (2).
- *Records no alias declares* (3): `{ site, holds }`, and two contract
  records in KavaReaderGrammar.
- *`?` inside a lambda* (1, KavaReaderFunctions:319) and *a recursive call
  from a function with `?`* (1, KavaTypingAliases' `expansion`, by design).

**The U1+U2 probe after the middle-u12b lane:** 10 refusals to 1, by four
transpiler rules, each one entry: an open record pattern's `..` reads as
nothing (reader.ml; every record pattern is written open); a match of list
patterns and `_` matches `Rlist.to_list` of its scrutinee
(translate.ml's `match_patterns`); a statement `if c { f()? }` is lifted to
a Try of `{}` and bound with let* (tail_block); and a record literal passed
to an annotated function of the run is settled by that function's
parameter type (translate.ml's `argument`: WrittenSignature and
ProvedFunction have the field names of KavaState.TypedFunction and
Contracted). The one left, KavaTypingAliases' `expansion` (a tail call
from a function whose `?` sits in a loop, refused by design), goes with a
Roc lift waiting in roc-js-interpreter's `kava-lifts-2` branch
(`expanded_fields`). With that branch, the probe has 0 refusals, and the
unit is written but doesn't build yet. The first errors: KavaState's
`Contracted.parameters` holds a record written inline in a list (no
declared type); `Rlist.all` is missing from the library; an unused `open
Roc` in KavaTokens and KavaTypingSyntax (warning 33); and the derived
equality of Lexer.TokenKind meets the hand lexer's `Template_head`, of two
payloads where the Roc's has one (cut_over_shapes).

**The U1+U2 unit after the middle-u12c lane: written, built, checked,
compared.** With two Roc lifts (below, merged in roc-js-interpreter at
daea8e2b), the probe writes all 17 modules with no refusal (`shale
scripts/probe_kava.shale`); they build with the support library and
the hand front end; the names check holds 5506 reads with 0 mismatches,
the Can check on (roc-types format 2), and the fault-order check 2923
constructs, 0 unordered. The unit is committed in `generated/`, its entries
in port/entry_points.txt (KavaReader.program, Edits.text_with,
KavaState.expect_statements), and gate 4 regenerates it byte for byte.
KavaTokens is written by hand, as section 4's call says
(`front_end/kava_tokens.ml`, over `Lexer.spanned_tokens`), and the run reads
it as context (`Written by hand for kava/roc/KavaTokens.roc`).

The build errors, each fixed once, by a rule with its test, near miss and
plant (the lane's commits say each):

- *Records written inline in a field* (KavaState's Contracted.parameters,
  ExpectSpan.first and past, EdgeGuarded.guards, State.aliases): a field's
  record, or each item of a field's list, is the declared record of its
  fields and types when one owns it (Lexer.TokenPlace,
  KavaChecks.EdgeGuard), else `<owner>_<field>`, one name a shape; a
  field's union takes its owner as an annotation's does; within a module,
  one name a union shape (KavaCostSize's `parse` and `atom_of` both fail
  with `[NotASum]`). State.aliases is KavaTypingAliases.Alias's shape in a
  module that can't import it: a Roc lift (below).
- *Records of one field names and other types* (KavaState.Contracted and
  KavaReaderFunctions.ProvedFunction): record_alias and Equality.resolve
  choose by field types; local records see every module's named records.
- *Template_head's payloads*: decided by the Roc's behaviour, at the seam:
  `front_end/lexer.ml`'s hand-written `token_kind_is_eq` is Roc's `==` on
  TokenKind (a template piece's text alone, its substitution place not
  compared), named in port/names.txt; generated code calls it and derives
  no TokenKind equality.
- *An unused `open Roc`*: written only where a module names the library.
- *The library*: Rlist.all, keep_if, take_first and sort_with (stable; told
  which of the comparator's own union's constructors are Before and Same),
  Rstr.split_on and contains, and a polymorphic Rset (a `Set(U64)`).
- *A builtin's result read through a name* (`named = xs.find_first(p)`,
  then `match named`) stays the library's result, never an option.
- *A var spelled as a parameter* (`var $reader = reader`) is primed
  (`reader'`).
- *Two unions of a module with one constructor name* (KavaChecks' two
  `Typed`): a built tag is ascribed its union's type.
- *Equality's provenance*: a hand-written is_eq is read with its module
  value, so the names check holds it.
- *The run's order*: transpile.shale orders the modules canonically (each
  after those it imports, ties alphabetical: scripts/module_order.shale,
  held by scripts/test_module_order.shale in gate 2), so a full run of generated/
  and the probe agree on which module owns a shape.

The Roc lifts, merged in roc-js-interpreter at daea8e2b (the middle
oracles' refresh): `KavaTypes.Alias` names the alias record once, for
KavaState.State's `aliases` and KavaTypingAliases (which held it twice,
inline and declared); KavaReader imports KavaReaderSyntax, whose `Stop`
its `AtStatementEnd` is.

**The end-to-end compare** (gates.shale, gate 3's reader strips;
docs/GATES.md): the transpiled reader on all 1534 programs of
oracles/middle, its strip edits applied as strip mode applies them, against
kava's `strip` output or refusal. 724 of 1534 match byte for byte (667
strip texts, 57 refusals); 37 more match once the conversions the type
rules prove are erased; 712 are refused by a later layer (the reader reads
them; U3 to U6 refuse), a kind that by its nature can't catch a reader
that wrongly accepts what kava's reader refuses, since the driver can't
tell from a refusal which layer made it (the later layers' compares will, as they are
written); 61 differ only on lines that call another later
layer's strip edits (divisions, wraps, the search, `.take`, and the
`$kava_take` helper), every other line compared; 0 differ. It costs about 1 s
(0.9 s CPU).

**What U3 needs next.** U3's entries (`KavaOwnership.tree_of`,
`found_in`, `KavaOwnershipExpects.expects_read_only`) blank the reader's
additions and call `Parser.program_of` on the text, so the hand Parser and
Ast meet transpiled code for the first time: port/cut_over_shapes.txt
needs Ast's reshaping (options, OCaml lists, renamed fields), the
section-4 refusals of U3's kind (`return` in lambdas, Walk's dispatcher)
return, and its oracle is `kava-found 1` (section 3), written by
`oracles/roc/FoundLines.roc` into each program's `.found` beside its
strip and checked outputs (at roc-js-interpreter 9dd69e88: 1335 Found, 199
refused, of which 67 by U3's steps: tree 20, expects 7, found 40). The compare above grows as U3 lands: `.take(` and the
ownership refusals move from "later layer" to compared.

**U3 after the u3-compare lane: transpiled, built, compared.** (History:
the middle-5-6 lane replaced this generated U3 with the hand one,
middle/ownership*.ml and middle/expects_read_only.ml, which the found
compare now reads, and deleted generated/ at f490236.) U3's nine
modules were in `generated/` with U1+U2 and the Roc-shaped Ast (below),
written in one run; the names check holds 8694 reads, 0 mismatches. The
found compare (gates.shale's `FOUND`, docs/GATES.md): 1459 of 1534 match
(1335 Founds, 124 refusals: tokens 3, reader 54, tree 20, expects 7, found
40), 75 refused by U4's steps and not compared, 0 differ, on the first
run (counts at e39fcb5; gates.shale's `FOUND` holds the current line). A
later-layer program is not compared line by line, but the port's answer
must agree with kava reaching the oracle's step: a port refusal at an
earlier step differs (planted: every `defaults` program refused at
`tree`; 39 differ, each named with both steps). What the build needed: four library functions (Rlist.set, drop_at,
join, F64.to_u64_try) and three transpiler rules, each one entry with
tests and a plant: an annotation's record, and a union's payload record,
that a declared record of its fields and types owns is that record
(anonymous_types.ml; Roc's records are structural, and KavaOwnershipWalk
passes them between modules); a method's result given as the function's
own declines its lone error tag's option (options.ml); and a builtin's
result given as the function's maps the library's error variant to the
function's tag (translate.ml's result position). The second moved
NotFound from option to result for the whole run, so
KavaReaderExpects.joined_line changed shape too.

How much this proves is §3's caveat again: only 19 Founds hold an item,
so most of the 1335 matches are four zero counts. All 19 match (their
programs, refused after `found_in` or not, all have a Found oracle). The
refusals say more: the 67 of U3's own steps match by fault text and
position. Every Found and every `found` refusal went through the bridge
and the whole ownership walk; the tree and expects refusals stop before
`found_in`. Still to do: the reader
strips compare's `.take(` edits and ownership refusals stay "later layer"
there; moving them to compared needs KavaOutput's take edits (U9).

**The Roc-shaped tree** (the director's option A: an adapter, so the
transpiler learns no reshaping rule). The middle reads Ast exactly as the
Roc shapes it, through scaffolding: everything below is deleted when the
middle layers cut over to the hand Ast (their reads of Ast then become
the hand Ast's, by hand, as the front end's layers did), and each file's
header says so:

- `generated/roc_shaped_ast.ml`, module `Roc_shaped_ast`: js/roc/Ast.roc
  transpiled as the transpiled_trees harness writes it (its types are that
  harness's `ast.ml`, byte for byte), under another name so it can sit
  beside the hand `Ast` in one program. The name says what it is: the Ast,
  Roc-shaped. `port/module_names.txt` says so (`Ast Roc_shaped_ast`), and
  `Names.ocaml_module` is the one place a Roc module's OCaml module is
  spelled. `port/entry_points.txt` names `Parser.program_of`, whose
  annotation reaches every tag of the tree, so the dead-tag step keeps
  them all: the bridge builds them, out of the run's sight.
- `roc_shaped/` (built into the `port` library by generated/dune's
  `copy_files`, so it sits beside the module it builds and the middle that
  calls it): `roc_shaped.ml`, the converter, one pass from the hand Ast
  (`Roc_shaped.program : Ast.program -> Roc_shaped_ast.program`, and
  `hand_library` the other way); `roc_shaped_parser.ml`, Roc's
  `Parser.program_of` as the middle calls it (`Parser Roc_shaped_parser`
  in port/module_names.txt): the hand front end's resolved tree, converted.
  `roc_shaped_token_lines.ml`, the four TokenLines helpers the printer
  below calls, given as the hand printer's own (`TokenLines
  Roc_shaped_token_lines`).
- What holds the converter: gate 3's **Roc-shaped tree compare**
  (checks/compare_roc_shaped_trees.ml). Roc's AstLines, transpiled with Ast
  read as `Roc_shaped_ast` and Parser as `Roc_shaped_parser`
  (`generated/roc_shaped_ast_lines.ml`, `AstLines Roc_shaped_ast_lines`;
  entry `AstLines.resolved_lines_of`), prints `Parser.program_of`'s tree
  for every oracle input against its `.tree` oracle, the Roc's own tree:
  1365 of 1365. AstLines prints every field and tag of the tree, so every
  reshaping (options, lists, flattened records, an anonymous function's
  empty name, captures, scopes, labels, a while's order) is held on the
  whole corpus. Only the Canvas library is outside it (no input reads
  it); test/test_roc_shaped.ml holds that, and each reshaping beside its
  near miss. Planted: a while's Test_first and Test_after swapped, and a
  block's capture inverted; each failed it, the first line named. The
  found compare held much less of the converter, until the hand U3 read the tree itself: only what U3 reads and
  a Found shows (scopes, slots, catch bindings).
- Its cost, about 6 s where the hand printer takes 0.5 s: the generated
  printer's `out` is a Str appended a line at a time, quadratic in a
  tree's lines, since the transpiler declines a string builder for a
  field name another run module's record shares (KavaOwnershipTypes.Pass'
  `out`; docs/PLAN.md, "Run-wide decisions").
- scripts/transpiled_trees.shale empties the module table in its own
  copy of port/: there Ast and Parser are the front end itself.

Left over from middle-u12b, queued: a match of list patterns costs a
whole `Rlist.to_list` (O(n)) each time it runs, where Roc reads the length
and the items it needs. The corpus matches only `Str.split_on`'s short
results, but a match over a long list should take a length check and
`Rlist.get`s instead.

**The similarity rows** (`scripts/similarity.shale`) compare generated
OCaml with the hand OCaml in `front_end/`. No middle module has a hand
version, and no run got far enough to write any. They start to mean
something at a unit's cutover.

**The call per unit** (superseded: every unit is now written by hand, as
the top of this doc says; kept for the reasons each unit's size gives):

| Unit | Call | Why |
|---|---|---|
| U1 Edits, KavaTokens | by hand | 337 lines, glue to the hand lexer (`scan_one`, spans); refusals here are front-end shapes, not logic |
| U1 the rest, U2 | transpile | a grammar like Parser's; 86 refusals in a few kinds; two modules already clean |
| U3 | transpile, after U2 | the refusals are U2's kinds plus `return` in lambdas; Walk is one large dispatcher, the kind the transpiler did well on Parser |
| U4 | transpile | KavaBindings (2,625 lines) is a tree walk over Resolve's scopes, the same shape as Resolve |
| U5 | transpile, after blocker 2 and Dict | 7,708 lines, the largest unit; by hand would be the costliest |
| U6 | transpile, after blocker 1 | 7,377 lines, refusal only: can come late |
| U7 | transpile | one 2,891-line module; 46 refusals of the common kinds |
| U8, U9 | by hand | 2,815 lines of composition and text: KavaProgram.read is a sequence of calls, KavaOutput an edit list; the drivers replace the apps |

## 5. The order

The order of units and the oracle that holds each still stand. The
transpiler steps (2, and "transpile" in the units' rows above) are
superseded: each unit is written by hand, after docs/MIDDLE_TYPES.md's types.

1. **The end-to-end oracle** (no transpiler work): `scripts/refresh_middle_oracles.shale`
   writes kava's `strip` and `checked` outputs, or the refusal, for the
   corpus, with a MANIFEST like `oracles/front_end/MANIFEST`. It is cheap, needs no
   new Roc, and is the proof every later unit is held to.
2. **The transpiler learns the middle's shapes:** blockers 1 and 2, then
   the common kinds (declared records for anonymous and open ones, shared
   tags per union, `return` in lambdas, Rdict and Rset), each with unit
   tests beside a near miss, and `scripts/transpiled_trees.shale` held at
   1365 of 1365 throughout. Plus the hand-shaped front end
   (`port/cut_over_shapes.txt` kinds for Ast's reshaping).
3. **U1 and U2, the reader**, held to `kava-reader 1`; Edits and
   KavaTokens by hand.
4. **U3 and U4**, held to `kava-found 1`. Then the reader's oracle retires.
5. **U5 typing**, held to `kava-proved 1`.
6. **U8 and U7.** U8-a, `Kava_program.read` (the compilers' tree, C3, and
   the traps' split), held by compare_proved's `compilers' trees` line and
   its plants: what a backend reads. U8-b, the trap texts (`Trap_texts`:
   `quoted`, `messages`), held to each `.checked.js` and the wasm trap
   runs. Each trap's `anchor.operator` is held there, as the place its
   message names; `anchor.span` is held by nothing yet. For U9: a store's
   span is its target's Index node (the U6-U9 design's anchor table), and
   checked mode's patches are what will hold it. Math.abs is placed at the
   token before its `.`, as the Roc's checked builds place it: `Math`, or
   the `)` of `(Math).abs`, where the design's table says `Math`. U7, the
   contracts, held by the strip refusals and the backends' runs.
   This is where the wasm and x86 lanes can start. (The VM no longer waits
   for it: it runs stripped JavaScript and needs only the front end, so
   by the 12-11 call its lanes, docs/VM.md, come first, and this order
   resumes after them, every unit written by hand: first U1 to U3, which
   replace the transpiled ones in generated/, then on from U4.)
7. **U6 cost check and U9 output**, held to the end-to-end oracle. The
   cost check only refuses, so it can come last. Until it lands, the port
   accepts the cost check's refusals (they start `cost: `), and the
   end-to-end compare lists them as known gaps, never as passes.

**The first lane (60 to 90 minutes): the end-to-end oracle.**

- *Scope:* `scripts/refresh_middle_oracles.shale`, built from the shape of
  refresh_oracles.shale (the same kava build, the same refusal of a dirty
  checkout). For each `.kava` program of the corpus (section 3): `kava
  strip` and `kava checked` on its text, each output or refusal written as
  `oracles/middle/<path>.strip` and `.checked`. An `oracles/middle/MANIFEST`
  holds the commit, the kava build's key, the watched files (all of
  `kava/roc/*.roc` and the front end's), the counts and a digest. No
  OCaml, no new Roc.
- *Gates:* the refresh run twice gives byte-identical files (kava is
  deterministic); every kava/tests/refused program's oracle is its own
  first-line refusal, exactly (a check of the oracle against the corpus's
  own statement); the counts are written to the MANIFEST and held there;
  gates.shale's freshness line watches the new files; `shale gates.shale`
  green.
- *Then:* the transpiler lane (step 2), whose first measure is this probe
  run again to completion, with per-module refusal counts for all 69
  modules.

## 6. The VM question

**js/roc's VM runs plain JavaScript only, not kava's semantics.**

- The js package imports nothing (js/roc/main.roc:6-19, its dependency
  record `{}`), and Vm.roc imports only js modules (Vm.roc:71-84). Compile
  (Compile.roc:39-41) and Bytecode (Bytecode.roc:24-25) import Ast and
  ValueRules alone.
- The VM's numbers are F64. `ValueRules.arithmetic : Ast.BinaryOperator,
  F64, F64 -> Heap.Value` (ValueRules.roc:691), with remainder, power and
  the bit operations on F64 (:729-770). There is no i32 or i64 type and no
  trap.
- The playground runs a kava program by stripping it first
  (`KavaOutput.output_of` with `mode: Strip`, js/roc/JsApp.roc:59-66), then
  parsing and compiling the stripped JavaScript (:81-82). Strip writes no
  checks, so the VM runs JavaScript's semantics.
- **The bytecode compiler is shared, though.** js-x86 and js-to-wasm both
  run `Compile.program` on kava's tree (JsToX86.roc:506, 534, 548;
  JsToWasm.roc:193, 570, 597, 770, 833) and lower its bytecode with kava's
  facts beside it. Bytecode carries the places kava's facts are keyed by
  (`MakeArray`'s `at`, Bytecode.roc:101-103; `Declaration`, :381-384).
  Compile and Bytecode (2,305 lines) are therefore on the path to both
  backends, whatever is decided about the VM.

**Can the VM still be the in-OCaml reference?** Only through checked mode.
A checked build is plain JavaScript whose helpers throw kava's trap
messages (`$kava_i32`, `$kava_div_i64`, `$kava_item`, ...;
KavaTypingEdits.roc:271-354). kava's i64 is the safe-integer range
(KavaTypes' `safe_integer_range`), which F64 holds exactly. So the VM
running `kava checked`'s output should give the trap behaviour x86 and wasm
compile (x86 throws "the Error checked mode throws", JsToX86.roc:57-58).
This is unverified: nothing runs checked output on the VM today (JsApp
strips), and the helpers use `Math.trunc`, `Math.floor`, string `slice` and
`throw`, which the VM must support. A probe would settle it: run every
kava/tests program's checked build on js-vm and compare with its
`.checked.out`.

## 7. Risks

- **Box time.** The probe runs took 7 to 15 s each. The end-to-end refresh
  is about 1,530 programs × 2 modes of a native kava run, a few ms each, so
  well under 10 minutes, once kava is built. **A kava build that misses the
  shared cache** (any kava/roc or js/roc change since the last build) is a
  full Roc build of kava on a 2-core box; the front end's refresh says
  "minutes". Untimed here, so the first lane measures it and stops to ask
  if it passes 10 minutes. Each per-layer oracle app is a new Roc build of
  an app importing all of kava, a similar cost each time it changes.
- **The transpiler's gaps are wider than the front end's.** The front end
  met one record shape per type. The middle has open records, tags shared
  across unions, Dict and Dec, and two blockers that stop a run. Step 2 is
  real transpiler work, several lanes, before any middle module is
  generated.
- **The hand-shaped front end.** The middle calls Parser and reads Ast,
  whose OCaml differs from the Roc by hand reshaping. Until the transpiler
  knows those shapes (cut_over_shapes), every Ast-reading module refuses or
  mistranslates. The `transpiled_trees.shale` stopgap (the lexer pinned at
  `b0e1244^`) is a second risk of the same kind.
- **Order of Dict iteration.** Roc's Dict keeps insertion order, until
  a remove swaps the last entry into the removed one's place. The port's
  Rdict is a sorted AVL tree, which iterates in key order, so it changes
  any text built by folding a Dict whose keys were not inserted in order. The oracles
  print sorted, so they would not catch it; the end-to-end oracle would,
  if the corpus reaches such a fold.
- **The oracle's moving source.** kava/roc changes often (it is the
  compiler's focus). A per-layer oracle is pinned to one commit; a refresh
  that crosses a kava change moves every unit's target at once. Port
  against one pinned commit per unit, as the front end did.
- **Refusal-only layers come late.** Until U6 lands, the OCaml accepts
  programs Roc refuses. The end-to-end compare must list those as known
  gaps, never as passes.
- **The VM as reference is unproven** (section 6).
