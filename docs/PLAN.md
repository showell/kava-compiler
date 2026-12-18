# The plan: porting kava's parser to OCaml, by machine

The kava compiler is written in Roc, in the roc-js-interpreter repository.
This repository ports it to OCaml, starting with its parser. The port is
mechanical: a transpiler reads the parser's Roc and writes OCaml, and the
OCaml is held byte for byte to oracles that the Roc compiler writes.

The parser comes first because it has one clean entry,
`Parser.program_of : Str, Ast.Library -> Try(Ast.Program, Lexer.Fault)`:
text in, and a tree or a fault with a line and column out. That is easy to
hold to an oracle.

## The piece being ported

The front end that turns JavaScript text into a resolved tree is eight
modules in roc-js-interpreter's `js/roc/`:

| Module | Lines | Role |
|---|---|---|
| Lexer.roc | 631 | text to tokens; imports nothing |
| NumberText.roc | 116 | a number's text, which ends up in trees and fault texts |
| ParserBasics.roc | 471 | parser state, lookahead, faults |
| Parser.roc | 2,017 | recursive descent, one function per precedence level |
| ClassDesugaring.roc | 543 | classes become plain functions during the parse |
| ScopeLayout.roc | 121 | scopes |
| Resolve.roc | 364 | fills each name's slot before the tree is returned |
| Ast.roc | 775 | the tree's types |

Two more modules print what the oracles hold, and are ported with the rest:
`TokenLines.roc` (167 lines, the tokens) and `AstLines.roc` (2,109 lines,
the tree). The printer is written once, in Roc, and translated: writing it
twice by hand would let a field both versions forget pass unseen.

**What it covers for Kava:** a `.kava` program's main parse. The
reader (KavaReader) reads the additions first (types, contracts, claims,
holds); then `KavaOwnership.tree_of` blanks them out of the text in place,
so positions don't move, and hands the rest to `Parser.program_of`. It does
this twice per program: once with each `expect` read as code, once with
each `expect` cut.

**What it doesn't cover:** KavaReader itself (its grammar imports the check
and cost modules, so it isn't a clean cut); the smaller parses of fragments
in KavaBindings and KavaContracts; and programs the reader refuses, which
never reach the parser.

## The oracles

roc-js-interpreter's `kava` binary has four oracle modes, held there to
their own goldens by `js/port_oracles.shale`:

- `tokens`: the lexer's tokens with every field, or its fault
  (format `kava-tokens 1`, in TokenLines.roc's header);
- `tree-unresolved`: the parser's tree before ScopeLayout and Resolve run,
  so a wrong slot can be traced to Resolve, not Parser (format
  `kava-tree 1`, in AstLines.roc's header);
- `tree`: the resolved tree, or the parser's fault;
- `blanked`: a `.kava` file's two texts the parser reads,
  `ExpectsAsCode` and `ExpectsCut` (format `kava-blanked 1`, in
  KavaPortOracles.roc's header).

`oracles/` holds the `tree` mode's output for the whole corpus, and
`scripts/refresh_oracles.shale` writes it all again when the Roc parser
moves. The `tokens` and `tree-unresolved` oracles were held too until each
layer above them matched its own; then they retired, by the policy "a
layer's oracle retires once the next layer matches its own; the final
layer's oracle stays as the end-to-end proof" (docs/GATES.md, gate 3).
kava's modes for them stay in roc-js-interpreter. `oracles/README.md` says
the layout; `oracles/front_end/MANIFEST` names the roc-js-interpreter commit and the
kava build that wrote them.

The inputs are every `.js` file in `js/tests` and `js/tests/refused`, and
the two blanked texts of every `.kava` program the reader accepts (kava's
tests, the benchmark programs, the canvas scenes, kava's library and the
squares race). A program the reader refuses is listed in the manifest with
its refusal, not used as an input.

## The transpiler

It is written in OCaml: it is a program we keep, it reads a line format
any language can read, and it is the repository's first real OCaml work.

- **It reads `roc-ast --flat`** and writes **one `.ml` per `.roc`**. Where
  a choice depends on a type, it asks roc-types.
- **It refuses** any construct it has no rule for, naming the node's kind
  and span. It never guesses. A refusal is first a question of whether the
  Roc was awkward. Awkward Roc is answered here, by a fragment or a rule
  with a marker; the Roc is never rewritten for the port, since every Roc
  change costs roc-js-interpreter's slow gates.
- **While a layer is being transpiled, its generated `.ml` files are
  committed** in `generated/`, so every translation can be reviewed as a
  diff. (None is now: every layer so far is cut over.)
- **The generated OCaml is never edited by hand** until its layer's cutover
  (below), when it moves to `front_end/`.
  A wrong translation is fixed in the transpiler, in the support library,
  or by a fragment (`port/fragments.txt`).
- **It leaves suspicion markers** where a translation is correct by its
  rules but worth a reader's eye:
  `(* port-suspect <score> <kind>: <why> *)`. `scripts/suspects.shale`
  lists them, highest score first. (`scripts/strip_markers.shale`, which
  copied generated/'s files without them for reading, was retired once
  no marker was left; git history keeps it for the next transpile.)

Most of the code maps directly:

| Roc | OCaml |
|---|---|
| nominal unions (Expression, Statement, Pattern, Target) | variants |
| structural unions used through an alias (BinaryOperator, Slot) | ordinary variants |
| builtins' error tags such as `OutOfBounds` | one ordinary variant per builtin (docs/builtins.md) |
| error tags merged across `?` | a named ordinary variant for the merged set, each callee's error mapped into it |
| generic aliases such as `Parsed(a)` | parameterized types |
| `Box` | nothing: OCaml values are boxed already |
| `match` with guards | `match` with `when` |
| `Try`, `?` and `return` | `result`, and one local `Return` exception per function |
| `??` | a match on the result |
| `var $x`, `while`, `for x in list` | `ref`, `while`, an iteration |
| record update `{ ..r, f: v }` | `{ r with f = v }`, once the record has a declared type |
| module-level constants | top-level `let`s |
| string interpolation | `^` |
| `crash` | `failwith` |
| inline `expect` | nothing: skipped and counted in the module report, since the oracles hold the behaviour |
| hand-written `is_eq` | translated as written, never replaced by `=`, whose NaN rule differs |

**Names.** Values and type names are snake case (TokenPlace ->
`token_place`); a Roc name that is an OCaml keyword gets a trailing
underscore. Constructors take OCaml's style too: a tag is split at each
capital after the first, the rest lowercased, joined with `_`
(TemplateWhole -> `Template_whole`). `port/names.txt` overrides any of
these, one `RocName ocaml_name` a line.

### The five hard spots

1. **Records are structural in Roc and nominal in OCaml.** Every record
   shape needs a declared OCaml type, and a field name two types share
   makes OCaml pick the wrong one. The transpiler declares a type for each
   record shape roc-types reports and annotates where a field name is
   shared. Record update needs this too.
2. **Early `return`** (most of them in Parser.roc, some inside lambdas).
   OCaml has none; the translation is a local exception per function or
   lambda (`let exception Early_return of t`).
3. **Roc's `List`** is a value with O(1) indexing and cheap append when
   uniquely held. The lexer appends per token and per string byte, so a
   copying list would be quadratic. The support library's `Rlist` is a
   persistent vector with O(log n) get and append and true value semantics.
4. **Method-call syntax** (`text.to_utf8()`): which module's function a
   call names depends on the receiver's type, so roc-types answers it.
5. **Numbers and their texts.** Roc's `F64.to_str` gives the shortest
   digits that read back exactly, and `F64.from_str` refuses texts OCaml's
   `float_of_string` accepts; the support library has Roc's rules for both.

**Numbers are pragmatic.** Roc's U64 and I64 live in OCaml's 63-bit `int`,
with every operator checked: an answer Roc would crash on crashes here, and
an answer past 63 bits raises `Crash.past_63_bits` rather than going on
with a value Roc would not give. `docs/builtins.md` has the details.

### One rule for OCaml names

**Superseded (the delete-model branch, 2026-12-11).** The rule below was
the walk's model of the emitter's OCaml scoping. Its refusals are gone,
except Var_shadows_var, a Roc-side rule; the names check
("Checking the emitted OCaml") holds the output instead, and
"Deleting the model" lists what went, each with its proving fixtures.
What follows is kept as the record of what the walk used to refuse.

Two Roc bindings can get one OCaml spelling: port/names.txt renames vars
(`ParserBasics.State:$onward` and `$at` both go to `state`) and bare names,
a var drops its `$`, a keyword takes a `_`, and the module's own `M.limit`
is written `limit`. Six reviews found such collisions one shape at a time,
each a silent miscompile. So one rule decides them all, in one function,
`Translate.name_resolution`, which `Translate.definition` calls once,
before any text is emitted:

- **The rule.** Every read of a name, and every assignment to a var, must
  reach in OCaml the binding it reaches in Roc. The function walks the
  definition with Roc's scopes, each binding with its OCaml spelling:
  parameters, pattern binders (lambdas, branches, `for` items, lets), vars
  (renamed or not; ref, shadowing or fold alike, each bound from its
  declaration to the end of its block). Each read is resolved twice: by
  its Roc name, and by the OCaml name the translation spells it with
  (`var_name`, `Names.value`, `function_name` for the module's own `M.x`,
  `nominal_function` for its own `M.Type.f`). Where they differ, the
  binding OCaml reaches hides the one Roc reads: refused, once a pair, as
  Name_collision, at the hiding binding, naming both Roc bindings and the
  shared OCaml name. A binding spelled as a name generated code calls
  (`ref`, `not`, `raise`) by a rename is refused the same way.
- **Why reads, not mere scope** (the owner's call, 2026-12-11). A
  collision matters only where a read resolves to a different binding in
  OCaml than in Roc, so comparing the two resolutions read by read is the
  precise rule for the reads it sees (the emitter's own reads are
  modelled below, which is the rule's weak point: see "Checking the
  emitted OCaml"). Example: `var $lines = lines` is `let lines = lines in`. The
  parameter `lines` and the var share a spelling, but the parameter is
  never read again, so nothing differs; refusing every pair in scope
  together would refuse this accepted idiom.
- **Names the emitted text calls.** Names.reserved_values is exactly the
  Stdlib values the templates call unqualified (`not`, `ref`, `raise`):
  a test scans the string literals of translate.ml, loops.ml and
  equality.ml and fails on a call missing from the list or a listed name
  none calls. A derived equality of the module's own type is called
  unqualified too (`token_kind_is_eq`), so a binding spelled `*_is_eq` is
  refused. Everything else the text calls is qualified (`Rlist.`,
  `Crash.`) or a generated binder whose scope holds generated text only
  (`value`, `error`, `repacked`).
- **Targets OCaml can bind.** A port/names.txt target is emitted as
  written, so `Names.read` refuses one that is a keyword, no identifier,
  or primed (`Names.is_rename_target`), naming the file's line: a prime is
  for generated names alone.
- **The layout it knows.** Where the translation moves code into a binder's
  scope, the walk does too: in a result position, a match whose branches
  return but one continues the block inside that one branch, so its
  binders scope over the rest of the block (the walk assumes so in every
  block, which can only refuse more). A hoisted `?` and an
  evaluated-in-order operand never cross a binder (Totality.direct_tries).
  The reads the emitter adds at a loop's end (the `loop_N` call's
  arguments, the fold's closing accumulator) are resolved in the body's
  last scope (`walk_loop_body`).
- **At module level.** `Translate.refuse_module_name_collisions`, called by
  `Emit.module_text`, refuses two definitions with one OCaml name (the
  later `let` would win), and a definition spelled as a reserved value or
  as a derived equality the module holds (`Equality.held_names`).
- **Generated names.** `evaluated_N`, `tuple_item_N`, `tried_N` and
  `loop_N` take a prime when the function's table of OCaml spellings
  (every binding and read it saw) has them, and no Roc name is spelled with
  a prime, so they meet no Roc binding.
- **Also in the walk:** a `var` declared where a var of its Roc name is in
  scope (Var_shadows_var: the order rules know a var by its name). A
  pattern binding a `$` name stays `bound_name`'s refusal (Var_in_pattern).
- **What it replaced** (2026-12-11): `var_collision` and its three checks
  (a ref var against every plain binder; `moded_var_collision`, a moded
  var against later unqualified reads and binders; `var_shadowing_var`),
  which compared Roc spellings with OCaml ones, missed qualified reads and
  var-against-var collisions, and reported one per definition.
  Var_shadows_name and Var_renamed_onto_name folded into Name_collision.

### Checking the emitted OCaml (steps 1 and 2 built, beside the walk)

**Built (the translation-check branch).** transpiler/provenance.ml: every
value name a template writes goes through `Provenance.emit` (or
`Provenance.generated`, a binder and its read numbered together, or
`Provenance.stdlib`). While recording (main.exe only; the unit tests see
plain spellings) it writes a sentinel that `Provenance.splice_names` replaces,
so the .ml is byte-identical, and main writes `<module>.names` beside it.
A Roc read's binding comes from `name_resolution`'s Roc side
(`roc_reads`, keyed by node and name; `loop_scopes` for the reads the
emitter adds to a loop); a binding's identity is its Binding node, a var's
statement, or `M.x` for a top-level value. transpiler/checks/check_names.exe reads the
.cmt files (compiler-libs) and checks every `Texp_ident` by its
identifier's own location (a parenthesized read's `exp_loc` takes in the
parentheses), and fails any local binder or read with no provenance.
transpiled_trees.shale prints `names checked: N reads, M mismatches`.
**Fixtures.** transpiler/checks/name_fixtures.ml builds the captures the round 5 to
7 reviews found (P1 to P8 and the mutants of round 7's item 6) as Roc
trees, each beside its near miss; scripts/name_fixtures.shale (gate 2, and
transpiled_trees.shale) builds them and fails unless every capture has a
mismatch and every near miss none. One
repro has no silent form: a module value renamed onto `ref` makes `:=`
and `!` fail to type, so the build refuses it first (its near miss is
kept). **The one-function rule** is test/test_emitted_names.ml: snippets
translated while recording, parsed by compiler-libs' parser, every bare
`Pexp_ident` and `Ppat_var` at a recorded offset (no typing needed).
Step 5, the deletions, is done: see "Deleting the model" below.
Differences from the design: no `Roc read of <node id>` resolved at check
time; the table carries the Roc binding's node id directly. A qualified
path with no provenance must start at `Roc` or `Stdlib`; one to a module
of the run carries its Module_value and must reach that module's export.

**After the review (2026-12-11).** Generated reads and the emitter's own
reads (loop calls, the fold's accumulator) are keyed by synthetic node ids
(negative, never roc-ast's), so a Roc read can't take their label; names.txt
targets spelled like a generated name (`loop_1`, `evaluated_2`,
`tuple_item_1`, `tried_1`) are refused. Var binders and reads carry a
version (`Roc_var_binder`, `Roc_var_read`). The walk binds a block
declaration's pattern before its right side, as Roc's Can does
(Can.zig:10048, then :10100), so a local lambda that reads its own name is
`let rec`. Alternatives' binders all carry the first alternative's node.
transpiled_trees.shale pins the exact fixture list, and a caught fixture
must be caught by a read reaching the wrong binder.

**The walk against Roc's Can (read-only survey of Can.zig).** Where Roc's
scoping differs from the walk, and why each is safe or fixed:
- A declaration's own name in its right side: fixed (above). A
  non-lambda self-read is Roc's error (self_referential_definition,
  Can.zig:8722), so no accepted program has it.
- A later sibling read in a block: Roc's error
  (local_reference_before_definition, Can.zig:8765); block-local mutual
  recursion is an error too (Can.zig:20806). The walk's module fallback
  never meets an accepted program.
- A `var` redeclared over one in scope: Roc warns (Can.zig:21185); the
  walk refuses (Var_shadows_var), which only refuses more.
- A var assigned from inside a lambda: Roc's error
  (var_across_function_boundary, Can.zig:9998); the emitter refuses a
  lambda that reads or assigns a var it doesn't declare (Var_capture);
  a lambda's own vars are translated (the owner's call, 2026-12-11).
- Guards see their branch's binders, or-patterns bind the first
  alternative's (Can.zig:14252), `for` items scope over the body, and a
  `var`'s initializer is walked before the var: the walk matches.
- Module definitions are order-free (DeclIndex.zig:324): the walk resolves
  any name it doesn't find locally to the module.
**Deleting the model (step 5, the delete-model branch).** Each piece of
`name_resolution` and its neighbours that only modelled the emitter's OCaml
scoping, with the fixtures (transpiler/checks/name_fixtures.ml) that show the checker
catches what it refused. A piece goes only once its fixtures are caught with
it gone, one commit each; the corpus's .ml and .names stay byte-identical.
**Done** (the delete-model branch, its last row on pass-options): every
row below is deleted, and main.exe refuses no capture at translate time;
the names check is the only guard: in every transpile.shale run, and on
the fixtures in gate 2 (docs/GATES.md).

| piece | what it refused | proving fixtures |
|---|---|---|
| the continuing-branch layout, `in_roc_scope` | a continuing branch's binder over the rest of the block | r7_p3_continuing_branch_in_loop, r7_continuing_branch_over_parameter |
| `walk_loop_body`'s emitter reads | a body binder over the loop call's arguments, the fold's accumulator | r7_p1_while_call, r7_p2_fold_result, r7_p4_renamed_var_in_loop |
| the walk's Stdlib rule (a binding renamed onto `not`, `ref`, `raise`) | a local hiding a name the text calls | names_local_onto_not (new); `ref` has no silent form, the build refuses it |
| `bound_name`'s Reserved_name, Names.reserved_values and its scan test | a Roc binding spelled `not`, `ref`, `raise` | names_roc_local_not (new) |
| the module-level check's duplicates and Stdlib rule | two definitions with one OCaml name; one onto `not` | r7_p5_module_level, names_module_value_onto_not (new); r7_module_value_onto_ref_clean (the build refuses `ref`) |
| Unqualified_renamed_name | the module's renamed `x` read unqualified | r7_p8_unqualified_renamed_call |
| `resolve`: each read by its OCaml spelling (Name_collision) | every capture in plain lexical scope | r5_rename_onto_var, r6_two_vars_one_name, names_two_refs_one_name (new), r6_var_beside_own_qualified, r6_keyword_rename, r6_bare_rename, r7_p7_nominal_function, r7_guard_under_var, r7_assigned_under_plain, r7_for_item_over_var, r7_branch_over_var |
| the `*_is_eq` rule (`name_resolution`'s and `refuse_module_name_collisions`), Name_collision itself and `name_collisions_refused` (pass-options) | a local or a definition spelled as a derived equality | names_local_is_eq, names_definition_is_eq (new: a declared union compared with a typed `==`, the derived text emitted as main.ml emits it) |

Every piece of the model is gone. The Roc side stays: `roc_reads`,
`var_versions` and `vars_at_loops`, Var_shadows_var (`name_resolution`'s
`var_shadow_refusals`, its only refusal), `Names.read`'s target checks, and the
spellings `generated_name` primes against.

Still open: the walk is a model. A roc-ast mode exporting Can's
`e_lookup_local` (lookup span -> pattern span) would let check_names hold
the table's Roc ids to Roc's own answer.

### Roc's own scoping as the Roc side (built on the roc-scopes branch, waiting for roc-types format 2)

**Built (roc-scopes).** The owner chose roc-types (format 2 is on
roc-types' can-bindings branch, waiting for its CI build). Here:
transpiler/can_bindings.ml reads format 2 and holds a walk's answer to it
(the join and the match rules, one module); checked_types.ml reads format 1
or 2. Check 1 is in `Translate.definition` (refusal Walk_binding_differs),
fed by `name_resolution`'s `walk_answers` and the environment's
`roc_can_scopes`, which main.ml builds per module. Check 2 is in
transpiler/checks/check_names.ml, given app.types and run.flat by transpile.shale.
Until format 2 is installed, each check prints
`can check: skipped: no format-2 file (...)` (main.exe, check_names, and
gates.shale's gate 2 line for the fixtures), never silently.
**Tested** with a hand-written format-2 sample in test/test_transpiler.ml,
check 1 planted (a walk resolving a read to the module's `g` where Can
binds the parameter: refused, naming both). **Check 2 planted** once, in
scratch: a format-2 file made from the corpus run's own .names tables
gave 2750 reads held, 0 disagreements; one record corrupted gave exactly
one mismatch, naming the walk's var and Can's pattern.
**Unverified until the real binary runs:** the spans Can writes against
roc-ast's (a var's pattern at `var `'s end, a top-level pattern at its
definition's start), and whether desugarings other than interpolation
pass the filter. **Found:** roc-ast gives a punned record field
(`{ under }`) no span, so 186 of the corpus's Roc reads can't be joined;
check_names counts them in its `can check:` line, and check 1 passes them
over.

The design, as reviewed:

**The goal.** Today a Roc read's binding comes from the walk
(`name_resolution`: `roc_reads`, `var_versions`, `vars_at_loops`), and the
emitter labels its names from the same walk, so a wrong walk is certified
(translation-check review, finding 3). After this, the binding comes from
Roc's canonicalizer (Can), and the walk is checked against it.

**Where Can's answer comes from.** The full design, with what each tool
can reach, is roc-ast's docs/CAN-BINDINGS.md (branch export-lookups).
In short: roc-ast runs Roc's parser only. Can needs the Builtin module,
which only Roc's `eval` and `compile` reach, and that is roc-types' build.
roc-types already runs Can and the checker on every module of
`kava/roc/Kava.roc`, once a transpile, and already prints a `t` line for
each `e_lookup_local`. So the recommendation is that **roc-types** prints,
as format 2:

- `l` records: a local read's span, then its binding pattern's tag and
  span (`e_lookup_local.pattern_idx`, Expression.zig:170). A read of the
  module's own top-level value is local in Can, so `Module_value` reads are
  covered too.
- `r` records: a var reassignment's span, then the var's pattern span
  (`s_reassign.pattern_idx`, Statement.zig:66).

Can models which var a read or an assignment names, never which assignment
a var read sees: versions stay the walk's (finding 2 stands, as dataflow).

**The join.** Spans, as the types join already does. For each roc-ast read
node, Can's candidates are the `l` records at its span; a desugared lookup
(interpolation binds at the read's own span) is dropped by keeping only
bindings at a roc-ast binder's span other than the read's. Exactly one
distinct binding span must remain, or the run fails naming the read and
the candidates. Measured on the corpus first, before the check is on.

**The checks (step 2).**
1. **The walk against Can, in main.exe.** After `name_resolution`, each
   read in `roc_reads` (and each var read's var, each assignment's var):
   the walk's binder node's span must be Can's binding span. A
   disagreement fails the run, naming the read, the walk's binding and
   Can's.
2. **OCaml against Can, in check_names.** The .names table's Roc reads
   carry the read's own node id beside the walk's binder
   (`Roc_read { read; binder }`, `Roc_var_read { read; var; version }`).
   check_names reads run.flat (node spans) and app.types (the `l`
   records) itself, and for every Roc read the binder OCaml reaches must
   carry the Roc binding whose span is Can's. So the OCaml is held to Roc's
   own scoping without the walk in between; the walk's label is held
   separately, by check 1.

**Costs.** roc-types: about 40 lines, a FORMAT.md section, format 2, pin
unchanged (0.1.0_RC1). Its build links LLVM and runs on GitHub Actions,
so a new asset needs the branch pushed and the workflow run (the owner's
call); a local build on this box is likely past 10 minutes. The install
needs the tools mount writable. Output: app.types grows about 1.2 MB on its
7.0 MB (28 382 local lookups). kava-compiler: `checked_types.ml` reads
format 2, a new `can_bindings.ml` (the join), the two checks, provenance's
two changed constructors, transpile.shale's header check, and a fixture.
transpiler/checks/name_fixtures.ml's trees are built by hand with no spans, so Can
never sees them; the new fixture is a small Roc app (review finding 3's
local recursion beside a module value of the same name) run through
roc-ast and roc-types, with the walk planted wrong, which must fail.

**Risks.** A desugared binding at a real binder's span (`?`, `for`) would
pass the filter; the one-distinct-span rule fails loud instead of
guessing. Spans may differ by a byte (a var's `$`); measured, fixed in the
reader. The unit tests' and name_fixtures' hand-built trees have no Roc
source, so both checks run on real transpiles (the corpus, the new
fixture app) only. A roc-types pin move re-checks the CIR tags.

**Names introduced.** roc-types: the `l` and `r` records, format 2.
kava-compiler: `can_bindings.ml` (Can's binding span for each read span,
after the join), `Roc_read { binder; read }` and
`Roc_var_read { var; version; read }` (the read's own node beside the
walk's answer; none for a read the emitter adds), the failure
`Walk_binding_differs` (main.exe: the walk's binding is not Can's),
`walk_answers`, `roc_can_scopes`, and in check_names `roc_can_view`,
`roc_can_state`, `roc_can_check`, `roc_can_reads` and
`roc_can_unspanned_reads`.


The rule above checks a *model* of the emitter's scoping. Any read or binder
the emitter writes on its own (a loop call, a fold's result, `ref`, a
derived `_is_eq`) escapes it until the model learns it, and seven reviews in
a row found one. The alternative is to check the output, which is
translation validation.

- **What the compiler already gives.** dune builds with `-bin-annot`, so
  the harness's build of the generated modules leaves a `.cmt` for each.
  compiler-libs (`Cmt_format.read_cmt`, then `Tast_iterator`) gives every
  `Texp_ident` with its `Path`. A `Pident` carries a unique `Ident.t`, the
  same one its binder's `Tpat_var` or `Tpat_alias` carries, and the
  binder's `loc`. So OCaml's own resolution can be read, exactly.
- **Provenance.** Every name the emitter writes goes through one function,
  `emit_name ~provenance spelling`, where provenance is `Roc binder <node
  id>`, `Roc read of <node id>`, `Module <M.x>`, `Generated <kind>` or
  `Library`. The function writes a sentinel, and the module's final
  assembly replaces each sentinel with its spelling while recording `byte
  offset -> provenance` in a side table (`<module>.names`). The .ml stays
  byte-identical. Comment markers would change the text and bloat it, so I
  rejected them. One spelling function is also the cure for the walk's
  copied dispatch.
- **Roc's resolution.** This is still a model, but a small one. Roc's
  scoping is plain lexical (parameters, patterns, lets, vars to the block's
  end), and the walk already computes it, minus all of the OCaml layout
  knowledge. Roc's own canonical resolution (Can) would be better, but
  neither roc-ast nor roc-types exports it today. Exporting it is a Roc-side
  change, worth asking about upstream.
- **The check.** Every `Texp_ident` must have a provenance, and a local
  one with none fails: every name is labelled, by construction. A label
  can still be wrong, and the check trusts it; what it proves is
  relative to the walk's model of Roc's scoping and order (below).
  - A Roc read must reach the binder that the walk's model of Roc's
    resolution names. A var's read must reach a binder holding the version
    Roc's order gives it there (its `var` statement, an assignment, a loop
    body's entry or a fold's `for`); a ref's binder holds every version,
    so for a ref var the check is per binding, not per value.
  - A `Module M.x` read must reach M's top-level `x`.
  - A generated read must reach a generated binder or a library path.
  - No Roc-sourced read may reach a generated binder.
  - `not`, `ref` and `raise` must reach `Stdlib`.
- **Cost.** About 40 template sites move to `emit_name`, plus 150 to 200
  lines for the sentinel table and a `transpiler/checks/check_names.exe` on
  compiler-libs. Gate time: a second small exe in the harness's dune build,
  and under 1 s to read eight .cmt files, so about 2 s on its 12 s.
- **What it deletes.** In `name_resolution`: the continuing-branch layout,
  `walk_loop_body`, the OCaml spellings and `in_roc_scope`. Also the
  module-level check, the `*_is_eq` rule, the reserved-values scan test and
  the hand list it guards. What stays: Var_shadows_var (a Roc-side rule),
  `Names.read`'s target checks (an earlier, clearer error), and
  `generated_name`'s priming (it keeps the text valid; the check proves
  it).
- **Risks.**
  - It checks what the harness builds: the eight corpus modules. Unit
    tests' synthetic trees would need an in-process typecheck of a
    snippet against the support library's `.cmi`s (doable, but the
    biggest unknown).
  - A capture that breaks typing shows up as a build error, not a named
    refusal. That is loud, but less precise.
  - Refusal moves from translate time to gate time.
  - compiler-libs' Typedtree changes between OCaml releases; the toolchain
    is pinned.
  - The `emit_name` migration is one large diff, and a template missed in
    it is caught only when the harness reaches it.
- **Recommendation.** Build it, but beside the walk first. Make P1 to P5
  of round 7 harness fixtures, and have the check catch each of them and
  every earlier review's repro. Only then delete the model's layout
  knowledge. Keep the walk's Roc-side resolution as the oracle until Roc
  exports its own.

### Run-wide decisions (known action at a distance)

Two of the transpiler's shape decisions are made once a run, keyed by a
name, not per function. A function written in one module can then change
the OCaml of another module it never calls. Either change is a build
error, never a silent wrong answer, but it lands in whichever lane added
the function, though that lane never touched the module that changed.

- **A lone error tag's option** (transpiler/options.ml, `decide`'s
  `option_error_tags`). A `Try(ok, [Tag])` is `ok option` only if no use
  anywhere in the run keeps it a result. One such use (a `?`, a method or
  an operator reading the value, a method's result given as the
  function's own, and so on) turns every `Try` with that error tag into a
  result, in every module. U3's KavaOwnershipPaths.tracked_of did this to
  `NotFound`, and so changed U2's KavaReaderExpects.joined_line. Each run
  prints the decision and the use that made it:

      optional error declined: NotFound: a method's result is the function's result (in KavaOwnershipPaths.tracked_of); so every Try whose error is NotFound alone, in every module of the run, stays a result

  A tag that flips moves from an `optional error:` line to an `optional
  error declined:` line (or back), so a lane compares these lines with the
  last run's before it looks at a generated diff. The cure is to decide
  per function result (the function's own Try), not per tag. That is not
  built.
- **A string builder** (transpiler/string_builders.ml). A Str field is a
  builder only if no record of the run with the same field name reads it
  or prepends to it. So `AstLines.Lines.out`, printed for the Roc-shaped
  tree gate, is a plain Str, because KavaOwnershipTypes.Pass also has an
  `out`. The marker on the field says so (`string-builder-declined: its
  field name is shared with KavaOwnershipTypes.Pass`). Its cost: the
  generated printer is quadratic in a tree's lines, about 6 s on the
  corpus where the hand printer takes 0.5 s (docs/GATES.md, the Roc-shaped
  trees).

## The support library

`roc_builtins/` is Roc's builtins with Roc's meanings, written by hand and tested on
its own (`test/`), one function for each builtin the parser calls.
`docs/builtins.md` is its allow-list.

### What a layer translates

- **Reachability first.** A layer translates only what its entry points
  reach (`port/entry_points.txt`, one `Module.function` a line: none now,
  since every layer so far is cut over; before Resolve's cutover,
  `Resolve.program`, and before the parser layer's, the tree printer's
  `AstLines` entries). The graph is
  every call between the run's modules, plus `==` on a nominal type, which
  reaches its own `is_eq`. An unreachable definition is not translated,
  gives no refusal, and the module report lists it.
- **Equality on demand.** `==` on a type with no hand-written `is_eq` gets
  a generated `<type>_is_eq`, named by that rule (`where_is_eq`,
  `binary_operator_is_eq`), only for types whose equality is reached:
  records field by field, unions by an exhaustive match, lists through
  `Rlist.equal ~eq:` with the item's equality, Bool through its own.
  **`=` where it is provably the same** (the owner's decision 2, the
  passes-finish branch): `Equality.decide_structural`, once a run over the
  compared types, writes OCaml's `=` (`<>`, `( = )` where passed) for a
  type whose every part is a number, Str, Bool, F64 (IEEE `=` either way),
  a list or Box of such, or a record or union of the run made of them;
  `Equality.structural_refusal` keeps the derived one, printing why, for a
  part with a hand-written is_eq, a function, a type variable, a cut-over
  module's type (its OCaml is hand-owned) or no rule (Dict, Set, Dec).
  The compared types stay in the string-builder and option decisions as
  before, so none becomes an Rbuilder (which `=` raises on). In the
  harness: Ast.Binding and ParserBasics.Enclosure by `=`; Lexer.TokenKind,
  Break and Spelling derived (cut over); derived `_is_eq` 46 to 35.

### Oracles for later layers

The four oracle modes in roc-js-interpreter's `kava` (tokens,
tree-unresolved, tree, blanked) stay as they are, whichever oracles this
repository still holds; no new modes are added
to the compiler. An oracle a later layer needs is a small Roc app in this
repository (under `oracles/roc/`) that imports roc-js-interpreter's
packages by path (`js/roc/main.roc`, `kava/roc/main.roc`) and prints.

## The milestones

1. **The oracle modes and their goldens,** in roc-js-interpreter. Done.
2. **This repository:** dune, the support library and its tests, the
   oracles, their refresh script, the coverage report and `gates.shale`.
   Done.
3. **The lexer,** translated, with every token oracle matched. Most of the
   transpiler gets built here, and gates 3 and 4 (docs/GATES.md) arrive
   with it. Done, and cut over: `front_end/lexer.ml` and
   `front_end/token_lines.ml`. TokenLines' `f64_bits` was the one fragment;
   it became plain code, and lives in `front_end/ast_lines.ml` since
   token_lines.ml retired with the token oracle.
4. **Ast, the tree printer and NumberText.** Done, and cut over with the
   parser layer (below).
5. **ParserBasics, Parser and ClassDesugaring,** held to the unresolved
   trees and the faults. Done: 1264 of 1264 unresolved trees. Cut over
   (2026-12-10): Ast, NumberText, ParserBasics, Parser, ClassDesugaring,
   ScopeLayout (the parser calls it as it parses; Resolve never does) and
   the printer AstLines are in `front_end/`, owned by hand. Until Resolve's
   cutover, Parser.program_of and AstLines.resolved_lines_of lived in
   `driver/program.ml`, since `front_end/` couldn't call generated code;
   they are back in parser.ml and ast_lines.ml now. The
   Lexer equalities the parser compares moved from generated/equality.ml into
   `front_end/lexer.ml`. Improved by hand since: the printer (one Buffer,
   labelled arguments), ParserBasics (a token array, plain ints, options),
   ScopeLayout and NumberText (folds, digits as a string), ClassDesugaring
   (labelled arguments, folds). Parser itself followed ("Handoff", below).
6. **ScopeLayout and Resolve,** held to the resolved trees. Done: 1264 of
   1264 resolved trees. Resolve is cut over too (the resolve-cutover
   branch, `front_end/resolve.ml`) and improved by hand, so no front-end
   module is generated now, and Ast has changed shape since (the ast-reshape
   handoff, below). The transpiler's last end-to-end run:
   gate 4 at 598d741 regenerated resolve.ml byte for byte against the
   pinned Roc.
7. **A timing,** recorded but not raced: the whole corpus parsed by the Roc
   dev build and by the OCaml native build. Done (2026-12-10,
   `scripts/time_parse.shale`): the 1264 inputs parsed, resolved and
   printed (kava's `tree` mode; the port's `commands/tree.exe`), one process
   per input, wall time summed, three runs on a box whose load rose from
   0.4 to 1.2 during them (another lane was working):

   | Run | Roc dev build | OCaml native |
   |---|---|---|
   | 1 | 10.6 s | 19.0 s |
   | 2 | 14.6 s | 23.3 s |
   | 3 | 22.3 s | 27.6 s |

   The OCaml in one process, all 1264 inputs with the compare: 6.5 s. The
   port is the slower one per process, and one input dominates it:
   `queens.kava`'s text, 2.7 s alone. The likely cause is the printer's
   strings: Roc appends to a uniquely held Str in place, and the
   translation's `^` copies the whole string each time, so printing a big
   tree is quadratic. That is the improvement lane's first target, not a
   translation error (the trees match).

   **After the string-builder rule** (2026-12-10, transpiler/string_builders.ml:
   `Lines.out` is an `Rbuilder`, docs/builtins.md), the same script, load
   0.3 rising to 1.0:

   | Run | Roc dev build | OCaml native |
   |---|---|---|
   | 1 | 10.1 s | 10.5 s |
   | 2 | 17.3 s | 19.0 s |
   | 3 | 22.8 s | 22.7 s |

   The OCaml in one process, all 1264 inputs with the compare: 6.5 s before,
   1.0 s after; `queens.kava` alone: 2.7 s before, 50 ms after. The sums
   are now a tie because they measure starting a process: the smallest input
   (`01-hello.js`, 99 bytes) takes 4 to 6 ms in either, so 1264 starts
   are most of the 10 to 23 s, and the drift between runs is the box's. Per
   input, on the eight largest inputs (best of three, interleaved), the
   OCaml is 2.4 to 4.5 times as fast as the Roc dev build: `queens.kava`
   56 ms against 198 ms, `city.kava` 24 against 109, `font.kava` 31
   against 116. No profile was taken: perf is installed, but the box's
   `perf_event_paranoid` is 4, which refuses it.

   **So `scripts/time_parse.shale`'s per-process totals measure process
   start, not parsing,** and say little now. The per-input view is
   `scripts/time_large_inputs.shale` (the largest inputs, best of N, Roc and
   OCaml interleaved, and the smallest input as the start-up floor). A
   second run of it, quieter box: `queens.kava` 38 ms against 167 ms,
   `city.kava` 21 against 92, `font.kava` 20 against 91; `01-hello.js`
   3 ms in both.

After milestone 6 we know how mechanical the port really is. The
transpiler's refusals, the fragments it needed and the size of the
support library are the measure, and that measure decides how the reader,
the checks and the backends are ported.

## The cutover, layer by layer

Once a layer's oracles match (the lexer's tokens; then the parser's trees;
then the resolved trees), that layer changes mode: its OCaml becomes the
source, owned and improved by hand, and the transpiler moves on to the next
layer. Improving it is expected, not optional: the aim is OCaml better than
the Roc it came from. For a layer past its cutover, gate 4 no longer
regenerates its files; the oracle compare stays as its regression test.
The files move with `git mv` from `generated/` to their own folder
(`front_end/` for the front end; `vm/` for the VM, its own dune library,
since `compiler` can't depend on `port`), so their history is kept, and their suspicion markers move with them, as the
improvement's starting list. `scripts/transpile.shale` never writes a
module past its cutover into `generated/`; it can still show what the
transpiler writes for one, into another folder.

**With the front end cut over** (since Resolve's cutover), no front-end
module is generated. `generated/` holds the layers past it that the
transpiler writes: kava's middle, U1 to U3; `port/entry_points.txt`
names their entries, gate 4
writes them again byte for byte, and `dune test` holds the transpiler's
rules (test/test_transpiler.ml builds its trees by hand, so it needs no
Roc source). The port/ tables are not kept in step with hand changes to
the cut-over layers. The next layer's transpile is a lane of its own that
starts by teaching the transpiler the hand-shaped layers below it (new
port/cut_over_shapes.txt kinds for Ast's reshaping, names.txt brought
up to date), then turns gate 4 back on for what it generates. For kava's
middle this is superseded: U1 to U3 were transpiled so, but the middle is
now written by hand, types first (docs/MIDDLE.md, docs/MIDDLE_TYPES.md).
The VM's V1 to V5 were transpiled next and cut over in two phases
(docs/VM.md, lane 7): first moved whole from generated/ to vm/ with their
bodies unchanged, still reading the Roc-shaped tree through `port`; then
moved onto the hand Ast step by step, each step held by the VM's
compares, until vm/ no longer depended on `port`.

## The transpiler is a one-time tool

It exists to port this one compiler, so its rules may be as specific to
this compiler's shape as helps: it builds a vocabulary of its own (the
parser's `Parsed` value-and-state, its state threading, its printers'
named arguments) beside generic rules such as loops into folds. Each layer
also gets a shape census: every record and union shape side by side, with
markers where a shape is declared twice, matches another's field types
under different names, or is a known record's fields laid out loose, and
where a function only repacks one into another.
## The transpiler's scaffolding, parked as a unit

**Done on 2026-12-14 (the middle-5-6 lane):** the list below was deleted
in one commit, with front_end/kava_tokens.ml, Lexer.token_kind_is_eq and
Ast_lines' exports for the generated printer, which served it alone. The
transpiler and its output are in git history from there; gates.shale's
gate 4 and gate 2's names fixtures, module order and can lines went with
it, and docs/GATES.md with them.

When the transpiler is parked, every one of these goes with it, so
nothing it alone uses is left behind:

- `transpiler/` (the tool, its README, `fixtures/`, and `checks/`:
  check_names, fault_order and name_fixtures);
- `port/` (its tables), `roc_shaped/` (the bridge copied into the `port`
  library) and `generated/` (its output, the `port` library);
- the tests: test/test_transpiler.ml and test/test_emitted_names.ml,
  and their stanzas in test/dune (test/test_roc_shaped.ml tests the
  bridge, and goes with roc_shaped/);
- the scripts: transpile.shale, transpiled_trees.shale,
  name_fixtures.shale, probe_kava.shale, similarity.shale, suspects.shale,
  and the libraries module_order.shale (with test_module_order.shale),
  module_files.shale and scratch_flags.shale;
- oracles/roc/PortTypes.roc, the app gate 4 types the transpiled modules
  through (the other printers there write oracles);
- in gates.shale: gate 2's names fixtures, module order and can check
  lines, and gate 4.

## Improving the code after the cutover

The suspicion markers are where improvement starts. A marker is a question
for a reader, not a verdict, and the answer may be to keep the code as it
is.

- **A layer is improved only after the next layer is transpiled.** The
  next layer is the reality check on the one below it (the parser on the
  lexer, the resolver on the parser), so improving a layer waits until the
  layer above it translates and matches its oracles.

  **Waived for Resolve and Ast, by the owner's choice:** they are improved
  by hand before the next Roc layer is transpiled, so the top layers are
  firm before any backend work; there is no hurry, and thoroughness comes
  first. The next layer's transpile meets the hand-shaped Ast instead (the
  cutover section above).
- **Report on the markers themselves.** Every improvement lane's report
  says which markers were noise (fired where nothing was wrong), which
  misled (a suggestion that was wrong or unsafe, such as making an oracle's
  printed label into a tag), and what a marker should have said but didn't.
  That feedback tunes the transpiler's markers for the next layer.

  **Marker feedback so far** (the parser layer's rewrite; ideas, not built):
  - *Missing: a union tag never built.* Parser's `assigning_error` had an
    `Unsupported` tag that no code built, only matched; its anonymous-union
    marker named the type but not the dead tag. A marker for a tag that
    appears in patterns alone would have found it (OCaml's warning 37 did,
    once parser.mli hid the type).
  - *append-in-loop overstates the cost:* `Rlist.append` is O(log n), so a
    list grown in a loop was a style question, not a quadratic one.
  - *Misled: two markers on one name.* record-as-named-arguments suggested
    `operand_spelled ~at ~operand`, and bare-preposition-name said `at`
    should go; the field was a parser state, not a position, so neither
    name fit (it is `~start` now). A suggested label should come from the
    field's type, not its Roc name.
  - *Missing: an option in disguise.* postfix's anonymous union `No_step |
    Stepped of step` was named by place; it was `step option`. A two-tag
    union with one payload should be marked as an option.
  - *Missing: a counter used as a flag.* dec-as-int was right about
    switch's default counter but not that only `> 0` was ever asked; it is
    a bool now.
  - *Noise: long-function on data.* Ast.global_names_of was long only
    because of two list literals.
  - *Right, every time:* return-exception (all 16 became Fault or plain
    results), the anonymous-record marker that saw jump's `{ label, after }`
    as Parsed under other names, and the keyword renames (`object_`,
    `method_`).

  **Marker and census feedback from Resolve and Ast** (the resolve-cutover
  and ast-reshape branches; ideas, not built):
  - *Right, but at the symptom:* default-on-missing and checked-u64-sub on
    slot's index arithmetic. The cause was a list used as a stack by index
    (the builtins at 0, frames counted down); the fix was a list of frames,
    innermost first, which removed all four markers at once. *Missing:* a
    marker for a list read by computed index from its end.
  - *Noise:* long-function on Resolve's statement and expression, which are
    one match with a case per constructor. A dispatcher shouldn't fire it.
  - *Right:* the keyword renames (`object_` → `receiver`, `class_` →
    `class_expression`, `fun_` → `function_definition`, by the parser's
    precedent) and the bare preposition (`at` → `position`).
  - *Misled:* the census's FunctionDefinition finding matched Parser's
    `parameters` by field names (`names`, `binding`), but the definition's
    `names` are all its locals; the real pair was its parameters' names and
    binding. A loose-fields finding should match types and meaning, not
    names alone.
  - *Missing:* the census never saw `Item of pattern * default`, the same
    pair as Parameter, because it compares records only. Tag payloads
    should join the compare.
  - *Missing, again:* eight two-tag unions with one payload (Init,
    Default, Rest, Updater, Finalizer, Handler, CatchBinding, Label) were
    options, and Capture a bool. The parser layer's feedback asked for this
    marker; Ast had eight.

- **A long function may be a workhorse.** A dispatcher, an interpreter's
  core or a hot loop that does real work can stay long; the reason is
  written beside it in a comment.
- **Never scatter.** Splitting a function into small helpers that do almost
  no computation, to make a function shorter, makes the code worse. A
  helper is extracted only when it does real work or is the one home of a
  rule.
- **Split along an axis of difficulty.** When a function is hard because
  it does two hard things at once, separate them. The usual shape is
  decide-then-emit: first make every decision as plain data, then emit from
  the decisions alone, so each half can be read, tested and reused on its
  own. An optimization's core is one algorithm in one module, never rules
  spread across sites.

## Passes from the hand cleanup

The hand cleanup of every layer is the transpiler's feedback: what it did
again and again, a pass may do for the next layer, so its output comes out
nearer hand quality. Each pass is one algorithmic piece, one module and one
entry, decided once per run, with translate.ml only consulting the
decision (as `String_builders.decide`).

**Proving a pass on real code.** Nothing is generated now, so two scripts
regenerate the parser layer and Resolve into scratch:

- `scripts/transpiled_trees.shale` transpiles them (Ast included: the
  generated Ast, not the hand one), builds them as a scratch dune library
  beside the hand lexer, and holds them to the resolved-tree oracles
  (1363 today). A pass must leave every one matching.
  *A stopgap:* the hand lexer was reshaped as plain OCaml (b0e1244: token
  lists, not Rlists), so the build takes front_end/lexer.ml as of
  `b0e1244^`, while the transpile step still checks the hand types
  against the current front_end/lexer.ml (and port/cut_over_shapes.txt
  names its records). Two lexers in one run: a disagreement is a build
  error, never a silent pass, but the harness no longer tests the lexer
  that ships, and a later lexer change can fail it for lexer reasons. The
  fix is one lexer: the transpiler learns the plain-OCaml lexer's API, or
  the build and the check read the same pinned copy.
- `scripts/similarity.shale` compares that output with front_end/'s hand
  versions: an idiom fingerprint per module (Early_return, `let*`,
  evaluated_N lets, refs, U64, Rlist, derived equalities, markers, ...),
  generated against hand, and a line diff after port/names.txt's renames.
  A pass moves its own row toward the hand column.

**The passes built:**
- `transpiler/totality.ml`, `Totality.decide`: which functions can never
  raise, so `may_fail` no longer counts a call to one, and fewer operands
  are bound to `evaluated_N` lets to keep Roc's order of evaluation.
  evaluated_N lets 179 to 109 (parser 58 to 12, class_desugaring 32 to
  19, parser_basics 13 to 2); 1264 of 1264. Resolve's 64 stay: its calls
  are builtin method calls (`.map`, `.append`), never counted total yet.
  The oracles can't prove this pass sound (a plant that made `+` never
  raise still matched 1264): its unit tests do. Then the builtins that
  never raise (`total_builtins`, listed in docs/builtins.md): 109 to 87.
  Resolve's 64 stay for a real reason: `frame` counts with a checked `+`
  and `slot` crashes on a broken invariant, and nearly every function
  reaches one of them.

- `transpiler/named_arguments.ml`, `Named_arguments.decide`: a record
  parameter that every caller fills with a literal of exactly its fields,
  in a function only ever called (no entry point, no cut-over module),
  becomes labelled arguments; its callers pass `~label:value`, operands in
  source order. 24 record-as-named-arguments markers answered; labels 31
  to 735 (hand 756); lines 4060 to 4030.

- `transpiler/options.ml`, `Options.decide` (pass 3, the pass-options
  branch): an anonymous union of two tags, one with a single payload and
  one bare, in a module the run translates, whose tags are never built or
  matched with a record literal and whose payload type `option` can follow,
  becomes `payload option` (an alias under its old name); its tags are
  `Some` and `None`. An untyped tag that an option and another union share
  is refused (Option_tag_ambiguous); a union the run compares with `==`
  stays plain (equality.ml derives by constructors): main.ml decides twice,
  the second time with the compared types, as for the string builders. Six unions in the
  harness (Parser's assigning_error, loop_statement_bound_unbound,
  jump_after_label_label, jump_allowed_refused, postfix_no_step_stepped;
  ClassDesugaring's class_body_constructor); `Some|None` 5 to 42 (hand
  197), every other row unchanged; 1365 of 1365.
  **No printer rule** (dropped on the owner's call, after the review): a
  rule that no printer holds a value of an option guarded nothing, since
  the printer prints its own string literals, never a constructor's name;
  the transpiler has no Inspect (`dbg` and `Inspect.to_str` would be an
  unbound module). **Inspect support must bring that rule back.** Without
  it Ast's case_test, finalizer and catch_binding are options too (nine
  in all); `Some|None` 42 to 71 (ast_lines 0 to 6, resolve 0 to 14,
  parser 35 to 42, class_desugaring 7 to 9), every other row unchanged.

  Then two more steps (the pass-options-2 branch). *The dead-tag step*
  (`transpiler/dead_tags.ml`, `Dead_tags.remove`, its own module, run in
  main.ml before anything reads the declarations): a tag no reached code
  builds leaves its union, the checked types and every match arm that
  needs it, when every union holding it is anonymous and translated, no
  entry point's annotation reaches it, its union keeps a tag and becomes
  no other's twin, every pattern naming it is a whole arm that goes, and
  no arm that stays has a catch-all that may stand for it (OCaml refuses
  an unused match case); else it stays, with why. In
  the harness Parser's `Unsupported` goes. *The Try rule* (in
  `Options.decide`): a Try whose error is one bare tag is `ok option`, Ok
  x Some x and Err Tag None, in types, expressions and patterns alike; a
  `?`, a method, an operator, a builtin or a cut-over module's function
  reading it, Ok or Err passed as a function, an Err built from a value,
  or an Err arm binding the error keeps it a result (none in the harness).
  The decision is per tag name for the whole run, so a function's declared
  type and every use agree. ParserBasics.unsupported_word, ScopeLayout.repeated_name and
  Parser.assignment_operator (Assigning) are options now, as by hand:
  `Ok|Error` 440 to 397, `Some|None` 71 to 109, lines 4033 to 4032;
  1365 of 1365.

- `transpiler/faults.ml`, `Faults.decide` (pass 4, the pass-faults
  branch). The design below refines the approved one ("Next, approved by
  the owner") in three places, none a change of aim:
  - *Per function, not per module.* A module's fault type is the error
    type most of its Try functions share. A function **raises** (its OCaml
    gives the Ok type, its Err is `raise (Fault e)`) when it is annotated
    with a Try of that type, is no entry point or fragment, and every use
    of it in the run is in a *host* of its own module (a function with a
    Try of the same type), outside lambdas, as `f(...)?` or as a value the
    host returns unchanged (a result position, or a `return`'s value).
    Anything else (read as a value, called from another module, matched,
    `??`, bound to a name, inside a lambda) keeps the callee a result, as
    the hand ParserBasics stays one.
  - *Catchers, not wrappers at every entry.* A host that calls a raising
    function but doesn't raise itself (an entry point, a function another
    module calls, one whose result is inspected) is written in the raising
    form and wrapped, `match <body> with v -> Ok v | exception Fault e ->
    Error e`: the hand's `unresolved_program`. A Fault never leaves the
    module, since a raising function is called only by hosts of its module.
  - *`?` on a result that stays one* is its value or its Err raised: an
    `or_fault` the module declares beside its exception, as by hand (the
    support library can't hold it, the exception being the module's).
  The raising form evaluates each `?` in place, as the exception form
  does, so the order rule is Totality's operand binding (every operand
  holding a `?` counts as raising): no `let*` hoisting. A `return` of an
  `Err` raises with no handler; any other `return` outside a result
  position takes `Early_return` of the Ok type. Baseline before the pass
  (similarity.shale): Ok|Error 397/41, let* 122/2, Early_return 112/0,
  lines 4032/2609.
  **Built.** In the harness, Parser alone raises: 46 raising functions, 10
  catching (Parser.program_of, parameter_list, and the eight binary levels
  that binary_level takes as values), 31 results kept, each with why
  (main.exe's `fault` lines; transpiled_trees.shale prints the count).
  Every ParserBasics, ClassDesugaring and ScopeLayout function stays a
  result, as by hand: Parser calls them. After: Ok|Error 123 (parser 324 to
  50), let* 2, Early_return 18, lines 3856; loop_N 21 to 36 and refs 65 to
  56 (the raising form's whiles go through the result position's loop
  functions); 1365 of 1365, names checked 0 mismatches.
  **The order proof.** Unit tests (test/test_transpiler.ml): two operands
  `f(a)?` and `f(b)?`, f raising and total by Totality, are bound left
  first; one beside a plain operand binds nothing. The output check
  (after the review; transpiler/checks/fault_order.ml, run with the names check on
  every transpile and on the fixtures): no OCaml construct of unspecified
  order holds two parts that may raise Fault, read from the typed trees
  alone (the harness: 2655 constructs, 57 functions raising Fault, 0
  unordered); its fixtures faults_two_operands_clean and _caught, and a
  Totality `?` rule planted away fails the harness through the clean one.
  It replaced main.exe's `Faults.unbound_raise_sites`, which saw only `?`
  operands of six shapes and asked Totality itself. Lost tail calls: a
  catching host's body sits under its handler and a result position's
  `or_fault (g x)` is no tail call; in the harness neither recurses on
  itself (the catching binary levels add a fixed eight frames per
  expression nesting, which already recursed), so no input grows the stack
  beyond a constant factor. The corpus: all 130 fault oracles (18 the lexer's) pass through
  the raising Parser.unresolved_program_of and are caught at the catching
  program_of, so every fault input exercises the raising form; no corpus
  operand holds a `?` of a total raising function, so the oracles alone
  would not catch a broken order rule (the plant above matched 1365).
  **One home for the result position** (the passes-finish branch). The
  rule lived in three walks (`returned_calls`, translate.ml's
  `tail`/`tail_block`, and `calls_in_tail_position`/`always_returns`).
  Now `Faults.result_step` and `Faults.block_step` name which parts of an
  expression or block are in the result position, and nothing else does:
  `tail` and `tail_block` write what they name, and
  `Faults.result_positions` collects what they name (for `returned_calls`,
  `takes_early_return` and the tail-recursion refusal). The raising-form
  decisions moved to faults.ml too: `takes_early_return` (was the probe's
  Return_without_handler), `is_err_tag` (the Err-return short cut) and
  `result_value` (Ok, Err, a raising call, the loop's next round, or
  `or_fault`); the fragment rule is `host_refusal`'s alone. Generated
  .ml and .names byte-identical. The unit tests pin the agreement: a
  collector that skips a step, or a writer that wraps a raising call, fails
  one.

## Generalized local lambdas (the middle-u12 branch, 2026-12-11)

**The problem.** Roc generalizes a lambda bound to a name (`is_bound =
|met| met.role == Bound`): its checked type, and the type of every node in
its body, has open records (`{ role: [Bound, ..c], .. }`), open unions and
constrained variables. No OCaml type is any of those, so the translation of
each such node was refused (about 27 of the U1+U2 probe's 48).

**The design: one pass, `generalized_lambdas.ml`, one entry
(`Generalized_lambdas.retype`),** run by main.ml once a module after the
types are named and before anything translates. It writes closed types
into the module's checked types, so translate.ml has no rule of its own and
reads only what it always read.

1. *Which lambdas:* a `Let` binding a plain name to a lambda whose checked
   type at the binder is generalized. A block's lambdas are taken last
   first, so a lambda read inside a later one (`is_result = |met|
   is_inside(met) and ...`) gets its instance from the later one's typed
   body.
2. *The instance:* every read of the name in the statements after it has
   one closed function type of the lambda's arity. Refused
   (`Refusal.Generalized_lambda`, at the lambda, nothing rewritten): no
   read, two instances, an instance still generalized, or the name bound
   again in the block.
3. *The body,* from the parameters' instance types, by a few rules, each a
   fact of Roc's typing: a field of a declared record (or a closed record
   type) is its declared type; a tag takes the other operand's type in
   `==`, `!=` and the orderings, else the type its place expects (a
   branch's, the lambda's result, a record field's, a tag payload's); a
   record update is its base's type; a match's patterns are the
   scrutinee's, their payloads the union's payload types; `and`, `or` and
   `!` are Bool; a call's arguments are its callee's parameters, and a
   call of another generalized lambda with typed arguments is that lambda's
   instance.
4. *What can't be proven is left:* a node no rule types (a method call on
   a generalized receiver, a number of a constrained type) keeps its
   checked type, and translate.ml refuses it where it is, as before. A node
   whose checked type is already closed is never changed.

5. *Open values of an annotated definition*, a rule of its own in
   `annotated_unions.ml` (`Annotated_unions.close`, run by main.ml after
   `retype`) (`name = match ... { ... =>
   Named(word); _ => Patterned }` in `parameter_list`, whose checked type
   Roc left open though its annotation names List(KavaChecks.Parameter)):
   an open union with exactly the tags and payloads of one union the
   definition's annotation reaches (`unions_reached`) is that union
   (`closed`), and a node is rewritten only when that closes it whole.
   Fewer tags, or another payload, stays open and is refused as before.

Tested in test/test_transpiler.ml beside near misses (reads at two
instances; a lambda never read; an open union with fewer tags; one with a
payload the union lacks). Plants: the field rule removed fails the first
test; closing every union, open or not, fails "near miss: an open union
with fewer tags stays open". The cold review's plants (each fails its
test): node_type's keep-already-closed guard, the Call fallback, the
last-first order, close's `inside` filter and unions_reached's walk into
the declared types it names.

**One home for typing a bound lambda's parameters.** translate.ml's
`lambda_parameter_types` also typed a bound lambda's parameter from its
calls and list-method uses. That is this rule's case (a bound lambda is
generalized; the checker's instance at its reads types it), so that half
is gone: the parser layer's generated .ml and .names are byte-identical
without it, and the U1+U2 probe stays at 27. Its other half, an inline
lambda passed to a list's method, is not generalized and stays there.

## Handoff: pass 3 done (the pass-options-2 branch, 2026-12-11)

**Pass 3 now does three things**, decided once a run and consulted by
translate.ml:
- `Dead_tags.remove` (dead_tags.ml): the tags no code builds leave their
  unions, arms and checked types (Parser's `Unsupported` in the harness).
  main.exe prints `dead tag:` and `unbuilt tag kept: <tag>: <why>`.
- `Options.decide` (options.ml): an anonymous two-tag union, one payload
  and one bare, is `payload option` (nine in the harness); and a Try whose
  error is one bare tag is `ok option` (ParserBasics.unsupported_word,
  ScopeLayout.repeated_name, Parser.assignment_operator). main.exe prints
  `option:`, `option declined:`, `optional error:` and `optional error
  declined:`.
- Similarity after all of it: `Some|None` 109 (hand 197), `Ok|Error` 397
  (hand 41); 1365 of 1365.

**Known limits, all loud (a build error or a kept tag, never a silent
change):** a `?` anywhere on a Try of a tag declines that tag for the
whole run; the copy-in's restore is keyed by `out=` as spelled and by
`scratch=`; a declared union nothing reads after the Try rule
(`assigning_error`, `unsupported_word_error`, `repeated_name_error`) is
still written. Inspect support must bring back the printer rule (above).

**Next:** pass 4 (faults.ml) in its own lane: the next item below (done on pass-faults: "The passes built"). Then
`=` for derived equality, the rename report as one report, and native
ints.

## Handoff: the transpiler passes, after pass 2

**Done** (branch transpiler-lessons): the harness (scripts/transpiled_trees.shale),
scripts/similarity.shale, pass 1 (totality, with the builtins' allow-list and
the cold review's fixes) and pass 2 (named arguments). Every pass: one module,
one entry, decided once in main.ml, consulted by translate.ml; unit tests
beside near misses are the proof for evaluation order and faults, the
harness (1264 of 1264) that nothing else broke, similarity.shale's rows the
measure.

**Next, approved by the owner:**
- *Pass 3, options.ml.* First the tags no code of the run builds (a scan of
  tag builds against tag patterns over the reached code; their match arms
  go). Then a module-local or anonymous union of two tags, one with a single
  payload and one bare, becomes `payload option`, and a Try whose error is
  one bare tag becomes an option (Checked_type.is_optional_result already
  does this for local Results: build on it). Not Ast's own named unions
  (the reshape made them options by hand already), not a printed type.
- *Pass 4, faults.ml.* A module whose reached functions return Try with
  one error type, and whose every Err only propagates (`?`, or a match arm
  that returns it unchanged), raises `Fault of E` where the Err is made and
  catches it at its entry points and wherever another module calls in.
  A caller that recovers from an Err keeps the result form for that
  callee. The tests: a `?` chain beside a recovering caller.
- *`=` for derived equality* (owner's decision 2): emit `=` where equality.ml
  would derive `<type>_is_eq`, except for a type with a hand-written is_eq,
  or one that holds a function or an Rbuilder. Fits in equality.ml's one
  entry.
- *The rename report* (owner's decision 3): bare-preposition-name and
  keyword-rename leave the code as markers and go to one report, each item
  with ONE recommended name from its role and type (a Lexer.source_position
  is `position`, a Parser_basics.state the parse `state`, an Ast.expression
  receiver `receiver`). The naming doctrine: names must not lie (role and
  type; a bool-sounding name is a bool; one name, one meaning; explicit
  units; honest verbs; no prepositions, negatives or keyword_ underscores).
  The stale names.txt key `jump_after_label_label` is fixed there.
- *Native ints* (decision 4), additions on counts and indices only, would
  also let Resolve's `frame` become total and clear most of its 64 lets.
  **Built** (the passes-finish branch): `transpiler/counts.ml`,
  `Counts.decide`, once a run; translate.ml writes and totality.ml reads
  its `Counts.native`. A counter is a `var` that starts at an integer
  literal of at most 2^31 and is only ever assigned itself plus 1; its
  `$x + 1` of U64 or I64 is OCaml's `+` (exact: reaching 2^62 takes about
  4.6e18 steps) and total. Record fields decline (code the run doesn't
  see can build a record). In the harness: NumberText.leading_zero_count
  `$i`, ParserBasics.label_number `$at`, Resolve.frame `$at`, Resolve.slot
  `$hops`; declined: ParserBasics.matching_close's `$i` (starts at a
  field) and `$depth` (also decremented), and Parser.switch_statement's
  `$defaults` (a Dec: only U64 and I64 are native, `decide` reads each
  `+`'s type in its own module). Every native `+` is keyed by (module,
  node id): ids number one module's nodes (flat_tree.ml). The other
  tables keyed by node id are per definition (Faults' uses, Options'
  callees, translate.ml's definition state, Totality's operand lists) or
  already keyed by module (String_builders); Provenance's table is keyed
  by its own sentinel numbers and written per module. `U64.` 48 to 44;
  Resolve's 64 lets stay, since `frame` subtracts (a subtraction is no
  addition, and below 0 it must crash as Roc does). The number-divergence
  report counts front_end/ only, so it is unchanged (13 sites).

## Handoff: the parser layer, step 6 onward (2026-12-10)

**Done.** The parser layer is cut over (milestone 5 above). By hand so far:
the printer, ParserBasics, ScopeLayout, NumberText and ClassDesugaring;
review fixes on top. Equality in hand-owned code is OCaml's `=` (it agrees
with the derived equalities here, floats included). Gates green; tokens,
trees and resolved trees 1264 of 1264. Held counts at handoff: markers 91 in
front_end/ (parser 81, ast 8, lexer 2) and 15 in generated/resolve.ml;
census 2 findings (Ast's loose fields, deferred until Resolve cuts over);
number report 51 call sites.

**Done since** (the parser-rewrite branch, merged at d4d7947, and
parser-polish after it).
- *Faults:* one exception, `Fault of Lexer.fault`, raised inside Parser
  where a parse fails and caught only in `Parser.unresolved_program`,
  which still returns a result. parser.ml's header states the rule, and
  parser.mli exports that function alone. The modules the parser calls
  (ParserBasics, ScopeLayout, ClassDesugaring) return their faults as
  results, which `or_fault` raises (62 sites at the merge).
- *Step 6, Parser itself,* in three slices: statements; then every other
  function of parser.ml (expressions, patterns, functions and classes);
  then ParserBasics and ClassDesugaring giving results of `(value, state)`
  pairs, so `Parser_basics.parsed` and the slices' `bridged` are gone. No
  Early_return, `let*` plumbing, refs or `loop_N` is left in parser.ml;
  lists are built with reversed accumulators or folds.
- *Renames:* jump_label_label → label_name; loop_statement_bound_unbound →
  loop_binding; jump_allowed_refused → jump_verdict;
  unary_no_operator_operator_prefixed → unary_prefix; level_item →
  operator_spelling; class_body_constructor → constructor_kind; `at` →
  `position` and `before` → `functions_before`; `object_` → `receiver`
  and `method_` → `method_name` in ClassDesugaring. Two lapsed because the
  types became options: assigning_error (its `Unsupported` tag was never
  built, so assignment_operator gives an `option`) and
  postfix_no_step_stepped (it was `Ast.step option`).
- *Step 7, Ast's anonymous unions:* test_placement, case_test, handler,
  finalizer and catch_binding, each with its port/names.txt line. Such a
  rename needs that line in the same commit, or the transpile run stops:
  main.ml refuses a named type that front_end/ no longer declares, in a
  cut-over module a generated one imports, directly or through another
  (Cut_over_shapes.checked_modules). Parser's own types are free, since
  Resolve imports no Parser.
- *Step 8, the sweep:* no markers left in front_end/ (15 in
  generated/resolve.ml); their feedback is in "Marker feedback so far"
  above. Held counts: census 2; number report 40.
- *parser-polish:* 21 more refusals tested beside near misses; the local
  label and `for`-head types became options (`string option`,
  `Ast.binding option`) and jump_verdict went; check_power_operand;
  `program` reads with statements_until. The printer renames in
  ast_lines.ml: `lines` → `printer`, `lines_with_*` → `print_*` (and in
  port/names.txt), `~under` → `~parent` (and in the format comment),
  `lines.count` → `printer.last_node`, `at` → `position`, `object_` →
  `receiver`, `class_` → `class_expression`.

**Resolve's cutover** (the resolve-cutover branch).
- *Cutover:* `git mv` of generated/resolve.ml to front_end/; Parser.program_of
  and AstLines.resolved_lines_of back in parser.ml and ast_lines.ml;
  driver/program.ml and the generated `port` library gone;
  port/entry_points.txt empty; scripts/suspects.shale reads front_end/ too.
- *Resolve by hand:* scopes is `{ frames; builtin_names }`, the frames a
  list, innermost first, so slot walks them with a hops count: no index
  arithmetic, no invariant crashes, native ints. Resolve is pure and total
  (it raises nothing), so the evaluated_N lets went and Parser's Fault rule
  needed no loosening. resolve.mli exports `program`. Renamed on
  ast-reshape (below).
- *Tests:* Resolve's slots in test/test_compiler.ml, the canvas's globals
  among them, which no oracle holds.
- Held counts: markers 0 (Resolve's 15 answered: 8 keyword renames held
  for the owner, 2 default-on-missing and 2 checked-u64-sub gone with the
  index arithmetic, 2 long-function kept as dispatchers with a comment, 1
  bare preposition held); census 2 (Ast's, next); number report 36.

## Handoff: Ast reshaped (the ast-reshape branch)

**Done.** In order, each its own commit, every resolved tree byte-identical
at each:
- *Oracles retired* (docs/GATES.md, gate 3, has the policy): the token and
  unresolved-tree oracles, their drivers, token_lines.ml and
  unresolved_lines_of; 22 token checks in test/test_compiler.ml first
  hold what only the token oracle held. The printer's TokenLines helpers
  live in ast_lines.ml; an Unresolved slot is no longer printable.
- *defaulted_pattern:* one `{ pattern; default }` for a parameter, an array
  item and an object pattern's property.
- *parameters:* a function's parameter names and binding as one record.
- *Lists:* every Ast sequence, and the parser's own (class names, classes,
  enclosures, methods, statics, supers), is an OCaml list; Rlist stays
  only for the lexer's tokens, which ParserBasics.start makes an array
  (superseded on the cleanup branch: the lexer gives a list).
- *Options:* the eight two-tag unions above are options and Capture is a
  bool (`captures`); the printer keeps the format's tag names.
- *Fields without prefixes:* `block.statements`, `for_loop.body` and the
  rest. Records share field names, so front_end/dune turns warning 30 off.
- *Resolve's renames:* function_definition, receiver, class_expression,
  position, globals, block; pattern_default and pattern_rest were inlined
  as Option.map instead, being no work once Ast had options.
- reports/shape_census.txt is gone: both its findings are done.

**Held counts at the ast-reshape merge:** markers 0; census retired;
number report 36; gates.shale about 2 s; compiler checks 190. Superseded
by the gates-harden counts below.

**What's next, not started:** the lexer (still the transpiler's shape:
U8 comparisons, refs, Rlist scans); the printer's field bindings, which
keep the old prefixed names as locals; Ast's `Rstr.t`, which is `string`.

**Traps met.**
- OCaml evaluates function arguments and both sides of `@` right to left:
  when a translation's reads have effects (refusals, counters), bind them
  with `let` first.
- A record literal of a type from another module needs its type named
  (`({ parser = ...; value = ... } : _ Parser_basics.parsed)`), or the
  field is unbound.
- With warning 40 off, an unqualified constructor compiles by type-directed
  disambiguation even when the transpiler lost track of its owner: read
  generated diffs for dropped `Ast.` qualifiers.
- Rbuilder forbids polymorphic compare (it raises); `=` is fine on the
  parser's own types.
- The printer's text is held byte for byte by the tree oracles, so a
  printer change needs no test of its own; the parser's refusals and
  positions do (test/test_compiler.ml, each beside an accepted near miss).
- Shell steps are Shale: a heredoc may not contain its tag twice; a glob
  over the whole checkout runs out of steps (_build), so list files with
  `git ls-files`; Shale's regexes have no lazy repetition.
- Mechanical renames by regex: `Rlist\.t` also matched `Rlist.to_array`;
  a field at a line's end (`statements =` then a newline) escaped a rule
  that wanted `= `. Build after each pass and grep for the old names.
- Fields shared by records of one recursive type raise warning 30 (off in
  front_end/dune); the printer binds each to a distinct local name.

## Handoff: the gates hardened (the gates-harden branch)

**Done.** Gate 3 gained an oracle digest over oracles/front_end/inputs and
oracles/front_end/extra, the token invariants (an oracle-free check of every
input's tokens, punctuator splitting included), the cut fuzz, a time
bound on the compare, and stricter counts (matched == total == MANIFEST's
inputs > 0, files, no orphans). Every fault text kava can be given has an
oracle beside a near miss (oracles/front_end/extra). Freshness watches Kava.roc,
roc-version and the corpus. docs/GATES.md has each check and its plant.

**Held counts:** markers 0; number report 42 (other raise 6 new);
gates.shale about 4 s (gate 3 about 3 s, the cut fuzz 2 s of it); 1363
inputs, 2726 oracle files; fault texts 111 declared, 108 in an oracle, 2
test only (unreachable through kava), 1 never; compiler checks 191.

## Cleanup lane (the cleanup branch): the reviews' items, triaged

The front end (lexer, parser, class desugaring, Resolve, printer) cleaned
for cold readers, outputs byte-identical. Sources: the code-quality review
at 7607984 (CQ), the ast-reshape review at 0cbd27c (AR). Each checked
against the code at 05153a0 first.

| item | verdict |
|---|---|
| CQ1 lexer shaped like generated code | will do: chars, one match, let rec loops |
| CQ2 Class_desugaring half parser; class types in Parser_basics | will do: the token-reading half moves to Parser, the class types to Class_desugaring |
| CQ3 desugared names built in 5 places | will do: one constructor and one predicate each, in Class_desugaring |
| CQ4 print_node returns no id | will do |
| CQ5 no .mli for six modules; ast_lines.mli's unused `header` | will do |
| CQ6 token.opens only means something on template pieces | will do: in the template kinds' payload |
| CQ7 this_uses / super_calls counters used as flags | will do: bools |
| CQ8 `class_names` means two things | will do: the class-and-ancestors list is `lineage` |
| CQ9 Scope_layout holds Parser-only helpers | will do: moved to Parser |
| CQ10 class_desugaring.ml's header claims every class refusal | will do with CQ2 |
| CQ11 Result folds walk on after an error; the layout triple | will do: a record and a stop at the first fault |
| CQ12 Roc wrappers (Rstr.t, Rlist in the lexer, linear class lookups) | will do; Number_text's checked I64 won't: GATES.md chose it and the number report counts it (the owner's call) |
| CQ13 lookahead rescans brackets, O(n·depth) | will do: a bracket-match table built once |
| CQ14 names with prepositions and negatives | done; the exported entry points held for the owner were renamed on owner-renames, the owner's defaults (tokens, unresolved_program, resolved_program, program_lines, resolved_lines, number_text) |
| CQ15 Crash.crash for internal invariants | will do: invalid_arg with the function's name |
| CQ16 Parser.program_of calls Resolve | will do: a Front_end module composes them |
| CQ17 "" for no name | will do: a function's name is a string option |
| AR1 census compare and transpile's census | already fixed (gates-harden) |
| AR2 ast_lines.mli exports lines_of, which raises on an unresolved tree | done on cleanup-2: Resolve.resolved_program, private, is all lines_of takes |
| AR3 stale docs | will do the ones still stale |
| AR4 coverage gaps, %g numbers | already fixed (gates-harden) |
| AR5 quadratic fold in switch_statement | will do: List.concat_map |
| AR6 function_definition.names, two-tag unions, `if … then true` | done: `locals`, the label alias and `||` on cleanup; the two-tag unions (test, case_test, scoping) as options on cleanup-2 |
| gates-harden review 8, 9, 15, 17 | not attempted (low value; only if they fall out) |

## Handoff: the cleanup branch (2026-12-10)

**Done** (one commit each, gates green and trees byte-identical after
every one): invariants raise invalid_arg (CQ15); switch's statements in
linear time (AR5); Scope_layout's parser helpers moved to Parser (CQ9); a
function's name is an option, class bodies keep each method's name
(CQ17); class_code's counters are bools (CQ7); Class_desugaring is the
one home of the desugared names (CQ3); a bracket-match table built once
(CQ13); Front_end composes parse and Resolve (CQ16); print_node gives the
node's number (CQ4); the lexer as plain OCaml, tokens as a list (CQ1,
part of CQ12); renames (CQ8, CQ14, AR6's `locals`); the unary prefix as an
option and a `label` alias; scripts/name_lint.shale, run in gate 2.

**Not done:** CQ2/CQ10 (Class_desugaring's token-reading half to Parser),
CQ5 (.mli files), CQ6 (token.opens into the template payload), CQ11
(Result folds that walk on; the layout triple), the rest of CQ12 (linear
class lookups), AR2 (a resolved-tree type), AR3's stale docs, AR6's
two-tag unions (test, case_test, scoping as options).

**Held counts:** the number report moved 42 -> 13 sites (past 63 bits
32 -> 7, other raise 6 -> 2): the lexer's U64.plus and Rlist calls became
native ints and lists. Inputs 1363, tokens 154564, warnings-off lists
unchanged. The name lint: 821 bindings, 6 names held for the owner.
Compiler checks 191 -> 195.

## Handoff: the cleanup-2 branch (2026-12-10)

**Done** (one commit each, gates green and resolved trees byte-identical
after every one): docs and comments (the cleanup review's findings 8 and
11, AR3's stale lines) and `_by` in the name lint, which renamed
close_followed_by to close_precedes; Result walks that stop at the first
fault, the layout a record (CQ11); class lookups by set and map (the rest
of CQ12); a function declaration's name as its own field, so
Ast.declared_name and its invalid_arg are gone; Resolve.resolved_program,
private, the only tree the printer takes (AR2); a for loop's test, a
case's test and a scope as options (AR6); .mli files for Lexer,
Number_text, Scope_layout and Class_desugaring (CQ5, part); renames
Outside_class -> Outside_members and construct_name -> constructor_name.

**Not done:** CQ2/CQ10 (Class_desugaring's token-reading half to Parser:
class_parent, method_key, super_method, this_expression, member_read and
class_refused read the parser's state; moving the class types out of
Parser_basics as well would make a cycle through Parser_basics'
refusal_text, which Class_desugaring's Accessors and Generators texts
call); CQ6 (token.opens into the template kinds' payload); parser_basics.mli
and ast.mli (CQ5's rest: Parser opens Parser_basics and uses nearly all of
it, and Ast is types an .mli would only repeat).

**Held counts:** inputs 1363, tokens 154564, number report 13 sites,
warnings-off lists unchanged, 6 names held for the owner. The name lint's
count moved 821 -> 824: it counts every line-start `let` and `and`,
locals included, so reshapes move it (is_class_name and
parsed_class_named added; declared_name gone; the function declaration's
own parse function; bindings folded into Option.map). The lint now asks
for 20M steps: it spent 4.7M of the 5M default.

## Handoff: the cleanup-3 branch (2026-12-10)

**Done** (one commit each, gates green and resolved trees byte-identical
after every one): the docs' overlong lines, F64.from_str's coverage line
and the AR6 row (the cleanup-2 review's findings 8 to 10);
Property_refusal, the one home of the refusal texts object literals and
classes share; CQ2/CQ10, Class_desugaring builds and reads no parser
state (class_parent, method_key, this_expression, super_method and
member_read are Parser's, raising Fault; the class types are
Class_desugaring's; constructor_refusal gives an option); a function
declaration's name stored once (`'name function_shape`: a declaration's
is `string`, an expression's `string option`); Parser.function_name, the
one home of the `function*` and name checks, and function_rest's
positional state as its cursor; a class name parsed twice is an
invalid_arg invariant, not a silent replace; parser_basics.mli (CQ5's
rest; ast.mli declined: it would repeat the types and hide nothing);
renames Outside_members -> Outside_class_members and layout.lexical ->
lexical_names.

**Not done:** CQ6 (token.opens into the template kinds' payload). It
changes Lexer.token, the one hand type the transpiler's generated parser
reads (port/cut_over_shapes.txt maps Lexer.Token onto it), so it waits
until the transpiler lane says how its harness meets the hand Lexer.

**Done after the first report** (on the coordinator's ask): the
fault-text inventory, broken unseen since b0e1244 (bisected), fixed and
made a gate line of gate 3 (scripts/fault_texts.shale: 113 declared, 110
in an oracle, 2 test only, 1 never), with a coverage report stop failing
`gates.shale coverage=1`; and Scope_layout.block_scope renamed
statements_scope (the review's finding 7: it scopes a switch's cases
too).

**After the review** (cleanup-3-review.md): the fault-text gate gives
each oracle line to the one most specific declared text that matches it
whole (a tie fails), so its counts are true: the "110 in an oracle"
above had counted name_here's "expected .*, found .*" by other sites'
lines. name_here's reachable "expected" text has an oracle now
(now test_programs/front-end-extra/parser-name-to-declare-missing.js, beside its near miss),
so the counts are again 113 declared, 110 in an oracle, 2 test only, 1
never, each now owned.

**History notes.** dcea36d is headed "Rename only" but also wrote
the handoff's paragraph about the fault-text gate (its message says so);
that paragraph belongs with b9c63d9. Left as it is, not rewritten.
After the review: the fault makers found by behaviour (finding 2),
Property_refusal's header (4), print_function's name read from the
shape (5), refuse_class -> class_refusal_here (6) and the doc nits (7),
one commit each. Held for the owner: Property_refusal's module name,
which says less than it holds (a `function*` is no property); default
Shared_refusal.

**Held counts:** inputs 1363 -> 1365 and oracle files 2726 -> 2730 (the
two extra inputs; 117 extra), tokens 154564 -> 154575 (theirs), cuts
2008 -> 2010, number report 13 sites,
warnings-off lists unchanged, 6 names held for the owner. Compiler checks
195 -> 203 (function_name's). The name lint 824 -> 830: it counts every
line-start `let` and `and`, type lines included (property_refusal.ml's
refusal_text; Parser's refuse_class, class_parent, method_key,
this_expression, super_method, member_read and function_name in, with
their locals; class_refused and the old copies out; Ast's
`and declared_function`; super_member).

## Handoff: the cleanup-4 branch (2026-12-11)

**Done** (one commit each, gates green and resolved trees byte-identical
after every one): the name lint skips comments, through
scripts/ocaml_comments.shale, the comment stripper it now shares with
the fault-text gate; the fault-text gate reads a literal on the line
after its call and a `^` joining one from the next line, and no longer
takes a call that goes on to its next line for a fault maker; CQ6, the
template `${` place moved from every token into Template_head's and
Template_middle's payload (`(text, substitution_place)`), and a whole's or a
tail's closing place, which nothing read, dropped.

**A stated limit, not closed:** the fault-text gate reads a fragment a
function joins into its text (name_here's and after_part's `what`,
after_part's `close`, expression_list's ~what) as `.*`. Reading each
call's fragment would make each such text one per call site, each
needing an oracle, which is a refresh.

**The harness:** scripts/transpiled_trees.shale, 1365 of 1365 after CQ6
with no port/cut_over_shapes.txt rule: it builds against the lexer
pinned at b0e1244^, so the token type change never reaches it.

**Renames:** Lexer.with_opening_token -> with_placed_token;
Parser.template_rest's ~opens -> ~substitution_place; the token check's
template rule takes ~substitution_place (an option) for ~closes; the
lexer's place is `piece_end` (a whole's or tail's backquote too).

**Held counts:** inputs 1365, tokens 154575, fault texts 113/110/2/1,
number report 13 sites, all unchanged. The name lint 829 -> 824 (five
comment lines starting with `and` no longer counted) -> 825 (Lexer's
`let substitution`).

## Handoff: the owner-renames branch (2026-12-11)

**Done** (rename only, gates green and resolved trees byte-identical
after every commit): the seven names held for the owner, renamed to the
defaults the owner approved.

| old | new |
|---|---|
| Lexer.tokens_of | Lexer.tokens |
| Parser.unresolved_program_of | Parser.unresolved_program |
| Front_end.program_of | Front_end.resolved_program |
| Ast_lines.lines_of | Ast_lines.program_lines |
| Ast_lines.resolved_lines_of | Ast_lines.resolved_lines |
| Number_text.text_for | Number_text.number_text |
| Property_refusal (property_refusal.ml, .mli) | Shared_refusal (shared_refusal.ml, .mli) |

Roc-side names stay the Roc's wherever a doc or comment names the Roc
(Parser.program_of, AstLines.lines_of, NumberText.text_for), and so do
the harness's ENTRIES and transpiler/fixtures/token_lines.ml, which
builds against the lexer pinned at b0e1244^. Past handoffs keep
Property_refusal as history.

**The transpiler:** port/names.txt gains one line,
`AstLines.resolved_lines_of resolved_lines`, so the generated ast_lines.ml
that scripts/transpiled_trees.shale builds names its entry as the hand one
does, and checks/compare_resolved_trees.ml, which the harness copies,
builds against it. That binding's name is the one change to the
generated output; the harness gives 1365 of 1365.

**Held counts:** the name lint 825 bindings, unchanged (renames only);
held for the owner 6 -> 0, and its line now says "none held for the
owner". Inputs 1365, tokens 154575, fault texts 113/110/2/1, number
report 13 sites, all unchanged.
## Handoff: the VM's V1 and V2 (the vm-v1v2 branch, 2026-12-11)

**Done**, each rule with tests beside a near miss (docs/VM.md, lane 2;
the second merge's owner rule got its near miss in the review's
follow-up, below):
- Roc's `=>` (an effectful function) reads as `->` (checked_type.ml); a
  name may end in `!`.
- Division: `/` (`F64.div_by`) and `//` (`U64.div_trunc_by`, crashing on
  0); Bool's `==` is Stdlib's `Bool.equal`; I32 (roc_builtins/i32.ml) and U32's bit
  operations; Try's methods (roc_builtins/rtry.ml, `map_err`); the builtins V1 and
  V2 call (docs/builtins.md's V1+V2 section).
- Patterns: integer literals, `as` (bound to the whole pattern, Roc's
  Can's binding), alternatives of list patterns, and a nested list pattern
  that binds nothing (a generated binder and a guard).
- A tag built from a record update of its payload (`{ walk with ... }`).
- Unions in a tag's payload inside a field's union are named
  `<union>_<tag>` (Anonymous_types).
- transpiler/payload_records.ml: a tag's record payload that code holds
  whole is a record type of its own (OCaml refuses an escaping inline
  record).
- A second duplicate-union merge after the local records, only with a
  local union on either side and an owner the module sees.
- Visibility: each module's environment holds only the declared types,
  unions and record aliases of the modules it sees (itself and its
  imports, through others), and the local records' known shapes too; one
  run of kava's middle and the VM needed it (twin shapes in unrelated
  modules: `[Unsupported(Str)]`, `[After, Before, Same]`, `{ callee,
  arguments, at }`).
- The review's follow-up: the visibility rule has one home,
  `Imports.seen_by` (transpiler/imports.ml), used by main.ml's local
  records and environments, the second merge's owners
  (`owners_seen_only`) and payload_records.ml, which now resolves a
  union by its shape among the modules its user sees. A module whose
  imports reach a module outside the run, naming a twin of a type it
  can't see, stops the run saying which module's imports weren't followed
  (`Imports.twins_past_the_run`). `List.sum` adds with the item type's own
  plus from its zero (`Rlist.sum ~plus ~zero`; translate.ml's
  summed_items), so an I64 sum is signed and a U8 sum crashes past 255; an
  item type with no plus in the library (I32, Dec) is refused
  (`No_item_sum`). A negative integer pattern of an unsigned type is
  refused (Roc's checker never passes one).
- record_alias follows an alias of a record (`Program : Ast.Block`); of two
  own aliases of one field-name set, the one whose types agree.
- port/names.txt: Heap's `Error` tag is `Plain_error`;
  `NumberText.text_for` is `number_text`; `List.find_first_index`'s
  NotFound is `No_match`.

**Known limits.** `Rlist.keep_oks` takes an option-returning function,
since a lambda's local Try of one bare tag is written as an option; a
lambda with another error type would not build (loud). Equality of the
compared types still writes OCaml's `=` where Equality.decide_structural
proves it (decision 2, above), the new unions included; Bool alone moved
to `Bool.equal`.
