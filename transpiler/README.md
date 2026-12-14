# The transpiler

A one-time tool (docs/PLAN.md): it translates the kava compiler's Roc to
OCaml, layer by layer, until each layer's oracles match and the layer moves
to `front_end/`, where it is owned by hand. It is an OCaml library and an
executable, `main.exe`; `scripts/transpile.shale` runs it.

## A run, in order

`scripts/transpile.shale modules=A,B,... out=<folder>` (no `modules`: the
modules `generated/` holds):

1. **The tools.** roc-types once, on `kava/roc/Kava.roc` (the app that
   reaches the layers' modules); roc-ast once, on every module of the run
   (each from `js/roc` or `kava/roc`), into one flat file. Both must name the pinned Roc.
2. **One `main.exe` run for the whole layer**, given the run's flat file,
   the types, the cut-over modules (front_end/'s, from their first lines:
   context, never written) and the targets. It:
   1. reads the flat tree (`flat_tree.ml`) and the checked types
      (`checked_types.ml`, each type parsed once by `checked_type.ml`);
      a type port/cut_over_shapes.txt names as a cut-over type is that
      type from here on, written and checked (`cut_over_shapes.ml`);
   2. reads every module into Roc's shapes (`reader.ml` → `syntax.ml`):
      the `Name :: [].{ ... }` block and any file-level definitions and
      types after it, each unqualified read of one qualified by the
      module (a pattern binding such a name is refused); an import of a
      package's module (`import js.Lexer`) is that module (`Lexer`);
   3. finds what the entry points reach (`reachability.ml`, entries in
      `port/entry_points.txt`); nothing else is translated;
   4. merges duplicate unions, module by module in the run's order
      (`duplicate_unions.ml`): a module's declared union with the same
      tags and payload types as one an earlier module declares or named is
      that earlier type, its declaration dropped and its uses renamed,
      written and checked; each prints `merged union: A is B`. Then it
      names the anonymous types once for the run, in the run's order,
      the cut-over modules' too (so a cut-over module's anonymous union,
      such as Ast's `Matches | Otherwise`, keeps its owner in generated code)
      (`anonymous_types.ml`, `local_records.ml`): a shape the run already
      declares or named is that type (`Equality.union_owner`), two such is
      refused; a module sees only its own types and its imports'
      (`Equality.visible_to`), so ownership follows the import order and
      never makes a dependency cycle;
   5. collects, once, the derived equalities the targets need
      (`equality.ml`): each lives in the module that declares its type,
      equality.ml holding only the cut-over modules';
   6. translates each target (`translate.ml`), emits it (`emit.ml`),
      prints its refusal and module reports, and writes it only with no
      refusal (the run exits 1 if any target is refused).

`gates.shale` gate 4 runs a fresh transpile into scratch and requires
`generated/` byte for byte, while any module is generated: kava's middle
unit U1+U2 now (docs/MIDDLE.md). The front end's layers are cut over;
`scripts/transpiled_trees.shale` still transpiles them on demand.

## The modules

| Module | Its job |
|---|---|
| `span.ml`, `tool_output.ml` | positions; the tools' shared line format |
| `flat_tree.ml` | roc-ast's flat tree, as it is |
| `checked_type.ml`, `checked_types.ml` | roc-types' types, parsed; the join by span |
| `syntax.ml` | Roc's shapes: the spine every later step reads |
| `reader.ml` | flat tree → syntax; `Unread_*` and a refusal for anything else |
| `names.ml` | Roc names → OCaml names; port/names.txt |
| `cut_over_shapes.ml` | where a cut-over layer's OCaml shapes differ from its Roc's; port/cut_over_shapes.txt |
| `refusal.ml` | refusal kinds (a variant), the report |
| `reachability.ml` | entry points, the cross-module graph |
| `duplicate_unions.ml` | a declared union of an earlier module's union's shape (same tags, same payload types) is that union, in the run's order (the owner's rule, 2026-12-11) |
| `anonymous_types.ml` | anonymous records and unions, named by place |
| `generalized_lambdas.ml` | a lambda bound to a name, which Roc generalizes: its body's checked types closed from its reads' one instance (docs/PLAN.md, "Generalized local lambdas") |
| `loops.ml` | `while` as a tail-recursive local function: analysis and rewrite |
| `named_arguments.ml` | the record parameters that are labelled arguments, decided once for the run |
| `totality.ml` | which functions never raise, decided once for the run; whether an operand may raise |
| `faults.ml` | pass 4: which functions raise their module's Fault (raising), which catch it (catching), decided once for the run |
| `string_builders.ml` | the string-builder rule: which Str fields are `Rbuilder`s, decided once for the run |
| `translate.ml` | the rules: expressions, statements, patterns, types, definitions |
| `equality.ml` | derived equality for compared types |
| `emit.ml` | a module's text: types grouped by recursion, definitions callees first |
| `module_report.ml` | counts, the call graph and its components |
| `main.ml` | a run's wiring |

## Where the rules live (translate.ml)

- **Names**: `bound_name`, `function_name`, `field_name`, `constructor`
  (keyed names.txt lines first: `Module.function`, `Module.Type:field`,
  `Module.Type:Tag`, `Type:$var`, `Module.function:$var`).
- **Records**: `record_alias` (own, imported, generic, by shape; a shape
  two types share is settled by the function's annotation), pairs
  (`port/pairs.txt`), a cut-over record's grouped fields (the `Field_access`
  and `Record` cases, `position_text`).
- **`var`**: `var_modes` (shadowing, the `for` fold, `while` loops via
  `loops.ml`, else a `ref`).
- **OCaml names**: `name_resolution`, asked once by `definition`, walks
  Roc's scopes and gives each read its Roc binding (`roc_reads`,
  `var_versions`, `vars_at_loops`), which the emitted names are labelled
  with (provenance.ml); transpiler/checks/check_names.exe, run by
  scripts/transpile.shale on every transpile and by
  scripts/name_fixtures.shale on the fixtures (gate 2), holds OCaml's
  resolution to them (docs/PLAN.md, "Checking the emitted OCaml"). The
  walk itself refuses only Var_shadows_var.
- **`?` and `return`**: `tail`, `tail_block`, `hoist` (the result
  position: `let*`, a `return` as the value, an if with the rest as its
  else, a value lifted to a Try); `Early_return` only where a trial of the
  result position fails (a `return` in a loop it can't carry). Which parts
  are in the result position is one rule, `Faults.result_step` and
  `Faults.block_step`: `tail` and `tail_block` write what they name, and
  `Faults.result_positions` collects the same positions for faults.ml's
  decisions and the tail-recursion refusal. (`tail` is also reused, outside
  the raising form, for a hoisted `?` operand and a lifted let's value;
  those are not result positions, and the collector walks neither.) A function faults.ml puts in
  the raising form takes none of the rest: `result_position_value` writes
  a result position as `Faults.result_value` decides (Ok is its value, Err
  a raise of Fault, a raising call or a loop's next round itself), a
  raising function's `?` is its call and any other's `or_fault`,
  `fault_return` a `return` (an Err, `Faults.is_err_tag`, raises; anything else
  outside a result position takes `Early_return` of the Ok type, which
  `Faults.takes_early_return` decides), `hoist` lifts nothing, and
  `definition` wraps a catching host and `fault_preamble` (emit.ml)
  declares the exception and `or_fault`.
- **Order of evaluation**: every rule lives in totality.ml, one question
  each, and translate.ml only emits the answer: which operands
  `in_source_order` binds to lets left to right (`Totality.operand_binding_flags`),
  which items a tuple `==` binds (`Totality.tuple_item_binding_flags`), and
  whether `hoist` may lift the `?`s into `let*`s (`Totality.hoistable_tries`),
  all from the run's total functions (`Totality.decide`, called from main.ml).
- **Equality**: library types, nominal is_eq (names.txt), `=` on a plain
  Try (`is_plain_try`: a whole number, Str or Bool ok, bare error tags),
  derived (`derived_equality` → equality.ml).
- **Library calls with a shape of their own**: `sublist`'s record is
  labels; `contains` and `starts_with` take the item's equality;
  `sort_with` is told the comparator's union's Before and Same
  (`~before ~same`), since each module names `[Before, Same, After]` for
  itself; a builtin's result, matched directly or through a name bound to
  it (`let_values`), is the library's result, never an option.
- **Constructors two unions of a module share** (`Typed`): a built tag is
  ascribed its union's type (`ascribed`).
- **A var spelled as a plain binding** of its definition is primed
  (`definition_var_renames`), unless names.txt names it.
- **Dec**: a whole-number Dec is an int (`dec-as-int`); its
  `minus_saturated` and `plus_saturated` are I64's checked steps
  (`dec_methods`), any other Dec method is refused.
- **Markers**: `marker`; weights in `port/suspicion.txt`.
- **String builders**: decided in `string_builders.ml` by its one entry,
  `String_builders.decide` (called from main.ml, first without the run's
  compared types, then with them); translate.ml only consults the decision,
  in the `Record` and `Field_access` cases and `type_declaration`.

## String builders

Roc appends in place to a Str it holds uniquely; OCaml's `^` copies, so a
Str grown a line at a time is quadratic. One rule answers it: a Str record
field whose every write is a seed or an append to its own value
(`Str.concat(own, s)`, `own.concat(s)`, `"${own}..."`), and whose every
other read is final (in a definition that never appends to it, that no
definition inside the build calls, and not in a loop while it builds),
becomes an
`Rbuilder.t` (docs/builtins.md). A field something appends or prepends to
that misses the shape stays a Str, with a `string-builder-declined` marker
saying why: a prepend, a read mid-build or not final, its value used
another way, a field name any other record shape of the run has (declared,
nested, or written in an annotation), a compared type (directly or through
another's field), a pair or a cut-over shape. Today one field is a builder, AstLines' `Lines.out`.

Fields only, for now: a Str `var` grown in a loop is the same shape, but no
module translated so far has one. Add the `var` form when a real customer
appears (the reader's layer may bring one), beside its tests in
test/test_transpiler.ml.

## The port/ files

| File | What it holds |
|---|---|
| `entry_points.txt` | the layers' entry points (scripts/probe_kava.shale and scripts/transpiled_trees.shale add theirs to a scratch copy) |
| `names.txt` | every rename, reviewed by hand |
| `pairs.txt` | record shapes that are OCaml pairs |
| `cut_over_shapes.txt` | a declared type that is a cut-over one (`Ast.Where is Lexer.TokenPlace`); Roc fields a cut-over record holds in one (`Lexer.Token:line,column position Lexer.TokenPlace`); a cut-over module's anonymous union its hand OCaml made an option (`Ast.handler is option`) |
| `printers.txt` | the oracle printers (their strings are output) |
| `suspicion.txt` | each marker kind's weight |
| `fragments.txt` | hand-written OCaml for a Roc function (none now) |

## Adding a rule

1. Find the refusal kind in a run's report; its "needs" says what's missing.
2. Add the rule where its construct is translated (above), following a
   settled decision (docs/PLAN.md); a new design choice goes to Steve.
3. A new refusal is a new `Refusal.kind` with its text and its need.
4. Test it in `test/test_transpiler.ml` beside a near miss.
5. `dune test`; regenerate (`shale scripts/transpile.shale`); gates.shale.
6. Keep this page current.
