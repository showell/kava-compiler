# The band: between the middle and the backends

The band is the layer between the middle's `Kava_program.read` and the backends. It decides once what every backend needs and hands it down as one tree, the counted tree (`lowering_facts/counted_tree.mli`), built by one function, `Band.of_read`, from the middle's `Kava_program.read`. This page holds the band's design: its principles, its class algebra, its order of work, and gradual typing's design in it. How x86 reads the tree is in [X86.md](X86.md); the layers around it are in [ARCHITECTURE.md](ARCHITECTURE.md). Owed work, including where column 0 stands, is queue item q283.

Claims carry LANGUAGE.md's status tags (its "How to read this document"). A claim with no tag here is Decided; Built claims name their module.

## The principles

**I1. The tree is the only thing a backend reads.** Every fact a backend needs is a field on its node, or the tree's shape. Lookups by key (a binding, a source position, a node's key) leave the backends. **[Status: Built for x86 (column 0); wasm still walks the typed tree until q282]** x86 reads no fact by key: every fact it uses is on its node, and it keys its own tables by a local's number. The band's remaining lookups by key are its own, marked `(* debt q279: ... *)`.

**I2. One class algebra.** `Classes.t` (`lowering_facts/classes.ml`) is the lowered view of a `Kava_types.shape`, derived only by `Classes.of_shape`; a union is lowered as a record (`Union_facts`) on the way. An integer keeps its width, and a Map's or Set's key is its own type (text or an integer), so a key of any other class can't be written down. **[Status: Built]** for arrays' items, locals, parameters and results. `Value_kind` dissolves as wasm moves onto the tree.

**R. The builder is the one home of what the band accepts.** A form the band doesn't take yet is refused by the builder, with its reason; a backend refuses only a node it can't lower yet. Every refusal names its layer, `band` or `x86`, in `oracles/wasm/x86_verdicts.txt`, one line per program. **[Status: Built]**: the verdict file, functions' and locals' classes, and the builtins the band builds (`Counted_tree.builtin_built`); x86 refuses only what it can't lower, at the place the tree gives it.

**Tactics belong to the backends.** Steve (12-19): "each backend should be smart enough to do its own inlining... It's NOT code duplication if two backends do similar tasks but with different tactics." So where a choice is a tactic, the tree states the facts and each backend decides with its own budget:

- **inlining:** facts on each `func` (its size, measured on its source, whether it's recursive, which parameters its body assigns) and on each call (how many loops hold it, how each argument is given: a literal, a local's name, or anything else). Owning an allocation site and holding a proved loop are wasm's facts, joining when wasm reads the tree (q282). **[Status: Built]** for x86 (`Inline_decisions`, x86's budget over these facts; Steve, 12-19, on measuring size: "keep source measures"). wasm still calls the shared `Inlining` until q282;
- **if-conversion:** no field of its own: whether a side is safe and cheap to evaluate is read off the tree, from its forms (constants, scalar reads, scalar arithmetic and comparisons, no call, nothing to drop) and each operation's `trapped` check. **[Status: Built]** for x86 (`Walk.is_light_*`).

**Proofs live in the tree.** A loop span is a proof, not a tactic: it is a field on its loop, and each item read inside it names the span that proved it. A trap's check is a proof too: every node that can trap carries its `trapped`, the middle's trap with its message and its check (proved safe, written, kept, or a division's divisor tests), and a backend records what it did with it. **[Status: Built]** (`Counted_tree.trapped`, a loop's `span` and an access's `proved`); which loops a backend versions into a fast copy stays its own tactic.

**Type style.** A form type per class (`integer_form`, `text_form`, ...) with a shared `'form common` for reads, writes and calls, and no GADT: matches stay exhaustive and plain, and the dumps read like the type. Functions and locals are the tree's own records, `func` and `local`, with the tree's own ids, never an open pointer back to the middle's bindings. **[Status: Built]**

## Scope

The band's breadth is wasm's language. Closures, function values, classes (desugared high when they come), bigint and exceptions are postponed, each a column of its own when it comes.

## The order of work: layers first, then columns

The compiler is a grid. Its rows are layers (parsing, the middle, the band, the backends); its columns are the language's families. The band's types were designed for the whole breadth first; it is built a column at a time, each column using only earlier columns' types:

| column | family | brings in |
|---|---|---|
| 0 | what x86 compiles today | no language: every key lookup becomes a field |
| 1 | scalars complete | `Dynamic`'s class (below), conversions, number printing's edges |
| 2 | strings | string methods, each method's result class |
| 3 | arrays | array methods, owner frees (memory's first appearance beyond string counts) |
| 4 | records and unions | field layouts, frees of fields that own |
| 5 | Maps | key and value layouts, a missing key's trap |
| 6 | Sets | built on Maps first for correctness, optimized later; `Set` stays a class of its own so that change touches only the backends |
| 7 | sort with comparators | the comparator's body, inlined |

A builtin is no column: it joins its receiver's column, as one closed variant typed by `Builtin_table.signature`.

**The grid** (Steve, 12-25: "Let's formalize that grid to some degree. For each checkin, let's say explicitly which squares of the grid we are effecting."). This table is the grid's one home. Its rows are named as the first column spells them, and its columns are the families above:

| row | 0 | 1 | 2 | 3 | 4 | 5 | 6 | 7 |
|---|---|---|---|---|---|---|---|---|
| front-end | two | two | two | two | two | two | two | two |
| middle | ✓ | ✓ | ✓ | ✓ | records | ✓ | ✓ | ✓ |
| band | ✓ | ✓ | part | part | — | — | — | — |
| x86 | ✓ | ✓ | part | part | — | — | — | — |
| wasm | old | old | old | old | old | old | old | old |
| vm | js | js | js | js | js | js | js | js |

- **✓** built; **part** begun; **—** refused by name.
- **two:** read by two grammars, the parser and the middle's reader, until q356 makes them one (FRONT_END.md).
- **records:** records are checked; tagged unions are decided, not built (LANGUAGE.md section 3).
- **old:** wasm runs it from the typed tree, not the band, until q282.
- **js:** the VM runs the program as plain JavaScript, without kava's checks first (q339).

**Every commit names its squares** on a `Grid:` line, as `row/column`, with `row/*` for a whole row, comma-separated: `Grid: band/2, x86/2`. A commit that touches no square (tooling, docs, the queue) says `Grid: none` and why. A commit that changes a square's state updates its cell in this table. `scripts/commit_check.shale` refuses a commit without the line, or with a square this table doesn't name. It doesn't check that the squares named are the right ones: that part is the author's judgment.

Each column has two steps. **Build:** the tree takes the family, and its chosen dumps join `oracles/tree/`. **Fold:** x86 lowers it, and its verdict lines turn from refused to compiled. Once wasm moves onto the tree (q282), Fold is both backends' step.

**The process** (Steve, 12-25): "I do think a column-by-column approach should be the general process after we remove some of the most obvious debt. The idea would be to have a very simple subset of kava (like numbers, conditionals, loops, and functions) that runs on all three backends. And then progressively add back language functionality." So a backend takes the built columns and refuses the rest by name, wasm included (Steve, 12-25: "yes, let wasm refuse outside the built columns"): when wasm moves onto the tree, a program outside the built columns is refused there until its column lands, and no old route is kept alive to keep it running.

**Every commit is held to exact artifacts, never counts:** x86's runs, census and hot loop; the verdict file; the tree dumps, which move only as the message's `Expected:` lines say; and `scripts/commit_check.shale`, which fails a new refusal not explained under `Refused for now:` with its queue item. The dump language may be written directly as a backend's test input if a need comes.

## Gradual typing in the band

LANGUAGE.md section 3, "Targets", holds the language's rule: typing is per value, strictness is local, and code that writes no type runs correctly, more slowly, on every target. This section is how the band compiles that. All of it is Decided, built from column 1 on.

**Typing is per value, and one typing runs on every program** (Steve, 12-19: no program-wide switch). **[Status: Built]** The top level is loose code, as an untyped function's body is, in every program (Steve, 12-20: "yes, go with your lean on the top level"): strictness comes only from typed values and from functions with signatures (`kava/tests/refused/timers.kava` and its neighbours hold their refusals inside a typed function). A type that is inferred is static, as a written one is. A local that starts as an integer literal takes its type from its uses (Steve, 12-20: "inference from uses"): `let i = 0; ... xs[i]` makes `i` an i64, `let sum = 0; sum += 0.1` makes `sum` a number, and uses that disagree (an i64 and a number) are refused, as two types assigned to one variable are in every program. One whose every later write is a bitwise answer is an i32, since every such answer is one (Steve, 12-20: `let flags = 0; flags |= 4`); a bitwise read alone gives no i32, since `y = y * 2` read as `y | 0` would then trap where JavaScript computes on. LANGUAGE.md section 2.5 holds the rule. A local with no written type is typed by its known writes; a write of a dynamic value into it is a checked narrowing, not a widening: the value's tag is checked at the write and a mismatch traps with a type error, so one variable holds one type, proved where the types are seen and checked where they aren't (Steve, 12-20: "go with your lean for now. In fairness these edge cases probably come up infrequently in code we would actually write"; his objectives: "statically typed chunks of kava code should run fast, loosely typed chunks of otherwise sane kava code should run correctly"). A local whose writes are all dynamic is Dynamic. A written type still takes a dynamic value only by a named conversion.

**One class, `Dynamic`, for every value whose type isn't written or proved:** an untyped parameter (Steve, 12-19: a function's types come from its own code, never from its callers), and what is computed from a dynamic value (a local it initializes, an operator with a dynamic operand, a result that returns one). Dynamic comes only from a stated fact of the middle (`Known.Unknown` with its reason), never from a missing shape, which would hide a typing gap. Dynamic is held where a local's, parameter's or result's class is held, never inside `Classes.t`, so a container of dynamic values can't be written down before its column.

**The boundary stays where the middle puts it.** A dynamic value never fills a typed place. A typed value enters dynamic code only as a scalar, which never changes in place, by `Boxed`. A dynamic value becomes a scalar only inside an expression, by a named conversion: `To_number`, `To_int32`, `To_integer_or_infinity`, `To_string` or `To_boolean`, in the four scalar forms only. A conversion never traps.

**The forms.** `dynamic_form` has `Boxed`, `Undefined`, `Null`, the unary, binary and logical operators, compounds and steps on a `dynamic_place` (a local, a member or an index), member and index reads and stores, `Dynamic_method`, array and object literals, and `Type_of`. The scalar forms gain `Converted`; booleans gain `Dynamic_truth` and `Dynamics_compared`; templates gain `Of_dynamic`; and there's a `Dynamic_switch` and a `Dynamic_items` for `for-of`. Calls stay `Call`: an untyped parameter is a dynamic local of its `func`.

**The meaning is JavaScript's, sloppy mode,** as node looks at it once (LANGUAGE.md 2.19): `+` joining once either side is a string, `===` by content for strings and by identity for arrays and objects, truthiness, `undefined` for an out-of-range read, holes, node's `typeof` words and number printing, and JavaScript's order of an object's keys. Calls are not JavaScript's: a call passes exactly one argument for each parameter, as typed code does, and too few or too many is refused (Steve, 12-20: strict arity).

**The only failures are TypeErrors,** and each is a trap: reading or writing a member of `undefined` or `null`, calling what isn't a function (including a method the receiver lacks), and a `for-of` over what can't be iterated. A trap prints node's first line on stderr and exits 1. Every node that can raise one carries its `trapped`. `to_string` and `valueOf` are refused as a dynamic object's keys, so every conversion stays total.

**Operations are tables that grow with the columns.** A dynamic operator, `Dynamics_compared`, `Of_dynamic`, `Type_of` and `Dynamic_method` each dispatch on the value's tag, one table per operation in each backend's runtime, a row per tag. A method's row is written out for every argument count, as JavaScript handles it. Column 1 brings the class and the tags of numbers, booleans, strings, `undefined` and `null`; each later column adds its tag's rows in its own build commit. Until then the band refuses a dynamic value of that kind, or a method with no row, naming the column. No column is reopened.

**Encoding.** A dynamic value is one 64-bit word, NaN-boxed. NaN is canonicalized wherever a dynamic number is made, and the payload's width is each backend's choice. The tree says only `Dynamic`.

**Memory.** Every dynamic heap value is a shared, counted reference, as x86 counts strings; a drop checks the tag first. Cycles leak in dynamic mode (LANGUAGE.md, "Targets"). **[Status: Built]** on x86 for strings: every dynamic word is owned, so a read shares, a consumer drops what it reads, a write drops the old word, and a dynamic local or parameter keeps its word until its scope ends; a narrowing to a string hands its count to the typed side (`test_programs/x86/tests/dynamic-string-drops.kava`, run poisoned and, unpoisoned, at its stated 16 MB check heap, which one leaked count a trip passes).

**What it asks of the middle.** Two changes, both new facts and neither a changed one:

- **[Status: Built]** The middle types every program, and an untyped parameter is `Known.Unknown` with its reason.
- The middle states a `Type_error` trap at every dynamic site. It comes with the first column that has a site able to raise one; column 1's scalars have none.
- Coercions' refusals of an unknown operand narrow to where a typed place takes the result (LANGUAGE.md, "Targets").

`Node_kinds`' untyped branches go in column 1, since every site then has the middle's shape. The corpus's programs that write no type are then typed by inference.
