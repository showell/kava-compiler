# The front end: one grammar for kava

Decided (Steve 12-25, q356): kava's text is read by one grammar, the front
end's, into kava's tree, and each annotation is a typed field of the node
it describes. The work starts after q341. ARCHITECTURE.md holds the layer
rule this serves; LANGUAGE.md holds the syntax itself.

## What it replaces

Today the middle reads the text twice:

| Pass | What it reads | What it gives |
|---|---|---|
| The reader (`Kava_reader` and the `Reader_*` modules, `Type_aliases`) | kava's tokens, with kava's grammar: types, cost claims, holds, contracts, ghost code and expects | `Reader_facts.t`, lists of facts keyed by token index or byte offset, the text and its tokens, and the spans of kava-only syntax |
| The front end, called from the middle (`Ownership.parse_blanked`) | the text with that kava-only syntax blanked out: a JavaScript program | a JavaScript tree, which `One_effect.kava_tree` turns into kava's |

The middle's modules then join the two by position. This allows three
illegal states. The two grammars can drift apart, and only running both
finds it. An annotation is a list entry looked up by offset, not a field of
its node. The text and its tokens travel past the front end, so any later
layer can reach back to characters.

## The target

- **The front end** is one function from the text to kava's tree. Each
  annotation is a field of its node: a declaration's type, a function's
  cost claim and contract, a parameter's hold, and ghost code marked on
  its node. An expect is a statement.
- **The middle** takes that tree alone, with no text, no tokens and no
  `Reader_facts`. Anything it reads from the source today (a trap's
  message, a refusal's place) comes from the tree.
- **What goes:** the reader and its grammar, the blanking, `strip_cuts`,
  `Ownership.parse_blanked`, and the conversion from a JavaScript tree to
  kava's.

Moving the reader into the front end unchanged was the alternative. It
would meet the layer rule at the boundary while keeping both grammars, so
it is not the target.

## The order

1. q341 removed JavaScript from the compiler (done 12-25).
2. The design of the tree's annotations across the whole language, below (decided 12-25).
3. The build, one family at a time, in the order below, until `Reader_facts` is empty and goes.

## The tree's annotations

Decided (Steve 12-25, agreeing to each lean of q356's design note, reviewed twice by cold agents): the three principles below, and "For #4 your instinct is good to refuse": `own let a = 1, b = 2` is refused, its fix one `own let` for each name, since the owned declaration's type holds one name.

### Three principles

1. **The front end holds syntax as it is written, and the middle gives it meaning.** `Type_syntax` split (12-25, step 3): `Written_type`, in the front end, is the tree of written types (below) and the one grammar of them, with the refusals of syntax; `Written_shapes`, in the middle, maps that tree to `Kava_types.shape`. Each refusal stays where the grammar met it. `Type_aliases` keeps the alias rules, which are meaning, and reads tokens only to find aliases ahead of time, so once aliases are items of the tree, it needs none.
2. **One tree.** The parser gives `'w = js`, and `One_effect.kava_tree` gives `'w = kava`. The `'w` parameter marks the step before and after that pass, not a language. The annotations are fields of the shared `source_*` types, so both steps carry them, and a program written in plain JavaScript (the VM's corpus, until q339) parses with each field empty.
3. **Each annotation carries its own position,** so a refusal's place comes from the tree. A message that quotes the source quotes the tree's own spelling of it.

### The written type

`Written_type.t` is `{ hold : Own_type | Lent_type option; form; position }`, and its form is `Builtin of builtin`, `Named of name`, `Array_of` or `Record of field list`; a written `Map<...>` or `Set<...>` is refused by name until its column (`front-end-extra/parser-map-type.js`). The hold is a field, so holds can't nest (`own T`, `lent T`, also inside, as in an array's items). An alias's body is `Plain of t`, or `Variants of variant list`, whose literal tags can stand only there.

### The fields, node by node

| Node | Gains |
|---|---|
| the program | a list of top-level items: a statement, `Expect of expression`, `Type_alias of { name; body }` or `Size_generator of { name; definition }`. These three are refused anywhere else today, so the type makes nesting them unwritable |
| a statement | `Ghost of statement`, for `ghost let`, `ghost <statement>` and `ghost { }` |
| a declaration | each declarator's `written : Written_type.t option`, for a pattern too, which `enforced_only` refuses. `own let` and `own const` are a statement of their own, `Declare_owned of { binding; name; position; written; value }`, with one name (question 4) |
| a value after `=` | wherever the reader takes `own x` after `=`, the value is `Plain_value of expression` or `Handed_value of expression`: a declarator's initializer, a plain assignment's value (not `+=`), a destructuring assignment's value, an owned declaration's value, and a parameter's or a pattern's default. A handed value holds its name's own expression node, so a pass keyed by an expression's identity meets one node; the parser makes it from a name alone (Steve 12-25, asked whether to keep a name-only type and rewrite it once before the lowering facts: "agree" with the node) |
| a function's parameters | a list, each `Named of { name; position; hold : Own \| Lent \| Inout option; written; default }`, `Destructured of { pattern; owned : bool; written; default }` (a pattern takes `own` alone) or `Rest of { binding : Named or Destructured, without a default }`. It replaces `names` and `binding`; the flat list of names, and whether the parameters are plain, derive from it |
| a function (`source_function_shape`) | `result : Unsaid \| Void_said \| Typed_said of Written_type.t` (the `own` in `: own T` is the written type's `hold`), `cost : claim option`, and `contract : { word : Requires \| Ensures; condition : expression; position } list`, in the order written; the parser reads both on a declaration alone, where a contract is proved |
| a call's arguments | their own type, no longer `element`: `Single`, `Spread`, `Own of { name; position }`, `Inout of { name; position }` or `Lent of { place : expression; position }`. An array literal keeps `element`, so `[own x]` is unwritable, and so are `own f()` and a held spread |
| a loop | `for`, `for-of` and a test-first `while` carry `clauses : { cost : claim option; invariants : { condition : expression; position } list }`, a loop taking one `cost` as a function does; a do-while carries none (`Test_first of clauses \| Test_after`). A claim's size is read in the scope around the loop, an invariant in the loop's own. A `for-of` binding gains `written` |

A claim is `{ over : Constant | Over of { sized_class; size : expression }; position }`. The size is an expression, as the reader parses it now, so the middle's `Claim_sizes` reads a tree, not text. Clause and claim expressions are clausal by where they stand: no mark is needed.

**What then derives from the tree, and goes:** `uses` (a handed use is a `Held` element or a `Handed` value), `constants`, `loops`, `bodies`, `loop_bodies`, `sites`, `declared_functions`, `typed_names`, `typed_parameters`, `signatures`, `expects` and `drafted` (`enforced_only` walks the fields). So do `strip_cuts` with the blanking, and the text and tokens. The front end's output record is the tree and the counts `Resolve` gives now.

**What the types forbid:** an annotation without its node, `lent` or `inout` on a pattern, a held array item or spread, `own` of anything but a name, `inout T` as a type, an expect or an alias inside a block, function clauses on a loop, two grammars that drift, and a later layer reaching back to characters. **What stays the middle's to refuse,** as meaning, not syntax: a hold or an `own` declaration in ghost code or a clause, an invariant on a loop whose body is no block. One meaning rule sits in the parser for now: a clause (an invariant, a `requires`, an `ensures`) can't hold a function, since the VM's text cuts the clause and its tree would number the functions after it apart from the parser's.

### The order of the build

Each step is one family, and each is gated. The parser reads the family from the text as written, every pass between the parser and the middle carries its fields (`One_effect`, `Resolve`, `Ast_places`, `Ast_lines`), the reader stops blanking and collecting it, and the middle reads the field in place of `Reader_facts`:

1. expects, as top-level items;
2. the parameter list reshaped, with no new syntax: a refactor through every reader of `names` and `binding` (31 files, the backends among them), so the families after it have a parameter to sit on;
3. written types everywhere, with `own` and `lent` inside them and owned results, aliases, and signatures derived;
4. holds: parameters, call arguments, `own` declarations and `Handed` values;
5. claims and clauses;
6. ghosts and size generators;
7. the reader, the blanking, `Reader_facts`, and the tokens past the front end go.

The reader reads types until step 6, since it still reads ghost regions, size generators, claims and contracts, but it reads them with the front end's grammar (`Written_type`, called on its tokens), so there is one grammar of types throughout. What lives side by side from step 3 to step 6 is two ways to find the aliases: the tree's alias items, and `Type_aliases`' scan of the tokens. That is the overlap of the transition, and step 7 ends it. The overlap is scaffolding, listed in q356 with what removes it.

### Known unknowns

- **The parser decides what the reader decided with token lookahead** (settled in step 3): an arrow's typed result is read when the closing `)` is followed by `:`, a type the grammar takes, and `=>`, as the reader's `is_arrow` reads it. Plain JavaScript's `c ? (a) : b => e` is then read as a typed arrow and refused for want of its `:` (`test_programs/front-end-extra/arrow-typed-in-consequent.js`): never misread, since the typed reading always needs one `:` more than JavaScript's. No program writes it.
- **Trap messages, the expect split's quoted line (`Reader_expects.joined_line`) and some refusals quote token spellings.** Spelled from the tree, a few oracles' bytes may move, each move deliberate.
- **The VM's JavaScript corpus runs through a grammar with contextual words** (`own`, `ghost`, `expect`, `size`, `type`, `cost`, `invariant`, `requires`, `ensures`), each a word only where an annotation can stand.
- **Refusal places,** for a refusal that moves from the reader's step to the parser's.

