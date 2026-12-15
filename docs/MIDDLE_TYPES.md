# The types of the middle's output, `read`

This doc holds the design of what kava's middle gives a backend: the
OCaml types of `Kava_program.read`'s result, the front-end changes they
need, and the rules that decide each field. The middle is written by hand,
types first (docs/MIDDLE.md); this is the types. Of its code, F1, F2, F3,
F5, F6, F7 and F8 are written.

Every citation of a `.roc` file is at roc-js-interpreter 6f8c457c (under
`kava/roc/`, or `js/roc/`, `x86/roc/` and `wasm/roc/` where named); every
citation of kava-compiler's own files is at cf1d0c0.

The doc has two parts. **Part 1, the CORE**, holds the node keys, the
front-end changes, the refusal, the top-level `read` record, the rule for
which layer earns each field, and the typing walk's rule. Each CORE item is
marked **FROZEN** or **PROVISIONAL**. **Part 2, the layer detail**, is
provisional throughout: each U-layer's inner types, the trap texts and the
oracle bridge. Each is decided when its layer is written, against its
oracle.

Two principles govern every type. **Fix, don't adapt:** where the Roc's
shape is wrong, the OCaml fixes it, in the front end if the fault is there.
**Carry exactly what is earned:** each field is something an earlier layer
proved and a later layer reads, and both are named.

## The CORE decisions

| Item | Status | Decision |
|---|---|---|
| C1 keys | FROZEN | A written node's fact is keyed by its token's byte offset; an operation's by (operation, offset); a function's by its number; a parameter's by its name's written position. Desugared nodes are marked at the source and never keyed. There is no general node id; F7's binding ids stay inside the middle |
| C2 front-end changes | FROZEN, except F4 | F1, F2, F3, F5, F6, F7 and F8 are frozen. F4 is provisional, deferred to U7. F7 and F8 were added by the owner on 2026-12-14, for the hand U4 and U5 |
| C3 one parse | FROZEN | The compilers' tree is the rules' tree with the top-level `expect`s dropped and the program block's `captures` recomputed |
| C4 refusal | FROZEN | `{ rule; why; position }`. `rule` is in report order: `Parse` is the parse of the blanked text, and Arity comes last. `why` is byte for byte as today. A kava bug is an assertion |
| C5 `read` record | PROVISIONAL | `{ file; tree; typing; traps; ownership; output }` from `given`. Only the backends read it, and they are ported last |
| C6 earning rule | FROZEN | Each field names the layer that earns it and its reader. A field only kava's own modes read goes in `output`. `read` carries facts, not rendered text. Views are functions over `read` |
| C7 typing walk | FROZEN | Each expression is walked once, in source order. A wanted type known before the walk is passed down. Only a want learned from a sibling is settled afterwards. Tables are insert-only: a site the parent's context drops is never inserted |
| F1 origins | FROZEN; written (the middle-5-6 lane) | Every position is `Written` or `Desugared`, stamped where it is made; every parameter name has a position |
| F2 function numbers | FROZEN; written | A `next_number`, separate from the captures counter |
| F3 operator positions | FROZEN; written | On `Assign` and `Update` |
| F4 clause entry | PROVISIONAL | Deferred to U7, which alone needs it |
| F5 offsets | FROZEN; written (the middle-5-6 lane), with Lexer.spanned_tokens and Tokens' own start array dropped | `offset` on positions |
| F6 spans | FROZEN; written: the token's end, and the nodes' `Ast.span` (the middle-5-6 lane) | `end_offset` on `Lexer.token`; the trap-wrapping nodes take start and end offsets from their first and last tokens |
| F7 binding ids | FROZEN; written: front_end/binding.ml, Resolve's bases and slots, `Resolve.resolved_program.binding_count` (the middle-5-6 lane) | Resolve gives each local slot a `binding : Binding.t`, and each scope-opening node its `base`; a declaration's binding is `Binding.nth base index`. Ids are unique per program and below its count, with gaps where a scope lists a name twice. Internal to the middle (C1) |
| F8 class table | FROZEN; written: Class_desugaring.class_table (each `class_entry` also holds the maker's number), filled by the parser, carried as `Parser.parsed_program.classes` and `Resolve.resolved_program.classes`, held by Tree_invariants.check_classes | Class_desugaring hands on, beside the tree, each class by its keyword's Written offset: its name, parent, methods (name, function number, static), constructor's number and its declarators' Desugared positions. The middle never decodes a `#` name |

**Decided questions:**

| Question | Decision | Why |
|---|---|---|
| F6's whole-node offsets on the ten trap-wrapping nodes only? | Yes | No other node's end is read |
| Keep Arity's deferred report? | Yes | So the refusal texts match the oracle |
| `output` keeps the whole reader state until U9? | Yes | U9 is where its readers are written, so U9 narrows it |
| When do F5, F1 and F6's node offsets land? | Together with hand-written U1 to U3 (landed: the middle-5-6 lane) | The generated U1 to U3 built Lexer.source_position from a bare line and column, so a field filled there would have been invented. The hand U1 to U3 replaced them, and the transpiler, port/ and generated/ were deleted (f490236); no code builds a position but the front end's, and the VM's throw place is its own type (Run_status.throw_place) |
| What span does a node the class desugaring builds take (a `Call` or `Member` with no written text)? | The class keyword token's span | As F1 keeps the class keyword's line and column for its messages |

---

# Part 1: the CORE

## The front-end changes

```ocaml
(* F1 (FROZEN). Every position says where it comes from. The parser stamps
   Written. Class_desugaring stamps Desugared on every node and name it
   builds (`this`, `#arguments`, the maker, a default constructor, the
   methods table, `#construct` calls, `super.m` members;
   class_desugaring.ml:194-279), keeping the class keyword's line and
   column for messages. The parser stamps Desugared on the four nodes it
   makes with no text of their own: a named function expression's own name
   and its return, at `function`, and `super(...)`'s `this` and
   `#construct` callee, at `super`. Only Written positions are keys (C1). *)
type origin = Written | Desugared
(* Lexer.source_position = { line : int; column : int; offset : int; origin : origin } *)

(* F1 also gives every parameter name a position (today `names : Rstr.t
   list`, ast.ml:48): stamped where the parser reads a parameter, the
   arrow's single parameter included (parser.ml:440-441). *)
(* parameters = { names : parameter_name list; binding : parameter_binding }
   and parameter_name = { name : Rstr.t; position : Lexer.source_position } *)

(* F2 (FROZEN). A number per function, unique in the program, on
   `function_shape`. The parser keeps `next_number`, separate from
   `functions`, which feeds `captures` and keeps counting as the Roc does
   (parser.ml:128-129, :288). It is stamped in `function_body` (:374), an
   arrow's expression body (:450-455), and a named function expression's
   wrapper (:697-702), whose inner function has its own. `class_desugared`
   receives fresh numbers for the maker and a default constructor;
   `with_this`'s copy keeps its original's. A function takes its number
   when it is finished, so one inside it has a lower number. Numbers do
   not follow written order: an outer function is numbered after those
   inside it, and a class's default constructor and maker are numbered
   after all its members, its static methods included, though the static
   methods come after them among the class's declarators.
   Nothing may rely on their order beyond uniqueness and nesting.
   WRITTEN: Ast.function_number, function_shape's `number`, the parser
   state's `next_number`. *)
type function_number = int

(* F3 (FROZEN). `Assign` and `Update` also carry `operator_position`. Their
   own position is the target's first token (parser.ml:423-431, :561-573),
   except a prefix Update's, which is its operator (C1's Step), so there
   the two positions are one.
   WRITTEN: `Assign` and `Update` are inline records whose fields
   `position` and `operator_position` are named, so the two can't be
   swapped unseen; a prefix Update's are equal. *)

(* F4 (PROVISIONAL, deferred to U7). One expression from a token index to a
   stop, over the reader's tokens, continuing the function numbering:
   Parser.expression_at : token array -> int -> stop:int -> next_number:int
                          -> (expression * int * int, fault) result
   It places clause nodes truly, which changes some contract verdicts on
   purpose (KavaContracts.roc:521-532, :567). *)

(* F5 (FROZEN). Lexer.source_position gains `offset : int`, its token's
   byte offset.
   WRITTEN: stamped in Lexer.position_at; Lexer.spanned_tokens and
   front_end/kava_tokens.ml are gone, and Tokens reads the token's own
   offset. The VM's throw place, which a finally holds as a line and a
   column alone, is its own type (Run_status.throw_place), never a source
   position. *)

(* F6 (FROZEN). Lexer.token gains `end_offset : int`, the byte past the
   token: { kind; position; before; end_offset }. The lexer is where the
   end is known, so the token carries it; the middle never scans for it.
   The parser keeps the end of the last token it consumed. The nodes a
   trap wraps take `start_offset` (their first token's offset: for a
   Binary, the token at `binary_level`'s entry, parser.ml:77, a leading
   `(` included) and `end_offset` (their last token's end). The nodes:
   Binary, Unary, Assign, Update, Call, Index, Member, Optional_call,
   Optional_index, Optional_member. The Roc finds both again by scanning
   (KavaTypingOperands.roc:131-205, :296; KavaTypingPatches.roc:241,
   :311-346).
   WRITTEN: `end_offset` on Lexer.token, and the nodes' offsets as one
   `Ast.span = { start_offset; end_offset }` on each of the ten (a node
   the desugaring builds: its class keyword's span, a `super.m` member its
   `super`'s), each with its gate. *)
```

**Gates**, one corpus test each. No printed oracle changes. The
Roc-shaped converter drops F1, F2, F3 and F6's fields.

- **F1:** the token at each Written parameter position is that name, and
  every position the desugaring builds is Desugared; and no Desugared
  node is a C1 key: none of an operation sits at a key a Written node of
  that operation holds (check_operation_keys).
- **C1:** no two Written nodes of one operation kind share an offset,
  each at its own position as C1 places it (gate 3's tree invariants,
  check_operation_keys in checks/tree_invariants.ml).
- **F2:** on the uncut parse, the numbers are distinct and run 0 to n-1,
  and every function inside another has a lower number (gate 3's tree
  invariants, checks/tree_invariants.ml).
- **F3:** the token at each `operator_position` is the operator (gate 3's
  tree invariants).
- **F4 (with U7):** the token at each clause node's position is the one
  expected.
- **F5:** every token's `offset` is its first byte (gate 3's token
  invariants).
- **F6:** each token's `end_offset` is the byte past its spelling as the
  source shows it, found from the text alone, not from the lexer (gate 3's
  token invariants, checks/check_token_invariants.ml). On every trap in the corpus, a node's
  `start_offset` equals what the Roc's `left_start`, `object_start` or
  `store_parts` finds, and its `end_offset` equals `right_end`'s: that
  compare needs the traps, so it lands with U5 and U8. Until then gate 3's
  tree invariants hold the spans from the tokens alone (check_spans in
  checks/tree_invariants.ml).

## The keys (C1, FROZEN)

```ocaml
(* A node's own position: its line and column for messages, its byte
   offset, and its origin. Maps key on `offset`, Written positions only. *)
type position = Lexer.source_position

(* The kind of node an operation's fact is about. Each key is the node's
   own position. *)
type operation =
  | Binary_operation  (* `a + b` at its operator; `a += b` at `a`'s first token *)
  | Unary_operation   (* at its operator *)
  | Step              (* `++x` at `++`; `x++` at `x` *)
  | Call              (* a written call at its `(`; `new C()` at `new`;
                         `super(...)` at `super`; a named function
                         expression's wrapper at `function` *)
  | Member_read       (* at its `.`; a compound assignment's or a step's read
                         of a member target at that Assign's or Update's own
                         position, where the bytecode's GetProperty carries it *)
  | Index_read        (* at its `[`; a compound assignment's or a step's read
                         of an index target at that node's own position, where
                         the bytecode's GetIndex carries it *)
  | Array_literal     (* at its `[`, only where a typed place keeps it *)
  | Rest_copy         (* a destructuring's `...rest`, at the name *)

type site = { operation : operation; position : position }
```

`Position_map`, `Site_map` and `Function_map` are `Map.Make` over the
offset, (operation, offset) and `function_number`. A desugared position is
never a key. Among written nodes, no collision is known: each operation
sits on a distinct token kind, a compound's key is its target's first token
(never an operator), and `x++` can't nest. A node's key is the node's own
position: for `new C()` that is `new` (parser.ml:652-657), for
`super(...)` it is `super` (:811-818), and for a named function
expression's wrapper it is `function` (:702).

C1 governs the facts the middle gives a backend. Inside the middle, the
reader runs on tokens before any function has a number, so its facts reach
U3 keyed by the function's written offset, and U5 converts to the number at
the function node, where both are at hand (owner, 2026-12-14).

A binding id (F7) names a declaration inside the middle, Desugared ones
included, so the middle's walks share one identity. It is never the key of
a fact the middle gives a backend; those keep the keys above.

**Why these keys.** The Roc names one node five ways (a token index, a line
and column, a `"line:column"` string, a name, a binding `Variable`) and
converts between them at run time (KavaOwnership.roc:155-157,
KavaOutput.roc:359-375, KavaTypingOperands.roc:14-28). The hand Ast has no
node ids. A plain parameter has no position. The desugaring and named
function expressions share positions (class_desugaring.ml:206-279,
parser.ml:688-702); F1 marks the desugaring's at the source, so a key never
needs an assertion to tell them apart. A general id would be a second key
for nodes that have one, since the bytecode joins facts by position
(docs/MIDDLE.md, "The VM question"). So each fact gets the key it lacks,
and the synthetic nodes are marked where they are made.

## The refusal (C4, FROZEN)

```ocaml
(* The rule that refused, in report order. Parse is the subset's parse of
   the blanked text, with the class desugaring's refusals (tree_of,
   KavaProgram.roc:84). Arity is judged early, while the bindings are held,
   and reported last (KavaProgram.roc:97-103, :134), only where typing
   doesn't run. *)
type rule =
  | Tokens | Reader | Claims | Ghosts | Parse | Expects
  | Defaults | Math | Searches | Builtins | Ownership
  | Handovers | Block_functions | Early_calls | Cost | Enforced_only
  | Typing | Contracts | Arity

(* Why a program is refused, and where. `why` is kava's text today, byte
   for byte. Read by the driver and by the oracle compare. *)
type refusal = { rule : rule; why : string; position : position }
```

This replaces `Lexer.Fault`, `{ why, line, column }` (KavaProgram.roc:64),
whose layer survives today only as a prefix of `why`. The three "fault of
kava's own" cases (KavaOwnership.roc:246, KavaOutput.roc:380,
Edits.roc:148) are kava's bugs, and become assertions. The Roc's second,
expects-cut parse (KavaProgram.roc:141) has no rule: C3 removes it.

## One parse (C3, FROZEN)

The Roc parses twice (KavaProgram.roc:84, :138-142). The compilers' tree is
the rules' tree with its top-level `expect` statements dropped. An `expect`
stands only at the top level (KavaReaderExpects.roc:27-51), and it declares
no name. The program block's `captures` is recomputed, because the parser
sets it from every function parsed so far, those inside an `expect`
included (parser.ml:1100), and the compile boxes every variable of a
capturing block (js/roc/Compile.roc:262). This is held by the expects-cut
compare over the corpus plus a planted `expect xs.every((x) => x > 0);`.

## The earning rule (C6, FROZEN) and the record (C5, PROVISIONAL)

A field is in `read` only if a later layer reads it. It carries the earning
layer's conclusion, not raw material and not text rendered for one reader.
A field only kava's own modes read goes in `output`. A fact a backend could
derive from another field is a function over `read`.

```ocaml
type claims = Checked | Measured
type additions = Enforced_only | Drafts
type given = { file : string; text : string; claims : claims; additions : additions }

(* Kava_program.read : given -> (read, refusal) result *)
type read = {
  file : string;            (* earned: given. read by: Trap_texts *)
  tree : Ast.program;       (* earned: the one parse. read by: both backends *)
  typing : Typing.t;        (* earned: U5, U7's ranges inside. read by: both backends *)
  traps : Trap.t list;      (* earned: U5, U8. read by: both backends,
                               checked mode. Written order *)
  ownership : Ownership.t;  (* earned: U3. read by: x86, wasm, kava's own modes *)
  output : Output.t;        (* earned: U2, U3, U4, U8. read by: kava's own modes alone *)
}
```

Who reads the Roc's fields today:

| Roc field | x86 | wasm | kava's own output | Becomes |
|---|---|---|---|---|
| `reader` | `.tokens` (JsToX86.roc:184) | `.tokens` (JsToWasm.roc:266) | KavaOutput.roc:48-127 | `output`; cells from the tree |
| `tree` | JsToX86.roc:506, 534, 548 | JsToWasm.roc:263 | none | `tree` |
| `found` | `appends.operator`, `take_calls` (JsToX86.roc:519-520) | `takes.first` (JsToWasm.roc:256) | moves, appends' names, takes (KavaOutput.roc:75, :363, :372) | `ownership`, moves in `output` |
| `typing` | JsToX86.roc:179-191 | JsToWasm.roc:124-125, :252, :263 | KavaTypingEdits.roc:19, :168 | `typing`; traps to `traps` |
| `traps` | JsToX86.roc:189, :521 | JsToWasm.roc:275 | none | `traps` |
| `required_ranges` | through signatures | the same | none | in `typing`'s signatures |
| `searches` | none | none | KavaOutput.roc:50 | `output` |

## The typing walk (C7, FROZEN)

Each expression is walked once, in source order.

- **A want known before the walk is passed down.** That covers a declared
  type (KavaTypingDeclarations.roc:101-105), a parameter's, a field's, an
  item's, and a return type. This is how typed array and object literals
  are typed, and how their refusals come, in field order
  (`array_type` and `object_type`, KavaTypingExpressions.roc:776-856).
- **Only a want learned from a sibling after its walk is settled
  afterwards:** a binary operand's literal side, and `either`'s branches.
- **Tables are insert-only.** A site the parent's context drops is never
  inserted. The parent knows before it walks a literal whether the place
  consumes it, as a spread's or a Set's source does
  (KavaTypingExpressions.roc:786-796), and passes that down. The Roc
  inserts the site and then takes it back (`without_consumed_site`,
  KavaTypingSweep.roc:295-303). Every insert asserts that its key is new.
  The detail is U5's (Part 2).

---

# Part 2: the layer detail (PROVISIONAL throughout)

Each item is decided when its layer is written, against its oracle.

## U5 typing (against `kava-proved 1`; PROVISIONAL)

```ocaml
type integer_type = I32 | I64
type bounds = { low : int; high : int }  (* inside ±(2^53 - 1) *)
type shape =                              (* records' fields in written order *)
  | Number | Whole of integer_type | Text | Boolean | Big
  | Array_of of shape | Record of (string * shape) list | Instance of string
  | Map_of of shape * shape | Set_of of shape
type parameter = {
  name : string;
  is_written : bool;               (* F1 *)
  shape : shape option;            (* U5 *)
  required_range : bounds option;  (* U7 *)
}
type signature = {
  name : string option;   (* wasm's refusal prints None as "" (JsToWasm.roc:304) *)
  position : position;    (* for messages *)
  parameters : parameter list;
  result : shape option;
}
type Typing.t = {
  binding_shapes : shape Position_map.t;   (* locals, and written typed parameters
                                              (KavaTyping.roc:255-261) *)
  operation_shapes : shape Site_map.t;
  signatures : signature Function_map.t;   (* by number; U7 fills ranges *)
  declared_fields : position list;         (* both backends refuse one *)
}
(* Typing.nothing_proved: every table empty. *)
```

- Signatures and `RequiredRanges` are one record. Today both backends join
  them (KavaProved.roc:77-97). `Proof` becomes an option. Shape equality is
  `Kava_types.equal`: by constructor for scalars, by spelling otherwise
  (KavaTypes.roc:42-43).
  Expect facts are dropped.
- wasm's untyped-parameter refusal (JsToWasm.roc:297-345) covers every
  unproved parameter, written or not, as the Roc does
  (KavaTypingFunctions.roc:140-148). Only the lookup is by number.
- **The Roc's double walks, which C7 removes:**
  - `operation` re-walks a literal operand (KavaTypingExpressions.roc:1333-1342,
    :1348-1357, :1363-1372). The corpus case is
    kava/tests/trap-in-literal-sum.kava:8, through :1348-1357.
  - `either` re-walks (:1013-1031), from `Logical` and `Conditional`.
  - `math_call` re-walks (:3229-3233).
  - There are discarded walks in `rest_held_to`/`held_to` (:74, :89) and
    `builtin_read`/`hold_stores` (:2577, :2636-2669, :3014-3036).

## U3 ownership (PROVISIONAL)

```ocaml
type append = { name : position; operator : position }  (* counted mode; x86 *)
type take = { dot : position; call : position }         (* checked/strip and wasm; x86 *)
type Ownership.t = { appends : append list; takes : take list }
```

The parallel `takes` and `take_calls` lists become one list. `Append.form`
has no reader and is dropped. `moves` is read by checked mode alone, so it
moves to `output`.

**Amended (W8, the wasm design's Q3, decided yes):** U3's output also
carries what the rules proved about held values, for W8's escapes
(`wasm/escapes.ml`) to read rather than derive again
(middle/ownership_facts.mli has the types and when each option is None):

```ocaml
type held = { binding; name; mode : Owned | Owned_const | In_out | Lent; owner : function_number option }
type into = Returned | Thrown | Bound of Binding.t option | Unpacked | Stored
          | Own_argument of { callee : Binding.t option; number : int } | Printed | Captured
type handover = { binding; name; at : position; into : into }
type Ownership.t = { appends; takes; held : held list; handovers : handover list }
```

A Lent or In_out parameter is never kept by its function; an owned
variable's value has one name and leaves it only at its handovers. Each is
recorded where the walk judges it (a hold where the variable is declared
or its function entered, a handover where the walk spends an owned
variable), once. `kava-found 1` prints neither, so its oracles don't move;
the plants in test/test_middle.ml and the census in checks/compare_found.ml
(its `handovers:` line, checks/handover_census.ml's rules) hold them. A
value the program doesn't mark has no hold and no handover: W8 derives
its own facts for those.

## U8 traps and their texts (against checked mode; PROVISIONAL)

```ocaml
type arithmetic = Operation | Negated | Compound of Ast.binary_operator
                | Stepped of Ast.step * Ast.fixity | Absolute
type rounding = Truncated | Floored
type trap_check =
  | Overflow of { integer_type : integer_type; arithmetic : arithmetic }
  | Remainder of { integer_type : integer_type; is_compound : bool }
  | Division of { integer_type : integer_type; rounding : rounding }
  | Power of { integer_type : integer_type }
  | Conversion of { target : integer_type }
  | Kept of { target : integer_type }
  | Wrapped
  | Item_read | Item_store | Missing_key
type byte_span = { start_offset : int; end_offset : int }
type quoted = { spelling : string; position : position }
type Trap.t = {
  position : position;               (* the operation's *)
  check : trap_check;
  quoted : quoted;                   (* from F3 *)
  operation : byte_span;             (* from F6 *)
  open_bracket : byte_span option;   (* an optional item read's `[` *)
}
type trap_messages =
  | Overflow_message of string
  | Remainder_messages of { zero : string }
  | Division_messages of { overflow : string; zero : string }
  | Power_messages of { overflow : string; negative : string }
  | Conversion_message of { before : string; after : string }
  | Silent  (* No_message until U8-b: the name lint refuses a negative constructor *)
  | Outside_message of string
  | Missing_message of string
(* Trap_texts, the one home of every trap text (built at U8-b, as
   middle/trap_texts.mli: the variant is its `messages`, `quoted` reads the
   anchor's operator token from the tokens):
     messages : file:string -> Tokens.t -> Trap.t -> trap_messages  (backends)
     patches  : file:string -> Output.t -> Trap.t -> patch list  (checked mode,
                which reads the target's text from output) *)
```

- **Order:** met order: post-order within an expression, each body's
  findings spliced in where the function is written (`findings_in_order`, KavaTyping.roc:273, :295-323).
- **Several traps at one position** (`x[i] += 1`). `Traps.at` gives them
  all. x86 (x86/roc/TypedLowering.roc:1667-1673) and wasm
  (wasm/roc/LowerTraps.roc:40, and its `overflow != ""` tests, :229, :253,
  :364) match on the check they want.
- Item traps carry no integer type. KavaProved.roc:242-250 made a false
  i64 for them.

## U9 output (decided when U9 is written; PROVISIONAL)

```ocaml
type Output.t = {
  reader : Kava_state.state;           (* the whole reader state until U9 narrows it *)
  searches : position list;            (* `indexOfFrom` callees *)
  moves : position list;               (* checked mode's live reads *)
  target_texts : string Position_map.t;
    (* each Compound and Stepped trap's target as KavaState.one_line spells
       it (KavaState.roc:496-516), by the trap's position; checked mode's
       patches copy it *)
  expect_traps : Trap.t list;          (* test mode's *)
}
```

## Backend views (functions, not fields; PROVISIONAL)

- `Kind.of_shape` (KavaProved.roc:173-198).
- The cells: from the compiled tree and `binding_shapes`, using F1's
  parameter positions. The Roc's token scan (KavaProved.roc:151-163) has a
  latent bug with expects, which has no corpus case.
- `Traps.at`, built once.

## The bridge to the oracles (PROVISIONAL)

- **Expect facts:** dropped on the Roc side. `expect_traps` is compared on
  its own.
- **Traps:** written order on both sides. trap-in-literal-sum.kava:8 is the
  planted case for the Roc's double walk.
- **Signatures:** OCaml numbers are mapped to positions, and the last in
  deferred walk order wins. Signatures hidden behind a survivor are only
  counted, a known gap that end-to-end class programs cover.
- **Clause positions (F4):** a known divergence, with
  `ensures result <= g(n)` planted.
- **Refusal order under C7:** wants passed down keep the Roc's order. Plant
  `const p: { x: i32 } = { y: 1, x: g("s") };`, which must refuse at field
  `y` first.
