(* What the reader gives the layers after it: the edits of each output
   mode, the names it met, and the facts the rules judge. Roc oracle:
   KavaState.State, its output half (kava/roc/KavaState.roc); the working
   half is Reader_state's.

   Every list is in the Roc's order, never sorted: edits at one byte keep
   the order given, `drafted`'s first entry is the one refused, and a
   class's invariants are read before its members (their uses and edits
   come first; KavaReaderGrammar's class_invariants).

   Two ways to name a place, kept apart by their names. A fact the
   ownership rules join to a tree node names its token by byte offset
   ([*_offset], docs/MIDDLE_TYPES.md C1; a function by its written offset,
   the owner's call after C1). A fact about the tokens themselves names a
   token index ([Tokens.index]). A line or a column is never copied: the
   token at the index holds it. *)

(* Which code a name stands in: ordinary code, a ghost's, or a clause's (a
   contract, an invariant, a cost). *)
type code = Ordinary | Ghostly | Clausal

(* What the code does with a name where it stands. *)
type role =
  | Read
  | Assigned  (* `a = ...` *)
  | Updated  (* `a += ...`, `a++`, `--a` *)
  | Bound
  | Field  (* `x.a`, read *)
  | Field_written  (* `x.a = ...`, `x.a += ...` *)
  | Shorthand  (* `{ a }`, which reads `a` *)
  | Handed  (* `own a`, handed over *)

(* A name met at its token. *)
type use = { name : string; index : Tokens.index; role : role; code : code }

(* The tokens [first] up to [past], [past] excluded. *)
type stretch = { first : Tokens.index; past : Tokens.index }

(* A loop of ordinary code: its keyword's token (whose line counted mode
   prints) and its body's tokens. *)
type loop_body = { keyword : Tokens.index; body : stretch }

(* What counted mode charges at a token: a call of a method the cost table
   names, a `...` spread, or a string grown by name, `s += e` ([Grown]) or
   `s = s + e` ([Grown_by], at the second `s`). *)
type charge = Called of string | Spread | Grown of string | Grown_by of string

type charged_site = { index : Tokens.index; charge : charge }

(* A cost claim's class over a size. [Cubic] is read and refused until its
   enforcement is built. *)
type sized_class = Logarithmic | Linear | Linearithmic | Quadratic | Cubic

type claim_over = Constant | Over of { sized_class : sized_class; size : Claim_sizes.claim_size }

(* A cost clause, by its `cost` word's token. *)
type claim = { over : claim_over; cost_word : Tokens.index }

type function_kind = Function | Method | Constructor | Arrow

(* A function body's bytes: just inside its `{` and at its `}`; an arrow
   whose body is an expression has none. *)
type body_bytes = Framed of { open_offset : int; close_offset : int } | Unframed

(* A function's cost claim, with what KavaRules.claims_measured reads: its
   name, its kind, its parameters, whether it says its result's type, and
   the name a function expression is given (`const f = function`). *)
type costed = {
  function_name : string option;
  claim : claim;
  body : body_bytes;
  kind : function_kind;
  parameters : Check_texts.parameter list;
  is_result_said : bool;
  binding_name : string option;
}

(* A `function name(...) { ... }` declared, by its body's tokens. *)
type declared_function = { name : string; body : stretch }

(* A function's body, and whether the function is typed (writes a result
   type). *)
type typed_body = { body : stretch; is_typed : bool }

(* A declared function's guards at a call from untyped code. *)
type edge_guarded = { function_name : string; guards : Check_texts.edge_guard list }

(* A name `own let` or `own const` declares, by its token's offset.
   [is_fixed] is the one sure sign that the declaration is a `const`:
   `constants` misses `own const`, as the Roc's does. *)
type owned_declaration = { name_offset : int; is_fixed : bool }

type parameter_hold = { parameter : Check_texts.parameter_name; hold : Kava_types.hold }

(* A function's parameters' holds, recorded when any is held, by the
   offset of the token the function starts at as the parser places it. *)
type parameter_holds = { function_offset : int; holds : parameter_hold list }

(* An argument written `own`, `lent` or `inout`, by its first token's
   offset after the word. *)
type argument_hold = { argument_offset : int; hold : Kava_types.hold }

(* An addition read whose enforcement isn't built, by its first token:
   what it is, a closed set (KavaReaderAnnotations, KavaReaderGrammar's
   clause, cost_clause and loop_rest), each worded by [drafted_text]. *)
type drafted_addition =
  | Type_annotation of { written : string }  (* any type but a proved one: `: T` *)
  | Invariant_clause  (* a loop's or a class's `invariant` *)
  | Cubic_claim  (* `cost cubic(...)` on a function *)
  | Loop_cost  (* any loop's `cost` *)

type draft = { addition : drafted_addition; index : Tokens.index }

type clause_word = Requires | Ensures

(* A `requires` or an `ensures` KavaContracts proves: its expression on one
   line, and its keyword's token. *)
type proved_clause = { word : clause_word; text : string; word_index : Tokens.index }

type contracted_parameter = { name : Check_texts.parameter_name; shape : Check_texts.parameter_type }

(* A function whose `requires` and `ensures` KavaContracts proves, by its
   written offset. *)
type contracted = {
  function_offset : int;
  function_name : string option;
  parameters : contracted_parameter list;
  clauses : proved_clause list;
}

(* A typed `let` or `const`, by its name's offset. *)
type typed_name = { name_offset : int; shape : Kava_types.shape; written : string }

(* A Map or a Set made with its type written, `new Map<K, V>(...)`, by its
   `Map`'s or `Set`'s offset: the type it is made as. *)
type typed_make = { made_offset : int; shape : Kava_types.shape; written : string }

type signed_parameter = { name : Check_texts.parameter_name; shape : Check_texts.parameter_type; is_rest : bool }

type signed_result = Typed_result of Check_texts.typed | Void_result | Untyped_result

(* A function with a typed parameter or result, by its written offset. *)
type signature = { function_offset : int; parameters : signed_parameter list; result : signed_result }

(* A typed, named parameter, by its name's offset. *)
type typed_parameter = { name_offset : int; shape : Kava_types.shape }

(* A declared field's value: its tokens, or none. A field with none keeps
   the token after its type, where the Roc's empty stretch stood, which the
   `kava-reader 1` oracle prints and no layer reads. *)
type field_value = Initialized of stretch | Uninitialized of { type_past : Tokens.index }

(* A class's declared field, `balance: number = 0;`, by its name's token. *)
type typed_field = { class_name : string option; name_index : Tokens.index; shape : Kava_types.shape; value : field_value }

(* A top-level `expect e;`: its keyword's token and its `;`'s, the last
   (the token after the `;` is the Roc's `past`). *)
type expected = { keyword : Tokens.index; semicolon : Tokens.index }

(* A cut the compilers' tree takes alone (a declared field's name, and its
   type's end to its value's end), as the Roc records it: the bytes [start]
   up to [stop]. A field with no `=` and no `;` gives one whose stop comes
   before its start, which the `kava-reader 1` oracle prints and which cuts
   nothing. Edits takes no such span, so it is a type of its own, and a cut
   reaches Edits only through [tree_cut_spans]. *)
type tree_cut = { start : int; stop : int }

(* An arrow's expression body wrapped in a block for its checks. *)
type body_wrap = { opened : Edits.edit; ended : Edits.edit }

type t = {
  file : string;
  tokens : Tokens.t;
  text : string;
  strip_cuts : Edits.span list;
  checked_edits : Edits.edit list;
  body_wraps : body_wrap list;
  uses : use list;
  constants : Tokens.index list;  (* each `const`'s name *)
  ghost_names : string list;
  ghost_fields : string list;
  loops : stretch list;  (* from the keyword past the body *)
  bodies : stretch list;
  loop_bodies : loop_body list;
  sites : charged_site list;
  cost_claims : costed list;
  loop_claim_words : Tokens.index list;  (* each loop's `cost` word *)
  sized_functions : string list;  (* by name, as the Roc; see the U6-U9 design's Q3 and Q4 *)
  declared_functions : declared_function list;
  bodies_typed : typed_body list;
  edge_guards : edge_guarded list;  (* by name, as the Roc; see the U6-U9 design's Q3 and Q4 *)
  owned_declared : owned_declaration list;
  parameter_holds : parameter_holds list;
  argument_holds : argument_hold list;
  owned_results : int list;  (* each function whose result is written `): own T`, by its written offset *)
  drafted : draft list;
  contracted_functions : contracted list;
  typed_names : typed_name list;
  typed_makes : typed_make list;
  signatures : signature list;
  typed_parameters : typed_parameter list;
  typed_fields : typed_field list;
  tree_cuts : tree_cut list;
  expects : expected list;
}

(* An expect's bytes: from its keyword's first byte to the byte past its
   `;` (the Roc's ExpectSpan's start and end). *)
(* What KavaRules.enforced_only's refusal names an addition: `a type
   (`: T`)`, `` `invariant` ``, `a `cost cubic(...)` claim`, `a loop's `cost``. *)
val drafted_text : drafted_addition -> string

(* The tree cuts as spans, in order, a backwards one skipped: it cuts
   nothing, as Edits.blanked blanks nothing for it. *)
val tree_cut_spans : t -> Edits.span list

val expect_span : t -> expected -> Edits.span
