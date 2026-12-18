(* Which record types are values (the record-values design, section 2):
   the one home of the decision that a record may be kept out of the heap,
   as its fields' wasm values in locals, parameters and results
   (Inline_layout), and boxed (an object made from them) only where it
   must be one. Facts only: Escapes and Lower read them.

   A record's field set (Record_layout's, its names in any order) is a
   VALUE SET when nothing in the program can tell a copy of one of its
   records from the record itself:
   1. in every record type of the set's names (each fields list met, not
      the first alone), every field is a number, an i32, an i64, a boolean
      or a record of a value set (no string, array, Map, Set or instance),
      and its slots, nested records flattened, number at most [widest];
   2. no statement writes a field of one (`r.k = v`, `r.k op= v`,
      `r.k++`, `r.k--`);
   3. every expression of the type is used only in one of these forms, an
      allow-list of forms, not of categories: a declaration's value; the
      value of an assignment to a name; an argument of a call of one of the
      program's own functions; a `return`'s value; the argument of an
      array's `push` or `unshift`; an item store's value, `xs[i] = v`;
      a field store's value, `r.k = v`; a field's value in a record
      literal; an item of an array literal; the receiver of a field read;
      an arm of `?:`; an assignment, a store or a call that is a whole
      statement (a call's answer dropped).
      A for-of's plain name may take the items of an array of them; a walk
      of a Map or a Set, or a pattern, naming one makes a reference. Every
      other use
      (`===`, `!==`, a switch, console.log, an array method that
      compares items, a sort's comparator argument, a Map's value, a
      template, any form this module has not been taught) makes the set a
      reference set, its first such place kept for the dump;
   4. a set with a field of a reference set is one too.
   And of a value set's arrays (rule 6): they hold their items INLINE, each
   item its slots in the array's own memory (Inline_layout.item_shift),
   when every array of the set is used only in these forms, an allow-list:
   the receiver of an item read or of an item store that is a whole
   statement; of `push` of one item; of `slice` of two ends; of
   `length`; the iterable of a for-of into a name; a literal with no
   spread; and the array moved whole (a declaration's value, an
   assignment's, a program function's argument, a `return`'s value, a
   field's or an item's value, a push's argument, an arm). Any other use
   (another method: sort, unshift, take, pop, fill, join, ...; a spread; a
   walk into a pattern; a store whose value is used; a builtin's argument)
   makes every array of the set hold objects, as a reference set's do. An
   inline array's item is read as slots (copied), stored and pushed as
   slots (in place: no block, nothing shared, nothing to free).
   No ownership is inferred: a value set is a fact of the program's text,
   and every place may keep a value as slots or as an object, a copy
   either way, exactly.

   Where a value lives. A FLAT binding (a local or a parameter of a value
   set, of a program function or of `_start`, not a top-level binding
   and not a sort comparator's parameter) is its slots; a function whose
   result is of a value set answers its slots (wasm multi-value). Every
   other place (an array's item, a field of a reference record, a
   top-level binding, a comparator's parameter) holds an object. An
   expression of a value set at a flat place is lowered as slots; one at a
   place that holds an object is lowered as an object, BOXED (an object
   made from its slots: a Boxed site of Escapes') when it is a flat form (a
   flat binding's name, a call of a program function, a field read of a
   flat form) or any field read of a value record (one read from an object
   is copied, so a block a boxed value holds is never shared, and is freed
   with it), else as the object it already is (an item read, a top-level
   binding: the pointer moves, never copied). A module with exports keeps
   every record an object: [none]. *)

type t

(* No value sets: a module with exports, whose boundary keeps objects. *)
val none : t

(* The most slots a value record may take. *)
val widest : int

(* The one entry: one walk of the program's tree, then the sets' fixed
   point; [none] for a module with exports, whose boundary keeps every
   record an object (the one home of that rule: every backend's caller
   asks here). *)
val of_program : Kava_program.read -> Program_facts.t -> t

(* Whether [kind] is a record of a value set: the one function that maps
   such an Object to slots (Inline_layout), asked after this. *)
val is_value_kind : t -> Value_kind.t option -> bool

(* [e]'s kind, a literal's from its place (Node_kinds gives a literal
   none). *)
val record_kind : t -> Ast.expression -> Value_kind.t option

(* Whether [binding] is a flat binding, kept as its slots. *)
val is_flat_binding : t -> Binding.t -> bool

(* Whether the top-level function [binding] answers slots. *)
val is_flat_result : t -> Binding.t -> bool

(* Whether the function [f] answers slots: [is_flat_result] of its binding. *)
val answers_slots : t -> Program_facts.top_function -> bool

(* Whether [e], of a value set, is lowered as slots where it is: a flat
   form at a flat place, or a flat form read for a field. *)
val is_flat_form : t -> Ast.expression -> bool

(* Whether an array of [kind] (an Array) holds its items inline
   (rule 6). *)
val is_inline_array : t -> Value_kind.t option -> bool

(* Whether [e] is boxed where it is: a flat form at a place that holds an
   object. Escapes makes it a site (form Boxed). *)
val is_boxed : t -> Ast.expression -> bool

(* Every boxed expression and its kind (Lower frees a box's nested blocks
   with it). *)
val boxed_values : t -> (Ast.expression * Value_kind.t) list

(* Whether a record literal is lowered as slots: no allocation, no site. *)
val is_flat_literal : t -> Ast.expression -> bool

(* The review aid: one line a field set met, `{names} -> value (n slots)`
   or `{names} -> reference: why (line:column)`, sorted. *)
val dump : t -> string

(* Escapes' answers of wasm's layouts: these records' kinds, boxes and flat
   literals, and String_methods' fresh strings. *)
val escapes_answers : t -> Escapes.backend_answers
