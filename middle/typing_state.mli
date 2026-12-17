(* The typing walk's state and its operations (Roc oracle:
   KavaTypingSweep): one mutable record, never forked. Its output tables
   are insert-only (Typing_facts' adders refuse a key twice); its working
   tables (the bindings, the literal locals) may be replaced. Each body's
   findings are one stream, newest first, a deferred body a slot. *)

type position = Lexer.source_position
type binding =
    Typed of Kava_types.shape
  | Local of Known.known
  | Parameter
  | Callable of Typing_shapes.function_types
type role = Comparator_role | Written_role
type frame = {
  function_name : Known.function_name;
  role : role;
  result : Typing_shapes.result_type;
}
type finding =
    Fault of Refusal.t
  | Coercion_fault of Refusal.t
  | Trap_met of Trap.t
  | Body of int
  | Given of Binding.t
type literal_widest =
    Meets of Kava_types.shape
  | Apart of Kava_types.shape * Kava_types.shape
type literal_given = {
  local_name : string;
  text : string;
  at : position;
  first : Kava_types.shape;
  widest : literal_widest;
}
type deferred = {
  number : int;
  definition : Ast.function_definition;
  frames : frame list;
  here : position;
  in_class : string option;
}
module Bindings : Map.S with type key = Binding.t
type t = {
  tokens : Tokens.t;
  classes : Class_table.t;
  typed_names : (int, Kava_types.shape) Hashtbl.t;
  typed_makes : (int, Kava_types.shape) Hashtbl.t;  (* each `new Map<K, V>` or `new Set<T>`'s type, by its `Map`'s or `Set`'s offset *)
  signatures : (int, Typing_shapes.function_types) Hashtbl.t;
  expect_spans : Edits.span array;  (* sorted by start; the spans never overlap *)
  is_typed_program : bool;
  written_methods : Bindings_facts.Names.t;
  power_literals : (int, string * string) Hashtbl.t;
  bindings : (Binding.t, binding) Hashtbl.t;
  placed : (int, Typing_shapes.function_types) Hashtbl.t;
  declared_places : (Binding.t, position) Hashtbl.t;
  bodies : (int, finding list) Hashtbl.t;
  literal_given : (Binding.t, literal_given) Hashtbl.t;
  closure_makers : (Binding.t, unit) Hashtbl.t;
  untyped_bodies : (Binding.t, Ast.statement list) Hashtbl.t;  (* the body of each function with no result type, by its name: whether it returns a value *)
  valueless_settled : (Binding.t, bool) Hashtbl.t;  (* each such function's answer, once settled (Typing_walk.is_valueless) *)
  parameter_counts : (Binding.t, int) Hashtbl.t;  (* how many parameters each named function declares, when they are plain names *)
  mutable discarded_call : int option;  (* the offset of the call whose value the walk is discarding (a statement of its own): no value is read *)
  expects_met : (int, unit) Hashtbl.t;
  mutable frames : frame list;
  mutable findings : finding list;
  mutable here : position;
  mutable here_moves : int;
  mutable in_class : string option;
  mutable declared : (position * Binding.t) list;
  mutable facts : Typing_facts.t;
  mutable pending : position Bindings.t;
  mutable deferred : deferred list;
  mutable bodies_met : int;
  mutable literal_target : Binding.t option;
  literal_ends : (int, (Ast.expression * position) list) Hashtbl.t;
  loans : (int, unit) Hashtbl.t;  (* B's accepted item loans' reads, by their `[`'s offset (Ownership_facts.found) *)
  bare_items : (int, unit) Hashtbl.t;  (* item reads passed bare to a `lent` parameter *)
  mutable narrowed : string list Bindings.t;  (* a union-typed name's tags where a test narrowed it (Typing_narrowing) *)
  closure_written : (Binding.t, unit) Hashtbl.t;  (* names a function assigns that doesn't declare them: never narrowed *)
  tag_reads : (int, Kava_types.union) Hashtbl.t;  (* each `.tag` read of a union, by its Member's offset *)
  mutable has_unions : bool;  (* the program writes a union type: narrowing reads no test otherwise *)
}
val start :
  tokens:Tokens.t ->
  classes:Class_table.t ->
  typed_names:(int, Kava_types.shape) Hashtbl.t ->
  typed_makes:(int, Kava_types.shape) Hashtbl.t ->
  signatures:(int, Typing_shapes.function_types) Hashtbl.t ->
  expect_spans:Edits.span list ->
  is_typed_program:bool ->
  written_methods:Bindings_facts.Names.t ->
  power_literals:(int, string * string) Hashtbl.t ->
  loans:int list ->
  bare_items:int list -> t
val expect_span_at : t -> int -> Edits.span option
val variable_binding : t -> Binding.t -> binding
val bound : t -> Binding.t -> binding -> unit
val with_declared : t -> position -> Binding.t -> unit
val refused : t -> Lexer.source_position -> string -> unit
val said_refused : t -> Lexer.source_position -> string -> unit
val coercion_refused : t -> Lexer.source_position -> string -> unit
(* A trap met: its key position, the F6 span of the node it wraps and the
   token its message quotes, per the U6-U9 design's anchor table (Trap.anchor). *)
val add_trap :
  t ->
  at:Trap.position ->
  span:Edits.span -> operator:Trap.position -> operation:Trap.operation -> unit

(* The position of the token just before the one at [position]: a method
   call's name, before its `(`. *)
val token_before : t -> Trap.position -> Trap.position
val add_operation_shape :
  t ->
  Typing_facts.operation ->
  Typing_facts.position -> Known.known -> unit

(* A number literal's type kept at its token, when a want or a sibling
   settled one (Declared); any other keeps none. *)
val add_literal_shape : t -> Typing_facts.position -> Known.known -> unit
val signature_at : t -> position -> Typing_shapes.function_types
val is_typed_code : t -> bool
val is_held_code : t -> bool
val has_typed_parameter : Typing_shapes.function_types -> bool
val is_typed_class : t -> string -> bool
val constructor_types : t -> string -> Typing_shapes.function_types
val write_rule :
  binding ->
  [> `Free
   | `Held of Kava_types.shape
   | `Inferred of Kava_types.shape
   | `Starts_as_literal
   | `Unwritable ]
val function_met : t -> Ast.function_definition -> unit
val move_here : t -> position -> unit

(* Settle's one table: where a literal part's free walk left [here] (an
   operator's walk, a ternary's test's), by the node itself, compared
   physically; [bucket] is an offset the node starts at or owns. *)
val literal_end_kept : t -> bucket:int -> Ast.expression -> position -> unit
val literal_end : t -> bucket:int -> Ast.expression -> position option
