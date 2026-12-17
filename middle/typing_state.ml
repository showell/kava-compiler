(* The typing walk's state and its operations. Roc oracle: KavaTypingSweep. *)

type position = Lexer.source_position

type binding = Typed of Kava_types.shape | Local of Known.known | Parameter | Callable of Typing_shapes.function_types

type role = Comparator_role | Written_role

type frame = { function_name : Known.function_name; role : role; result : Typing_shapes.result_type }

type finding = Fault of Refusal.t | Coercion_fault of Refusal.t | Trap_met of Trap.t | Body of int | Given of Binding.t

type literal_widest = Meets of Kava_types.shape | Apart of Kava_types.shape * Kava_types.shape

type literal_given = { local_name : string; text : string; at : position; first : Kava_types.shape; widest : literal_widest }

type deferred = { number : int; definition : Ast.function_definition; frames : frame list; here : position; in_class : string option }

module Bindings = Map.Make (struct
  type t = Binding.t

  let compare = Binding.compare
end)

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
  mutable findings : finding list;  (* newest first *)
  mutable here : position;
  mutable here_moves : int;  (* how often the walk has moved [here]: whether a walk moved it *)
  mutable in_class : string option;
  mutable declared : (position * Binding.t) list;  (* newest first *)
  mutable facts : Typing_facts.t;
  mutable pending : position Bindings.t;
  mutable deferred : deferred list;  (* newest first *)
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

let start ~tokens ~classes ~typed_names ~typed_makes ~signatures ~expect_spans ~is_typed_program ~written_methods ~power_literals ~loans ~bare_items =
  let table offsets =
    let found = Hashtbl.create 8 in
    List.iter (fun offset -> Hashtbl.replace found offset ()) offsets;
    found
  in
  let expect_spans = Array.of_list expect_spans in
  Array.stable_sort (fun (a : Edits.span) (b : Edits.span) -> compare a.start b.start) expect_spans;
  { tokens; classes; typed_names; typed_makes; signatures; expect_spans; is_typed_program; written_methods; power_literals;
    bindings = Hashtbl.create 64; placed = Hashtbl.create 8; declared_places = Hashtbl.create 64; bodies = Hashtbl.create 16;
    literal_given = Hashtbl.create 8; closure_makers = Hashtbl.create 8; untyped_bodies = Hashtbl.create 8; valueless_settled = Hashtbl.create 8; parameter_counts = Hashtbl.create 16; discarded_call = None; expects_met = Hashtbl.create 8; frames = []; findings = [];
    here = { line = 1; column = 1; offset = 0; origin = Written }; here_moves = 0; in_class = None; declared = []; facts = Typing_facts.nothing_proved;
    pending = Bindings.empty; deferred = []; bodies_met = 0; literal_target = None;
    literal_ends = Hashtbl.create 16; loans = table loans; bare_items = table bare_items; narrowed = Bindings.empty;
    closure_written = Hashtbl.create 8; tag_reads = Hashtbl.create 8; has_unions = false }

(* The expect whose span holds a byte, by binary search: the spans are
   sorted and never overlap, so the one starting last at or before the
   byte is the only one that can hold it. *)
let expect_span_at state offset : Edits.span option =
  let spans = state.expect_spans in
  let rec search low high =
    (* spans.(low - 1) starts at or before [offset]; spans.(high) after it *)
    if low >= high then low - 1
    else
      let middle = (low + high) / 2 in
      if spans.(middle).Edits.start <= offset then search (middle + 1) high else search low middle
  in
  let index = search 0 (Array.length spans) in
  if index >= 0 && offset < spans.(index).stop then Some spans.(index) else None

let variable_binding state variable = match Hashtbl.find_opt state.bindings variable with Some binding -> binding | None -> Local Unassigned

(* A variable's binding, set where its declaration is met (working state:
   an untyped local's type is its initializer's for its whole life). *)
let bound state variable binding = Hashtbl.replace state.bindings variable binding

let with_declared state at variable =
  state.declared <- (at, variable) :: state.declared;
  Hashtbl.replace state.declared_places variable at

let refused state at why = state.findings <- Fault { rule = Typing; why = "type: " ^ why; position = at } :: state.findings

let said_refused state at why = state.findings <- Fault { rule = Typing; why; position = at } :: state.findings

let coercion_refused state at why = state.findings <- Coercion_fault { rule = Typing; why = "type: " ^ why; position = at } :: state.findings

let add_trap state ~at ~span ~operator ~operation =
  let anchor : Trap.anchor = { span; operator } in
  state.findings <- Trap_met { position = at; operation; anchor } :: state.findings

let token_before state (position : position) =
  match Tokens.index_at_offset state.tokens position.offset with
  | Some index -> (Tokens.get state.tokens (Tokens.previous index)).position
  | None -> invalid_arg (Printf.sprintf "Typing_state.token_before: no token starts at line %d, column %d" position.line position.column)

(* An operation's type kept, when it is proved (Declared or Plain): the
   table is insert-only, so a site met twice is kava's bug. *)
let add_operation_shape state operation position (known : Known.known) =
  match known with
  | Declared shape | Plain shape -> state.facts <- Typing_facts.operation_added state.facts { operation; position } shape
  | Literal | Unassigned | Unknown _ -> ()

(* A number literal's type kept at [position], when a want or a sibling
   settled one (Declared); a literal no want reached (Plain, a fraction's
   number by default, or Literal) keeps none, and kava's rule by its place
   gives its kind (Node_kinds.literal). *)
let add_literal_shape state position (known : Known.known) =
  match known with
  | Declared shape -> state.facts <- Typing_facts.literal_added state.facts position shape
  | Plain _ | Literal | Unassigned | Unknown _ -> ()

let signature_at state (position : position) : Typing_shapes.function_types =
  match Hashtbl.find_opt state.signatures position.offset with Some signature -> signature | None -> { name = None; parameters = []; result = Untyped_result }

let is_typed_code state : bool = match state.frames with { result = Untyped_result; _ } :: _ -> false | _ :: _ -> true | [] -> state.is_typed_program

let is_held_code state : bool =
  match state.frames with [] -> is_typed_code state | frames -> List.exists (fun frame -> frame.result <> Typing_shapes.Untyped_result) frames

let has_typed_parameter (signature : Typing_shapes.function_types) : bool = List.exists (fun (parameter : Typing_shapes.parameter_types) -> parameter.shape <> None) signature.parameters

let is_typed_class state class_name : bool = match Class_table.class_named state.classes class_name with Some facts -> facts.is_typed | None -> false

let rec constructor_types state class_name : Typing_shapes.function_types =
  match Class_table.class_named state.classes class_name with
  | Some facts when facts.constructor_position.origin = Lexer.Written -> signature_at state facts.constructor_position
  | Some { parent_name = Some parent; _ } -> constructor_types state parent
  | _ -> { name = None; parameters = []; result = Untyped_result }

let write_rule = function
  | Typed shape | Local (Declared shape) -> `Held shape
  | Local (Plain shape) when Typing_shapes.is_changeable shape -> `Inferred shape
  | Local (Plain shape) -> `Held shape
  | Local Literal -> `Starts_as_literal
  | Local _ -> `Free
  | Parameter | Callable _ -> `Unwritable

(* A function met: its body is walked at the end of the body it is written
   in; its findings stand here. *)
let function_met state (definition : Ast.function_definition) =
  let number = state.bodies_met in
  state.bodies_met <- number + 1;
  state.deferred <- { number; definition; frames = state.frames; here = state.here; in_class = state.in_class } :: state.deferred;
  state.findings <- Body number :: state.findings
(* The walk moves [here] to a node that places what it refuses. *)
let move_here state position =
  state.here <- position;
  state.here_moves <- state.here_moves + 1

(* Settle's one table: where a literal part's free walk left [here] (an
   operator's walk, a ternary's test's), by the node itself, compared
   physically, so two nodes are never one entry. The bucket is an offset
   the caller gives (an operator's own, a ternary's test's start), so a
   bucket holds only nodes that start at one byte: a spine's nested ones. *)
let literal_end_kept state ~bucket node position =
  let entries = match Hashtbl.find_opt state.literal_ends bucket with Some entries -> entries | None -> [] in
  Hashtbl.replace state.literal_ends bucket ((node, position) :: entries)

let literal_end state ~bucket node = match Hashtbl.find_opt state.literal_ends bucket with Some entries -> List.assq_opt node entries | None -> None
