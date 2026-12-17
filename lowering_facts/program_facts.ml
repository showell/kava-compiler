(* What a lowering reads of a program, gathered once before it: typing's
   tables, each binding's declaring position, the program's top-level
   bindings, and its top-level function declarations in written order (each
   a function of the target's, by its binding); and the names the program
   exports to a page (wasm's Lower_exports), none for a command, and the
   ones among them the page calls in its keep frame. *)

open Ast

module Binding_table = Hashtbl.Make (struct
  type t = Binding.t
  let equal a b = Binding.compare a b = 0
  let hash b = Hashtbl.hash (Binding.to_int b)
end)

(* One more for [binding] in a table of counts: the one home of counting
   namings per binding (Call_graph, Constant_arrays). *)
let count_one (counts : int Binding_table.t) binding = Binding_table.replace counts binding (1 + Option.value ~default:0 (Binding_table.find_opt counts binding))

(* A table keyed by node identity (physical equality), hashed by the
   node's place where it has one (constant work a node, where a whole
   node's hash would read only its first few levels and collide down a
   chain); Node_kinds' memo of each node's kind. *)
module Node_table = Hashtbl.Make (struct
  type t = Ast.expression
  let equal = ( == )

  (* A node's own place, or for a record literal or a conditional (which
     carry none) the place of the first part that has one, a few levels
     down: hashed by shape, every `{ x: 1 }` would share one bucket. *)
  let rec place depth (e : Ast.expression) : Lexer.source_position option =
    match e with
    | Number (_, _, position) | Name (_, _, position) | Array_lit (_, position) | Binary { position; _ } | Unary { position; _ } | Member { position; _ }
    | Index { position; _ } | Call { position; _ } | Assign { position; _ } ->
        Some position
    | (Object_lit _ | Conditional _) when depth = 0 -> None
    | Object_lit parts ->
        List.fold_left
          (fun found (part : Ast.object_part) ->
            match found, part with
            | Some _, _ -> found
            | None, (Field { value = inner; _ } | Object_spread (inner, _)) -> place (depth - 1) inner)
          None parts
    | Conditional (test, yes, no) -> (
        match place (depth - 1) test with Some p -> Some p | None -> (match place (depth - 1) yes with Some p -> Some p | None -> place (depth - 1) no))
    | _ -> None

  let hash (e : Ast.expression) = match place 3 e with Some position -> Hashtbl.hash position | None -> Hashtbl.hash e
end)

type top_function = { definition : Ast.declared_function; signature : Typing_facts.signature option }

(* Where a number literal stands that no want reaches in typing's walk,
   by the place kava's rule reads its kind from (Node_kinds.literal, the
   rule's one home): an operand of a bitwise operator (`1 << 31`, `~0`), an
   index key, a case's test (by its switch's discriminant), a comparator's
   answer (by its function). A literal under a negation or in a
   conditional's arm stands where they do. *)
type wantless = Bitwise_operand | Index_key | Case_of of Ast.expression | Answer_of of Binding.t

type t = {
  typing : Typing_facts.t;
  is_judged : bool;
  declarations : Lexer.source_position Binding_table.t;  (* every local and parameter, by its binding *)
  top_level : unit Binding_table.t;  (* the program scope's bindings that are values *)
  named_by_functions : unit Binding_table.t;  (* the top-level ones a top-level function's body names (named_by_functions, the rule's one home) *)
  functions : (int * top_function) Binding_table.t;  (* a top-level function: its order and itself *)
  function_order : top_function list;
  comparators : int Binding_table.t;  (* a lifted sort comparator (Comparators): its order among them *)
  comparator_order : Binding.t list;  (* the lifted comparators, in written order *)
  comparator_parameters : Kava_types.shape Binding_table.t;  (* a comparator's parameter, by its binding: its shape, the sort's items' (typing places it; it has no written type) *)
  records : Record_layout.t;  (* each record's entry order *)
  exports : string list;  (* the top-level functions the module exports, in the order given *)
  keep : string list;  (* the exports the page calls in its keep frame, the frame whose memory it keeps (Lower_exports' contract) *)
  kinds : Value_kind.t option Node_table.t;  (* each node's kind, found once (Node_kinds.natural) *)
  constant_bindings : Constant_bindings.t;  (* the top-level constants every read sees as their literal *)
  wantless : (int, wantless) Hashtbl.t;  (* each wantless literal's place, by its token's offset *)
}

(* The program's wantless literals, by their places: one walk of the tree,
   and of each comparator's returns. *)
let wantless_places (statements : statement list) (comparators : (Binding.t * declared_function) list) =
  let places = Hashtbl.create 16 in
  let rec leaves place (e : expression) =
    match e with
    | Number (_, _, position) | Unary { operator = Negate; operand = Number (_, _, position); _ } -> Hashtbl.replace places position.offset place
    | Conditional (_, yes, no) -> leaves place yes; leaves place no
    | _ -> ()
  in
  let is_bitwise (operator : binary_operator) : bool =
    match operator with
    | Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned -> true
    | Add | Subtract | Multiply | Divide | Remainder | Power | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal -> false
  in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Binary { operator; left; right; _ }) when is_bitwise operator -> leaves Bitwise_operand left; leaves Bitwise_operand right
      | Tree_nodes.An_expression (Unary { operator = Bit_not; operand; _ }) -> leaves Bitwise_operand operand
      | Tree_nodes.An_expression (Index { key; _ } | Assign { target = To_index { key; _ }; _ } | Update { target = To_index { key; _ }; _ }) -> leaves Index_key key
      | Tree_nodes.A_statement (Switch { discriminant; cases; _ }) -> List.iter (fun (c : case) -> Option.iter (leaves (Case_of discriminant)) c.test) cases
      | _ -> ())
    statements;
  List.iter
    (fun (binding, (f : declared_function)) ->
      let rec returns (s : statement) =
        match s with
        | Return e -> leaves (Answer_of binding) e
        | If (_, a, b) -> returns a; returns b
        | Block_statement { statements; _ } -> List.iter returns statements
        | While { body; _ } | For { body; _ } | For_of { body; _ } | Labelled (_, body) -> returns body
        | Switch { cases; _ } -> List.iter (fun (c : case) -> List.iter returns c.statements) cases
        | _ -> ()
      in
      List.iter returns f.statements)
    comparators;
  places

(* A declaration's or a for-of's names: a plain name, or a Map's entry
   `[key, value]` (Map_forms.pattern_bindings). *)
let add_pattern table (pattern : pattern) =
  List.iter (fun (binding, _, position) -> Binding_table.replace table binding position) (Map_forms.pattern_bindings pattern)

let rec statement_declarations table (s : statement) =
  match s with
  | Declare (_, declarators) -> List.iter (fun (d : declarator) -> add_pattern table d.pattern) declarators
  | If (_, a, b) -> statement_declarations table a; statement_declarations table b
  | While { body; _ } -> statement_declarations table body
  | For { init; body; _ } -> statement_declarations table init; statement_declarations table body
  | For_of { pattern; body; _ } -> add_pattern table pattern; statement_declarations table body
  | Block_statement { statements; _ } -> List.iter (statement_declarations table) statements
  | Function_declaration { definition; _ } -> function_declarations table definition
  | Labelled (_, inner) -> statement_declarations table inner
  | Switch { cases; _ } -> List.iter (fun (case : case) -> List.iter (statement_declarations table) case.statements) cases
  | _ -> ()

and function_declarations : 'name. _ -> 'name function_shape -> unit =
 fun table f ->
  List.iteri
    (fun i (p : parameter_name) -> Binding_table.replace table (Binding.nth f.base i) p.position)
    f.parameters.names;
  List.iter (statement_declarations table) f.statements

(* The top-level bindings a top-level function's body names: read by a
   Name, or written by any of Local_writes' forms (the one home of what
   writes a local); Tree_nodes walks the functions written inside that
   body too. Every backend keeps them where each of its parts reaches them
   (wasm's globals, x86's .bss words); the program's other top-level
   bindings are its entry's own. Only top-level declarations are walked:
   a function written at the top level as a value (an arrow, a callback)
   names bindings this misses, and that is sound today only because every
   backend refuses such a function (closures come later, the x23 review's
   F6); when one compiles, its body belongs here. *)
let named_by_functions top_level (statements : statement list) =
  let named = Binding_table.create 16 in
  let note binding = if Binding_table.mem top_level binding then Binding_table.replace named binding () in
  List.iter
    (function
      | Function_declaration { definition; _ } ->
          Local_writes.iter
            ~each:(function Tree_nodes.An_expression (Name (_, Local { binding; _ }, _)) -> note binding | _ -> ())
            (fun binding _ -> note binding)
            definition.statements
      | _ -> ())
    statements;
  named

let of_read ~exports ~keep (read : Kava_program.read) : t =
  let program = read.compilers_tree in
  let typing = read.typed.proved.typing in
  let declarations = Binding_table.create 64 in
  List.iter (statement_declarations declarations) program.statements;
  let top_level = Binding_table.create 16 in
  (match program.scope with
   | Some { names; base } -> List.iteri (fun i _ -> Binding_table.replace top_level (Binding.nth base i) ()) names
   | None -> ());
  let functions = Binding_table.create 16 in
  let order = ref [] in
  List.iter
    (fun (s : statement) ->
      match s with
      | Function_declaration { definition; slot = Local { binding; _ } } ->
          let signature = Typing_facts.Function_map.find_opt definition.number typing.signatures in
          let f = { definition; signature } in
          Binding_table.remove top_level binding;
          Binding_table.replace functions binding (Binding_table.length functions, f);
          order := f :: !order
      | _ -> ())
    program.statements;
  (* The comparators the sorts name (Comparators.sort_comparator), each once. *)
  let comparators = Binding_table.create 4 in
  let comparator_order = ref [] in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement s -> (
          match Comparators.sort_comparator s with
          | Some binding when Binding_table.mem functions binding && not (Binding_table.mem comparators binding) ->
              Binding_table.replace comparators binding (Binding_table.length comparators);
              comparator_order := binding :: !comparator_order
          | _ -> ())
      | _ -> ())
    program.statements;
  let comparator_parameters = Binding_table.create 4 in
  List.iter
    (fun binding ->
      let f = snd (Binding_table.find functions binding) in
      match f.signature with
      | Some s ->
          List.iteri
            (fun i (p : Typing_facts.parameter) -> Option.iter (Binding_table.replace comparator_parameters (Binding.nth f.definition.base i)) p.shape)
            s.parameters
      | None -> ())
    !comparator_order;
  { typing; is_judged = read.typed.ruled.is_judged; declarations; top_level; named_by_functions = named_by_functions top_level program.statements; functions; function_order = List.rev !order;
    comparators; comparator_order = List.rev !comparator_order; comparator_parameters;
    records = Record_layout.of_typing typing; exports; keep; kinds = Node_table.create 256;
    constant_bindings =
      Constant_bindings.of_statements program.statements ~kind_of:(fun binding ->
          Option.bind (Binding_table.find_opt declarations binding) (fun position ->
              Option.bind (Typing_facts.Position_map.find_opt position typing.binding_shapes) Value_kind.of_shape));
    wantless = wantless_places program.statements (List.rev_map (fun binding -> (binding, (snd (Binding_table.find functions binding)).definition)) !comparator_order) }

let is_exported facts : bool = facts.exports <> []

let is_comparator facts binding : bool = Binding_table.mem facts.comparators binding

(* A binding's kind: its declaring name's shape. A binding with no shape
   in a judged program has none (Lower_refusals names it). *)
let binding_kind facts binding =
  match Binding_table.find_opt facts.declarations binding with
  | None -> None
  | Some position -> (
      match Typing_facts.Position_map.find_opt position facts.typing.binding_shapes with
      | Some shape -> Value_kind.of_shape shape
      | None -> Option.bind (Binding_table.find_opt facts.comparator_parameters binding) Value_kind.of_shape)

(* A parameter's kind, from its function's signature. *)
let parameter_kinds (f : top_function) =
  match f.signature with
  | None -> []
  | Some s -> Long_lists.map (fun (p : Typing_facts.parameter) -> Option.bind p.shape Value_kind.of_shape) s.parameters

(* A top-level function's result kind; None for void, or for a binding
   that is no function. *)
let result_kind facts binding =
  match Binding_table.find_opt facts.functions binding with
  | Some (_, { signature = Some { result = Some shape; _ }; _ }) -> Value_kind.of_shape shape
  | _ -> None
