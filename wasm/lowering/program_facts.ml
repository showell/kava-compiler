(* What the lowering reads of a program, gathered once before it: typing's
   tables, each binding's declaring position, the program's top-level
   bindings (each a wasm global), and its top-level function declarations
   in written order (each a wasm function, by its binding); and the names
   the module exports (Lower_exports), none for a WASI command. *)

open Ast

module Binding_table = Hashtbl.Make (struct
  type t = Binding.t
  let equal a b = Binding.compare a b = 0
  let hash b = Hashtbl.hash (Binding.to_int b)
end)

type top_function = { definition : Ast.declared_function; signature : Typing_facts.signature option }

type t = {
  typing : Typing_facts.t;
  is_judged : bool;
  declarations : Lexer.source_position Binding_table.t;  (* every local and parameter, by its binding *)
  top_level : unit Binding_table.t;  (* the program scope's bindings that are values *)
  functions : (int * top_function) Binding_table.t;  (* a top-level function: its order and itself *)
  function_order : top_function list;
  records : Record_layout.t;  (* each record's entry order *)
  exports : string list;  (* the top-level functions the module exports, in the order given *)
}

let add_pattern table (pattern : pattern) =
  match pattern with
  | Leaf (To_name (_, Local { binding; _ }, position)) -> Binding_table.replace table binding position
  | _ -> ()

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

let of_read ~exports (read : Kava_program.read) : t =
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
  { typing; is_judged = read.typed.ruled.is_judged; declarations; top_level; functions; function_order = List.rev !order;
    records = Record_layout.of_typing typing; exports }

let is_exported facts : bool = facts.exports <> []

(* A binding's kind: its declaring name's shape. A binding with no shape
   in a judged program has none (Lower_refusals names it). *)
let binding_kind facts binding =
  match Binding_table.find_opt facts.declarations binding with
  | None -> None
  | Some position -> (
      match Typing_facts.Position_map.find_opt position facts.typing.binding_shapes with
      | Some shape -> Value_kind.of_shape shape
      | None -> None)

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
