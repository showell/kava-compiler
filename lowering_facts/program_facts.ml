open Ast

module Binding_table = Hashtbl.Make (struct
  type t = Binding.t
  let equal a b = Binding.compare a b = 0
  let hash b = Hashtbl.hash (Binding.to_int b)
end)

let count_one (counts : int Binding_table.t) binding = Binding_table.replace counts binding (1 + Option.value ~default:0 (Binding_table.find_opt counts binding))

module Node_table = Hashtbl.Make (struct
  type t = Ast.expression
  let equal = ( == )

  let rec place depth (e : Ast.expression) : Source_position.t option =
    match e with
    | Number (_, _, position) | Name (_, _, position) | Array_lit (_, position) | Binary { position; _ } | Unary { position; _ } | Member { position; _ }
    | Index { position; _ } | Call { position; _ } ->
        Some position
    | (Object_lit _ | Conditional _) when depth = 0 -> None
    | Object_lit (parts, _) ->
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

module Write_table = Hashtbl.Make (struct
  type t = Ast.write
  let equal = ( == )
  let hash (w : Ast.write) = Hashtbl.hash (Ast_places.write_place w)
end)

type top_function = { definition : Ast.declared_function; signature : Typing_facts.signature option }

type wantless = Bitwise_operand | Index_key | Case_of of Ast.expression | Answer_of of Binding.t

type t = {
  typing : Typing_facts.t;
  declarations : Source_position.t Binding_table.t;
  top_level : unit Binding_table.t;
  global_uses : Global_uses.t;
  functions : (int * top_function) Binding_table.t;
  function_order : top_function list;
  comparators : int Binding_table.t;
  comparator_order : Binding.t list;
  comparator_parameters : Kava_types.shape Binding_table.t;
  records : Record_layout.t;
  exports : string list;
  keep : string list;
  kinds : Value_kind.t option Node_table.t;
  constant_bindings : Constant_bindings.t;
  wantless : (int, wantless) Hashtbl.t;
}

let wantless_places (statements : statement list) (comparators : (Binding.t * declared_function) list) =
  let places = Hashtbl.create 16 in
  let rec leaves place (e : expression) =
    match e with
    | Number (_, _, position) | Unary { operator = Negate; operand = Number (_, _, position); _ } -> Hashtbl.replace places position.offset place
    | Conditional (_, yes, no) -> leaves place yes; leaves place no
    | _ -> ()
  in
  let is_bitwise (operator : Operators.binary_operator) : bool =
    match operator with
    | Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned -> true
    | Add | Subtract | Multiply | Divide | Remainder | Power | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal -> false
  in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Binary { operator; left; right; _ }) when is_bitwise operator -> leaves Bitwise_operand left; leaves Bitwise_operand right
      | Tree_nodes.An_expression (Unary { operator = Bit_not; operand; _ }) -> leaves Bitwise_operand operand
      | Tree_nodes.An_expression (Index { key; _ }) | Tree_nodes.A_write (Assign { target = To_index { key; _ }; _ } | Update { target = To_index { key; _ }; _ }) -> leaves Index_key key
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

let named_binding (pattern : pattern) : (Binding.t * string * Source_position.t) option =
  match pattern with Leaf (To_name (name, Local { binding; _ }, at)) -> Some (binding, name, at) | _ -> None

let add_pattern table (pattern : pattern) =
  Option.iter (fun (binding, _, position) -> Binding_table.replace table binding position) (named_binding pattern)

let rec statement_declarations table (s : statement) =
  match s with
  | (Declare _ | Declare_owned _) as declaring -> List.iter (fun (d : declarator) -> add_pattern table d.pattern) (Ast.declarators declaring)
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
    (Ast.parameter_bindings f.parameters);
  List.iter (statement_declarations table) f.statements

let of_read ~exports ~keep (read : Kava_program.read) : t =
  let program = read.compilers_tree in
  let typing = read.typed.proved.typing in
  let declarations = Binding_table.create 64 in
  List.iter (statement_declarations declarations) program.statements;
  let top_level = Binding_table.create 16 in
  List.iter (fun binding -> Binding_table.replace top_level binding ()) (Global_uses.top_level_variables program);
  let functions = Binding_table.create 16 in
  let order = ref [] in
  List.iter
    (fun (s : statement) ->
      match s with
      | Function_declaration { definition; slot = Local { binding; _ } } ->
          let signature = Typing_facts.Function_map.find_opt definition.number typing.signatures in
          let f = { definition; signature } in
          Binding_table.replace functions binding (Binding_table.length functions, f);
          order := f :: !order
      | _ -> ())
    program.statements;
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
  { typing; declarations; top_level; global_uses = read.typed.ruled.owned.uses; functions; function_order = List.rev !order;
    comparators; comparator_order = List.rev !comparator_order; comparator_parameters;
    records = Record_layout.of_typing typing; exports; keep; kinds = Node_table.create 256;
    constant_bindings =
      Constant_bindings.of_statements program.statements ~kind_of:(fun binding ->
          Option.bind (Binding_table.find_opt declarations binding) (fun position ->
              Option.bind (Typing_facts.Position_map.find_opt position typing.binding_shapes) Value_kind.of_shape));
    wantless = wantless_places program.statements (List.rev_map (fun binding -> (binding, (snd (Binding_table.find functions binding)).definition)) !comparator_order) }

let is_exported facts : bool = facts.exports <> []

let is_comparator facts binding : bool = Binding_table.mem facts.comparators binding

let binding_shape facts binding : Kava_types.shape option =
  match Binding_table.find_opt facts.declarations binding with
  | None -> None
  | Some position -> (
      match Typing_facts.Position_map.find_opt position facts.typing.binding_shapes with
      | Some shape -> Some shape
      | None -> Binding_table.find_opt facts.comparator_parameters binding)

let binding_kind facts binding = Option.bind (binding_shape facts binding) Value_kind.of_shape

let binding_unknown facts binding : Known.unknowing option =
  match Binding_table.find_opt facts.declarations binding with
  | None -> None
  | Some position -> Typing_facts.Position_map.find_opt position facts.typing.unknown_bindings

let site_unknown facts operation position : Known.unknowing option = Typing_facts.Site_map.find_opt { operation; position } facts.typing.unknown_sites

let index_refusal facts operation (code : Ast.expression) position : string option =
  match site_unknown facts operation position with
  | Some (Index_not_integer (key, found)) ->
      Some (Typing_texts.read_index_refusal ~written:(Expression_text.spelling code) ~key:(Expression_text.spelling key) found)
  | _ -> None

let parameter_kinds (f : top_function) =
  match f.signature with
  | None -> []
  | Some s -> Long_lists.map (fun (p : Typing_facts.parameter) -> Option.bind p.shape Value_kind.of_shape) s.parameters

let result_kind facts binding =
  match Binding_table.find_opt facts.functions binding with
  | Some (_, { signature = Some { result = Value shape; _ }; _ }) -> Value_kind.of_shape shape
  | _ -> None
