type position = Source_position.t

type operation = Binary_operation | Unary_operation | Step | Call | Member_read | Index_read | Index_argument | Array_literal | Rest_copy

type site = { operation : operation; position : position }

module Position_map = Map.Make (struct
  type t = position

  let compare (one : position) (other : position) = Int.compare one.offset other.offset
end)

module Site_map = Map.Make (struct
  type t = site

  let compare one other =
    match compare one.operation other.operation with 0 -> Int.compare one.position.offset other.position.offset | order -> order
end)

module Function_map = Map.Make (Int)

type parameter = { name : string; position : position; shape : Kava_types.shape option; required_range : Kava_integers.bounds option }

type result = Value of Kava_types.shape | Void | Untyped

type signature = { name : string option; position : position; parameters : parameter list; result : result; typed_code : bool }

let result_shape = function Value shape -> Some shape | Void | Untyped -> None

type t = {
  binding_shapes : Kava_types.shape Position_map.t;
  operation_shapes : Kava_types.shape Site_map.t;
  signatures : signature Function_map.t;
  first_declared_field : position option;
  literal_shapes : Kava_types.shape Position_map.t;
  unknown_sites : Known.unknowing Site_map.t;
  unknown_bindings : Known.unknowing Position_map.t;
}

let nothing_proved =
  {
    binding_shapes = Position_map.empty;
    operation_shapes = Site_map.empty;
    signatures = Function_map.empty;
    first_declared_field = None;
    literal_shapes = Position_map.empty;
    unknown_sites = Site_map.empty;
    unknown_bindings = Position_map.empty;
  }

let written_key table (position : position) =
  match position.origin with
  | Source_position.Desugared -> invalid_arg (Printf.sprintf "Typing_facts.%s: a Desugared position (byte %d) is no key" table position.offset)
  | Written -> ()

let binding_added facts position shape =
  written_key "binding_added" position;
  if Position_map.mem position facts.binding_shapes then invalid_arg (Printf.sprintf "Typing_facts.binding_added: byte %d holds a binding" position.offset);
  { facts with binding_shapes = Position_map.add position shape facts.binding_shapes }

let site_met table facts (site : site) =
  written_key table site.position;
  if Site_map.mem site facts.operation_shapes || Site_map.mem site facts.unknown_sites then
    invalid_arg (Printf.sprintf "Typing_facts.%s: byte %d holds that operation" table site.position.offset)

let operation_added facts (site : site) shape =
  site_met "operation_added" facts site;
  { facts with operation_shapes = Site_map.add site shape facts.operation_shapes }

let unknown_added facts (site : site) why =
  site_met "unknown_added" facts site;
  { facts with unknown_sites = Site_map.add site why facts.unknown_sites }

let unknown_binding_added facts position why =
  written_key "unknown_binding_added" position;
  if Position_map.mem position facts.binding_shapes || Position_map.mem position facts.unknown_bindings then
    invalid_arg (Printf.sprintf "Typing_facts.unknown_binding_added: byte %d holds a binding" position.offset);
  { facts with unknown_bindings = Position_map.add position why facts.unknown_bindings }

let literal_added facts position shape =
  written_key "literal_added" position;
  match Position_map.find_opt position facts.literal_shapes with
  | Some held when Kava_types.equal held shape -> facts
  | Some _ -> invalid_arg (Printf.sprintf "Typing_facts.literal_added: the literal at byte %d holds another type" position.offset)
  | None -> { facts with literal_shapes = Position_map.add position shape facts.literal_shapes }

let signature_added facts number signature =
  if Function_map.mem number facts.signatures then invalid_arg (Printf.sprintf "Typing_facts.signature_added: function %d holds a signature" number);
  { facts with signatures = Function_map.add number signature facts.signatures }

let declared_field_met facts position =
  match facts.first_declared_field with Some _ -> facts | None -> { facts with first_declared_field = Some position }
