type position = Lexer.source_position

type operation =
  | Binary_operation
  | Unary_operation
  | Step
  | Call
  | Member_read
  | Index_read
  | Index_argument
  | Array_literal
  | Rest_copy

type site = { operation : operation; position : position }

module Position_map : Map.S with type key = position
module Site_map : Map.S with type key = site
module Function_map : Map.S with type key = Ast.function_number

type parameter = { name : string; position : position; shape : Kava_types.shape option; required_range : Kava_integers.bounds option }

type result = Value of Kava_types.shape | Void | Untyped

type signature = { name : string option; position : position; parameters : parameter list; result : result; typed_code : bool }

val result_shape : result -> Kava_types.shape option

type t = {
  binding_shapes : Kava_types.shape Position_map.t;
  operation_shapes : Kava_types.shape Site_map.t;
  signatures : signature Function_map.t;
  first_declared_field : position option;
  literal_shapes : Kava_types.shape Position_map.t;
  unknown_sites : Known.unknowing Site_map.t;
  unknown_bindings : Known.unknowing Position_map.t;
}

val nothing_proved : t

val binding_added : t -> position -> Kava_types.shape -> t
val operation_added : t -> site -> Kava_types.shape -> t
val unknown_added : t -> site -> Known.unknowing -> t
val unknown_binding_added : t -> position -> Known.unknowing -> t
val signature_added : t -> Ast.function_number -> signature -> t

val literal_added : t -> position -> Kava_types.shape -> t

val declared_field_met : t -> position -> t
