type form =
  | Array_literal
  | Object_literal
  | Text_joined
  | Text_appended
  | Templated
  | Sliced
  | Joined
  | Grown
  | Stringified
  | Remade
  | Split
  | Array_sliced
  | Collection
  | Boxed
  | Collection_grown

type reason =
  | Returned
  | Into_global
  | Into_page_array
  | Into_heap
  | Unknown_call

type outcome = Local | Passed_down | Escapes of reason list

type site = {
  form : form;
  owner : string;
  position : Lexer.source_position option;
  near : Lexer.source_position option;
  keys : string list;
  outcome : outcome;
}

type backend_answers = {
  record_kind : Ast.expression -> Value_kind.t option;
  boxed : Ast.expression -> bool;
  flat_literal : Ast.expression -> bool;
  fresh_string_method : string -> bool;
}

type t

val of_program : Kava_program.read -> Program_facts.t -> answers:backend_answers -> t

val of_frames : Kava_program.read -> Program_facts.t -> answers:backend_answers -> reached:string list -> t

val site_at : t -> Ast.expression -> site option

val sites : t -> site list

val trapped_appends : t -> Ast.write list

val site_class : t -> Ast.expression -> int option

val site_index : t -> Ast.expression -> int option

val write_site_index : t -> Ast.write -> int option

val site_of_index : t -> int -> site

val site_class_of_index : t -> int -> int

val kept : t -> string -> int -> bool

val is_named_by_a_function : t -> Binding.t -> bool

val callees : t -> string -> string list

type holder = Named of Binding.t | Iterated of Lexer.source_position

val holders : t -> Ast.expression -> holder list

val holders_of_index : t -> int -> holder list


val is_heap : Value_kind.t option -> bool

val reason_text : reason -> string
val form_text : form -> string
