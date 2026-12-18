type append = { name : Lexer.source_position; operator : Lexer.source_position }

type take = { dot : Lexer.source_position; call : Lexer.source_position }

type held_mode = Owned | Owned_const | In_out | Lent

type held = { binding : Binding.t; name : string; mode : held_mode; owner : Ast.function_number option }

type into =
  | Returned
  | Thrown
  | Bound of Binding.t option
  | Unpacked
  | Stored
  | Own_argument of { callee : Binding.t option; number : int }
  | Printed
  | Captured

type handover = { binding : Binding.t; name : string; at : Lexer.source_position; into : into }

type found = {
  moves : Lexer.source_position list;
  appends : append list;
  takes : take list;
  held : held list;
  handovers : handover list;
  loans : int list;
  bare_items : int list;
}

type parameter_hold = { name : string; hold : Kava_types.hold }

type owned = { is_fixed : bool; shape : Kava_types.shape option }

type parameters = { holds : parameter_hold list; shapes : Kava_types.shape option list }

type result = { is_owned : bool; shape : Kava_types.shape option; written : string option }

type facts

val facts : Reader_facts.t -> facts

val result_at : facts -> Lexer.source_position -> result

val signed_shapes_at : facts -> Lexer.source_position -> Kava_types.shape option list option

val declared_type_at : facts -> int -> Kava_types.shape option

val owned_at : facts -> int -> owned option

val parameters_at : facts -> Lexer.source_position -> parameters option

val argument_hold_at : facts -> int -> Kava_types.hold

val parameter_offsets : facts -> int list

val parameter_name_text : Check_texts.parameter_name -> string

val is_scalar : Kava_types.shape option -> bool

val is_unchanging : Kava_types.shape option -> bool
