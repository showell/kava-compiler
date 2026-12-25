module String_set : Set.S with type elt = string

module String_map : Map.S with type key = string

type enclosure = Looping | Switching | Loop_label of string | Block_label of string

type receiver = Outside_class_members | Constructing of Class_desugaring.class_code | In_method of Class_desugaring.class_code | In_static

type state = {
  tokens : Lexer.token array;
  close_indices : int array;
  token_index : int;
  functions : int;
  next_number : Ast.function_number;
  enclosing : enclosure list;
  class_names : String_set.t;
  classes : Class_desugaring.parsed_class String_map.t;
  parsed_class_names : String_set.t;
  class_table : Class_desugaring.class_table;
  receiver : receiver;
  depth : int;
}

val nesting_limit : int

val start : Lexer.token list -> class_names:string list -> state

val is_class_name : state -> string -> bool

val parsed_class_named : state -> string -> Class_desugaring.parsed_class option

val state_inside : state -> enclosure -> state

val state_outside : inner:state -> outer:state -> state

val label_names : enclosure list -> string list

val label_number : enclosure list -> string -> int

val current_token : state -> Lexer.token

val next_token : state -> Lexer.token

val is_end : state -> bool

val next_state : state -> state

val is_punct : state -> string -> bool

val is_word : state -> string -> bool

val current_position : state -> Source_position.t

val consumed_end : state -> int

val fault_here : state -> string -> Lexer.fault

val fault_at : Source_position.t -> string -> Lexer.fault

val token_text : Lexer.token_kind -> string

val expect_punct : state -> string -> (state, Lexer.fault) result

val end_of_statement : state -> (state, Lexer.fault) result

val class_redeclared : string -> string

val is_reserved : string -> bool

val name_here : state -> string -> (string * state, Lexer.fault) result

val unsupported_word : string -> string option

val refuse_unsupported_word : state -> (unit, Lexer.fault) result

val capture_since : state -> int -> bool

val is_loop_start : state -> bool

val after_part : state -> string -> string -> (state, Lexer.fault) result

val matching_close : state -> int

val is_pattern_assignment : state -> bool

val is_infix_word : string -> bool
val is_alias_start : state -> bool
val alias_name : state -> string
val after_binding : state -> state

val is_arrow_start : state -> bool

val refuse_operator : state -> string list -> string -> (unit, Lexer.fault) result

val refusal_here : state -> Shared_refusal.t -> ('a, Lexer.fault) result

val property_name : state -> (string * state, Lexer.fault) result
