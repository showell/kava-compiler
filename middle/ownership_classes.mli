type t

val of_program :
  Resolve.resolved_program -> Reader_facts.t -> is_owned_result:(Lexer.source_position -> bool) -> is_changing_builtin:(string -> bool) -> t

val none : t

val is_class : t -> string -> bool

val makes_new : t -> string -> bool

val is_program_method : t -> string -> bool

val is_changing_method : t -> string -> bool

val is_owned_method : t -> string -> bool
