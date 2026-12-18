type t

val of_program : ?is_owner:(Binding.t -> bool) -> ?counted:bool -> Kava_program.read -> Program_facts.t -> Escapes.t -> t

val is_replaced : t -> Ast.expression -> bool

val is_replaced_site : t -> int -> bool

val site_of_binding : t -> Binding.t -> int option

val dump : t -> string
