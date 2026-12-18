val is_self_giving_method : string -> bool

val is_lengthening : Ast.expression -> bool

val is_console_log : Ast.expression -> bool

val names_variable : Ast.expression -> Binding.t -> bool

type parameter = { callee : string; name : string; hold : Kava_types.hold; is_unchanging : bool }

val parameter : callee:Ast.expression -> number:int -> Ownership_paths.flow -> parameter option

val argument_handling :
  tree:Ast.expression ->
  hold:Kava_types.hold ->
  parameter:parameter option ->
  is_log:bool ->
  into:Ownership_facts.into ->
  (Ownership_names.handling, string) result

val item_chain : Binding.t -> Ownership_paths.flow -> (Binding.t * string) list

type shared_root = { item : string; container : string }

val root_shared : Ast.expression -> lent:Binding.t -> lent_chain:(Binding.t * string) list -> Ownership_paths.flow -> shared_root option

module Id_set : Set.S with type elt = int

val ids_named : Ast.expression -> Id_set.t

val spine_node_ids : Ast.expression -> child_ids:(unit -> Id_set.t) -> Id_set.t

val callee_ids : Ast.expression -> child_ids:(unit -> Id_set.t) -> Id_set.t

type call_names

val call_names : callee_ids:Id_set.t -> arguments:Ast.element list -> call_names

val is_lent_twice : call_names -> number:int -> Binding.t -> bool
