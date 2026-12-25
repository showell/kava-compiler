val builtin_methods : string list

val literal_methods : Ast.program -> (string, unit) Hashtbl.t

val is_deep : Kava_types.shape option -> bool

val is_keeping_method : string -> bool

val transfer :
  ?given_back:Binding.t -> ?lending:string -> into:string -> Ast.expression -> Kava_types.shape option -> at:Source_position.t -> Ownership_paths.flow -> unit

val plain_bound : name:string -> fix:string -> Ast.expression -> at:Source_position.t -> Ownership_paths.flow -> unit

val owned_result_call : Ast.expression -> Ownership_paths.flow -> (string * Ast.expression) option

val put_unheld : receiver:Ast.expression -> Ast.expression -> at:Source_position.t -> Ownership_paths.flow -> unit
