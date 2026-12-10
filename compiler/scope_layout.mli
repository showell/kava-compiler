(* Scope layout, as the parser builds it (scope_layout.ml). *)

(* The fault of [name] declared again, at the position given. *)
val redeclaration : Lexer.source_position -> string -> Lexer.fault

(* The names [statements] declare, after the leading names (a function's
   parameters), or the first redeclaration's fault. *)
val scope_names : string list -> Ast.statement list -> (string list, Lexer.fault) result

(* The first name the list holds twice, if any. *)
val repeated_name : string list -> string option

(* A block's scope: its names when it declares any, else None. *)
val block_scope : Ast.statement list -> (string list option, Lexer.fault) result
