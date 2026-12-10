(* Resolve (resolve.ml): each name's slot in a parsed tree. *)

(* The tree with every name's slot placed: local, global (the library's
   names) or undeclared. *)
val program : Ast.program -> Ast.library -> Ast.program
