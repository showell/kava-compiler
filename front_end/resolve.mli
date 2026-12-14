(* Resolve (resolve.ml): each name's slot in a parsed tree. *)

(* A tree with every name's slot placed: only [program] makes one, so a
   tree the parser gave, its slots unresolved, is never taken for it. *)
type resolved_program = private { tree : Ast.program }

(* The tree with every name's slot placed: local, global (the library's
   names) or undeclared. *)
val program : Ast.program -> Ast.library -> resolved_program
