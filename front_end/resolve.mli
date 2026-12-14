(* Resolve (resolve.ml): each name's slot in a parsed tree. *)

(* A tree with every name's slot placed: only [program] makes one, so a
   tree the parser gave, its slots unresolved, is never taken for it. Every
   binding id in it (F7) is below [binding_count]. [classes] is the
   parser's class table (F8), carried unchanged: Resolve moves no function
   number and no position. *)
type resolved_program = private { tree : Ast.program; classes : Class_desugaring.class_table; binding_count : int }

(* The parsed tree with every name's slot placed: local, global (the
   library's names) or undeclared; its class table carried beside it. *)
val program : Parser.parsed_program -> Ast.library -> resolved_program
