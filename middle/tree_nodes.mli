(* The nodes of a tree, visited without the stack growing with the tree. *)

type node = An_expression of Ast.expression | A_statement of Ast.statement | A_pattern of Ast.pattern

(* [iter visit statements] calls [visit] on every node of [statements]:
   each statement, expression and pattern, those of the functions written
   in them included, each before its parts. A worklist, so a chain as long
   as the program never deepens the stack. *)
val iter : (node -> unit) -> Ast.statement list -> unit
