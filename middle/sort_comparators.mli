(* A comparator written at a sort called as a statement of its own,
   `xs.sort((a, b) => ...);`: the one home of the pattern, which
   Comparators.lifted lifts to a top-level function of each backend's tree. *)

(* The comparator [s] writes at its sort, if [s] is such a sort. *)
val written : Ast.statement -> Ast.function_definition option

(* Each comparator written in the top-level code of the statements, outside
   every function declaration and comparator, in written order. *)
val iter_top_level : (Ast.function_definition -> unit) -> Ast.statement list -> unit
