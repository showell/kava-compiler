val written : Ast.statement -> Ast.function_definition option

val iter_top_level : (Ast.function_definition -> unit) -> Ast.statement list -> unit
