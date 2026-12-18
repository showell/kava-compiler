type node = An_expression of Ast.expression | A_statement of Ast.statement | A_pattern of Ast.pattern

val iter : (node -> unit) -> Ast.statement list -> unit
