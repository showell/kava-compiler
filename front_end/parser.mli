type parsed_program = { tree : Ast.program; classes : Class_desugaring.class_table; statement_starts : int list; function_count : int }

val parsed_program : string -> (parsed_program, Lexer.fault) result

val unresolved_program : string -> (Ast.program, Lexer.fault) result
