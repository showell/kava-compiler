type parsed_program = { tree : Ast.js_written_program; function_count : int }

val parsed_program : string -> (parsed_program, Lexer.fault) result

val unresolved_program : string -> (Ast.js_written_program, Lexer.fault) result
