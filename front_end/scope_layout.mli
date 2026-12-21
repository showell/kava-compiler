val redeclaration : Lexer.source_position -> string -> Lexer.fault

val scope_names : string list -> Ast.js_statement list -> (string list, Lexer.fault) result

val repeated_name : string list -> string option

val statements_scope : Ast.js_statement list -> (string list option, Lexer.fault) result
