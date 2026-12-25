val string_literal : string -> string

val spelling : Ast.expression -> string

val target_spelling : Ast.target -> string

val operator_spelling : Operators.binary_operator -> string

val callee_text : Ast.expression -> string

val expression_form : Ast.expression -> string

val number_text : float -> string

val write_spelling : Ast.write -> string

val js_write_spelling : Ast.js_write -> string

val js_spelling : Ast.js_expression -> string
