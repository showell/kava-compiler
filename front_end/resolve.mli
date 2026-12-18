type resolved_program = private { tree : Ast.program; classes : Class_desugaring.class_table; binding_count : int; statement_starts : int list; function_count : int }

val program : Parser.parsed_program -> Ast.library -> resolved_program
