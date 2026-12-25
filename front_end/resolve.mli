type 'w resolved = private { tree : 'w Ast.source_written_program; classes : Class_desugaring.class_table; binding_count : int; function_count : int }

type resolved_program = Ast.kava resolved

type js_resolved_program = Ast.js resolved

val with_tree : 'a resolved -> 'b Ast.source_written_program -> 'b resolved

val program : Parser.parsed_program -> Ast.library -> js_resolved_program
