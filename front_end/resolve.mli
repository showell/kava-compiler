type 'w resolved = private { tree : 'w Ast.source_block; classes : Class_desugaring.class_table; binding_count : int; statement_starts : int list; function_count : int }

type resolved_program = Ast.kava resolved

type js_resolved_program = Ast.js resolved

val with_tree : 'a resolved -> 'b Ast.source_block -> 'b resolved

val program : Parser.parsed_program -> Ast.library -> js_resolved_program
