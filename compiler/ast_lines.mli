(* The tree printer (ast_lines.ml): a parse's oracle text, `kava-tree 1`. *)

(* The format's first line. *)
val header : string

(* The program's tree, or the parser's fault, after the header. *)
val lines_of : (Ast.program, Lexer.fault) result -> string

(* The text's tree as Parser.unresolved_program_of gives it. *)
val unresolved_lines_of : string -> string

(* The text's tree as Parser.program_of gives it, with the core library. *)
val resolved_lines_of : string -> string
