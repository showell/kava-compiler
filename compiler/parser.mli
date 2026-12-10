(* The parser: JavaScript text to its tree (parser.ml). *)

(* The text's tree before its names' slots are resolved, or the first fault:
   the lexer's, a class named twice, or the parser's, with its position. *)
val unresolved_program_of : string -> (Ast.program, Lexer.fault) result

(* The text's tree with its names' slots resolved (Resolve.program, for the
   given library's globals), or the first fault. *)
val program_of : string -> Ast.library -> (Ast.program, Lexer.fault) result
