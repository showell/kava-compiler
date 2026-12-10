(* The parser: JavaScript text to its tree (parser.ml). *)

(* The text's tree before its names' slots are resolved, or the first fault:
   the lexer's, a class named twice, or the parser's, with its position. *)
val unresolved_program_of : string -> (Ast.program, Lexer.fault) result

