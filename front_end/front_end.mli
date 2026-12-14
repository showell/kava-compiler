(* The front end (front_end.ml): a program's text to its resolved tree. *)

(* The text's tree with its names' slots resolved (Resolve.program, for the
   given library's globals), or the first fault: the lexer's, a class named
   twice, or the parser's, with its position. *)
val resolved_program : string -> Ast.library -> (Resolve.resolved_program, Lexer.fault) result
