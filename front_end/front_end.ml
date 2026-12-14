(* The front end: a program's text to its resolved tree. Parser reads the
   text (the lexer's tokens, then the tree), Resolve places each name's
   slot; this module only composes them. *)

let resolved_program text (library : Ast.library) : (Resolve.resolved_program, Lexer.fault) result =
  Result.map (fun parsed -> Resolve.program parsed library) (Parser.parsed_program text)
