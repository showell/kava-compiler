let resolved_program text (library : Ast.library) : (Resolve.js_resolved_program, Lexer.fault) result =
  Result.map (fun parsed -> Resolve.program parsed library) (Parser.parsed_program text)
