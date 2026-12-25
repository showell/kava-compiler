val header : string

val written_text : Written_type.t -> string

val program_lines : (Resolve.js_resolved_program, Lexer.fault) result -> string

val resolved_lines : string -> string
