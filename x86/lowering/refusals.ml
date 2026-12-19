type refusal = { what : string; position : Lexer.source_position option }

exception Refused of refusal

let refuse what position = raise (Refused { what; position })

