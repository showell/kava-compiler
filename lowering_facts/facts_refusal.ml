type refusal = { what : string; position : Lexer.source_position option }

exception Refused of refusal

let refuse ?at what = raise (Refused { what; position = at })
