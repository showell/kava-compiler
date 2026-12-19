exception Refused of { what : string; position : Lexer.source_position option }

let refuse ?at what = raise (Refused { what; position = at })
