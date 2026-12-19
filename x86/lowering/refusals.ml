type layer = Band | X86

type refusal = { what : string; position : Lexer.source_position option; layer : layer }

exception Refused of refusal

let refuse what position = raise (Refused { what; position; layer = X86 })

let layer_word (layer : layer) : string = match layer with Band -> "band" | X86 -> "x86"
