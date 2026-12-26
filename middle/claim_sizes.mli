type measure = Value | Length

type atom = { root : string; measure : measure }

type term = Plain of atom | Difference of { larger : atom; smaller : string }

type claim_size = { text : string; terms : term list }

val parse : string -> claim_size option

val terms_of_expression : Ast.expression -> term list option

val unread_text : string -> string

val roots : claim_size -> string list

val without_spaces : string -> string
