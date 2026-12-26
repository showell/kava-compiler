val is_drafted : Reader_facts.sized_class -> bool


val enforced_spellings : string

val classes_named : string -> string

val cut_claim : Reader_state.t -> first:Tokens.index -> past:Tokens.index -> side:Edits.side -> is_in_tree:bool -> unit

val ported_spelling : string -> string -> string
