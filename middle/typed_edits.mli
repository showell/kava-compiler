val strip_edits : Tokens.t -> Trap.t list -> Edits.edit list

val own_call_edits : Tokens.t -> (string * Source_position.t) list -> Edits.edit list
