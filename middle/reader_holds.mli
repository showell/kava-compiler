val is_held_opener : Reader_state.t -> string -> bool

val held_opener_fault : string -> Lexer.token_kind -> string

val handover : Reader_state.t -> unit

val assigned_handover : Reader_state.t -> unit

val lending_for_change : Reader_state.t -> unit

val owned_marked : Reader_state.t -> unit

type held_word = Own | Lent | In_out | Unheld

val held_word : Reader_state.t -> held_word

val loan_outside_call_fault : Reader_state.t -> string

val lent_marked : Reader_state.t -> keyword:Tokens.index -> first:Tokens.index -> place:string -> unit
